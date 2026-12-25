#![cfg(feature = "std")]

//! Proves that `paryul` takes all of its memory from the caller's allocator and never touches the
//! global heap — including boxed statements (`For`, `Switch`, `FunctionDefinition`), dynamic lists,
//! diagnostics under `Verbose`, and unwinding partial ASTs on `Halt::Memory`.
//!
//! Because it intercepts allocations through `#[global_allocator]`, it is its own integration test
//! binary. Test-only `unsafe` is confined strictly to the `Counting` `GlobalAlloc` wrapper and the
//! fixed-buffer `&Arena` `Allocator` below.

use core::{
  alloc::{AllocError, Allocator, Layout},
  cell::{Cell, UnsafeCell},
  fmt::{self, Write as _},
  mem::MaybeUninit,
  ptr::NonNull,
};
use std::alloc::{Global, GlobalAlloc, System};

use lexsol::{
  tk::{Failure, Halt, Parts, Verbose, parse::parse_in},
  types::keywords::Leave,
  yul::Lit,
};
use paryul::{
  YulVerboseContext,
  ast::{Block, Expression, FunctionCall, FunctionName, Statement},
  parse_block_in,
};
use tokora::{SimpleSpan, span::Spanned, types::Ident};

// ── Per-thread global-heap call counter ─────────────────────────────────────────────────────────

thread_local! {
  static CALLS: Cell<u64> = const { Cell::new(0) };
}

struct Counting;

fn count() {
  // Ignore allocations occurring while thread-local storage itself initializes or tears down.
  let _ = CALLS.try_with(|calls| calls.set(calls.get() + 1));
}

// SAFETY: Every method delegates directly to `std::alloc::System` with identical preconditions.
unsafe impl GlobalAlloc for Counting {
  unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
    count();
    // SAFETY: Caller upholds `GlobalAlloc::alloc` layout invariants.
    unsafe { System.alloc(layout) }
  }

  unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
    count();
    // SAFETY: Caller upholds `GlobalAlloc::realloc` invariants for `ptr`, `layout`, and `new_size`.
    unsafe { System.realloc(ptr, layout, new_size) }
  }

  unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
    // SAFETY: Caller upholds `GlobalAlloc::dealloc` invariants for `ptr` and `layout`.
    unsafe { System.dealloc(ptr, layout) }
  }
}

#[global_allocator]
static HEAP: Counting = Counting;

/// Runs `f` and returns its result alongside the number of global-heap allocations on this thread.
fn asks<T>(f: impl FnOnce() -> T) -> (T, u64) {
  let before = CALLS.with(Cell::get);
  let out = f();
  (out, CALLS.with(Cell::get) - before)
}

// ── Fixed-buffer bump arena ─────────────────────────────────────────────────────────────────────

const ARENA: usize = 1 << 17;

/// Bump arena backed by a 16-byte-aligned buffer that can be reset to any byte cap `<= ARENA`.
struct Arena {
  block: UnsafeCell<MaybeUninit<[u128; ARENA / 16]>>,
  used: Cell<usize>,
  size: Cell<usize>,
}

impl Arena {
  fn new() -> Box<Self> {
    Box::new(Self {
      block: UnsafeCell::new(MaybeUninit::uninit()),
      used: Cell::new(0),
      size: Cell::new(ARENA),
    })
  }

  fn reset(&mut self, size: usize) {
    self.used.set(0);
    self.size.set(size.min(ARENA));
  }
}

// SAFETY: Returned slices are non-overlapping, properly aligned up to 16 bytes, and remain valid
// for the entire shared borrow `&Arena`; `reset` requires `&mut self`, so no live allocations can
// overlap a reset. Zero-sized allocations return the 16-byte-aligned base pointer with length 0.
unsafe impl Allocator for &Arena {
  fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
    if layout.align() > 16 {
      return Err(AllocError);
    }
    let base = NonNull::new(self.block.get().cast::<u8>()).ok_or(AllocError)?;
    if layout.size() == 0 {
      return Ok(NonNull::slice_from_raw_parts(base, 0));
    }
    let start = self
      .used
      .get()
      .checked_next_multiple_of(layout.align())
      .ok_or(AllocError)?;
    let end = start.checked_add(layout.size()).ok_or(AllocError)?;
    if end > self.size.get() {
      return Err(AllocError);
    }
    self.used.set(end);
    // SAFETY: `start <= end <= self.size <= ARENA`, so `base.add(start)` stays within `self.block`.
    let piece = unsafe { base.add(start) };
    Ok(NonNull::slice_from_raw_parts(piece, layout.size()))
  }

  unsafe fn deallocate(&self, _ptr: NonNull<u8>, _layout: Layout) {}
}

type InArena<'inp, 'a> = YulVerboseContext<'inp, str, &'a Arena>;

fn check_every_size(src: &str, expected_errors: usize, full_sweep_under_miri: bool) {
  // Reference parse over the global heap (outside `asks`).
  let (ref_res, ref_parts) = parse_block_in(src, Global);
  let ref_block: Block<&str, tokora::SimpleSpan, Global> =
    ref_res.expect("reference parse over Global must succeed");
  let ref_err_count = ref_parts.emitter.errors().count();
  assert_eq!(ref_err_count, expected_errors, "source: {src:?}");

  let mut arena = Arena::new();

  // First parse with the full arena to find the exact byte budget `needed`.
  let needed = {
    arena.reset(ARENA);
    let lent = &*arena;
    let ((res, parts), asked) = asks(|| {
      let parts = Parts::new_in(Verbose::new_in(lent), lent);
      parse_in::<InArena<'_, '_>, _>(paryul::block, src, parts)
    });
    assert_eq!(asked, 0, "full arena touched global heap for {src:?}");
    let block = res.expect("full arena parse must succeed");
    assert_eq!(block, ref_block, "arena AST must equal Global AST");
    assert_eq!(parts.emitter.errors().count(), expected_errors);
    // Drop the arena-allocated AST and parts while counting global heap calls!
    let ((), drop_asked) = asks(|| {
      drop(block);
      drop(parts);
    });
    assert_eq!(drop_asked, 0, "dropping arena AST touched global heap");
    arena.used.get()
  };
  assert!(needed > 0, "expected non-zero arena usage for {src:?}");

  let mut oom_stops = 0usize;
  for size in 0..=needed {
    if cfg!(miri) && !full_sweep_under_miri && size > 64 && size + 64 < needed && size % 64 != 0 {
      continue;
    }

    arena.reset(size);
    let lent = &*arena;
    let ((res, parts), asked) = asks(|| {
      let parts = Parts::new_in(Verbose::new_in(lent), lent);
      parse_in::<InArena<'_, '_>, _>(paryul::block, src, parts)
    });
    assert_eq!(
      asked, 0,
      "parse over {size}-byte arena asked global heap for {src:?}"
    );

    match res {
      Ok(block) => {
        assert_eq!(block, ref_block, "AST mismatch at {size} bytes");
        assert_eq!(
          parts.emitter.errors().count(),
          expected_errors,
          "error count mismatch at {size} bytes"
        );
        let ((), drop_asked) = asks(|| {
          drop(block);
          drop(parts);
        });
        assert_eq!(drop_asked, 0, "drop at {size} bytes touched global heap");
      }
      Err(Failure::Halt(Halt::Memory { .. })) => {
        oom_stops += 1;
        let ((), drop_asked) = asks(|| drop(parts));
        assert_eq!(
          drop_asked, 0,
          "dropping parts after Halt::Memory at {size} bytes touched global heap"
        );
      }
      Err(other) => {
        panic!("unexpected failure at {size}/{needed} bytes for {src:?}: {other:?}");
      }
    }
  }

  assert!(
    oom_stops > 0,
    "expected at least one Halt::Memory below {needed} bytes for {src:?}"
  );
}

#[test]
fn boxed_statements_sweep_every_byte_size_without_heap() {
  // Each boxed variant (`For`, `Switch`, `FunctionDefinition`) is swept byte-by-byte even under
  // Miri so every `inp.boxed(...)` failure boundary is verified.
  check_every_size("{ for { let i := 0 } i { i := 1 } { break } }", 0, true);
  check_every_size("{ switch x case 0 { leave } default { break } }", 0, true);
  check_every_size("{ function f(a, b) -> r { r := add(a, b) } }", 0, true);
}

#[test]
fn full_yul_program_and_recovery_never_touch_global_heap() {
  let valid = r#"{
    let x := 1
    let a, b := foo(x.slot, 0x10, "hi")
    a, b := bar(add(a, 1))
    if x { continue }
    for { let i := 0 } lt(i, 4) { i := add(i, 1) } { leave }
    switch x case 0 { nop() } default { nop() }
    function g(p) -> q { q := p }
  }"#;
  check_every_size(valid, 0, false);

  // Malformed program exercising Verbose diagnostic storage + recovery in the arena:
  // 1) InvalidVariableName(`if`), 2) UnexpectedTrailingSeparator(`.`) before `switch`,
  // 3) DuplicateDefault, 4) UnexpectedLeadingSeparator(`,`), 5) UnexpectedTrailingSeparator(`,`).
  let recovering = "{ let if := x. switch y default {} default {} f(, 1, ) }";
  check_every_size(recovering, 5, false);
}

#[test]
fn arena_reuse_across_programs_is_deterministic_and_zero_heap() {
  let programs = [
    "{}",
    "{ let x := add(1, 2) }",
    "{ for {} 1 {} { break } }",
    "{ switch x case 1 { leave } default { continue } }",
    "{ function f(a) -> r { r := a } }",
    "{ let x := add(1, 2) }",
  ];

  let mut arena = Arena::new();
  let mut used = Vec::new();

  for src in programs {
    arena.reset(ARENA);
    let lent = &*arena;
    let ((res, parts), asked) = asks(|| {
      let parts = Parts::new_in(Verbose::new_in(lent), lent);
      parse_in::<InArena<'_, '_>, _>(paryul::block, src, parts)
    });
    assert_eq!(asked, 0, "global heap touched for {src:?}");
    let block = res.expect("valid program");
    assert_eq!(parts.emitter.errors().count(), 0);
    let ((), drop_asked) = asks(|| {
      drop(block);
      drop(parts);
    });
    assert_eq!(drop_asked, 0);
    used.push(arena.used.get());
  }

  assert_eq!(
    used[1], used[5],
    "identical programs must consume identical arena bytes"
  );
}

struct CountingWriter(usize);

impl fmt::Write for CountingWriter {
  fn write_str(&mut self, s: &str) -> fmt::Result {
    self.0 += s.len();
    Ok(())
  }
}

fn build_deep_block_comb<'a>(
  arena: &'a Arena,
  depth: usize,
) -> Block<&'static str, SimpleSpan, &'a Arena> {
  let span = SimpleSpan::new(0, 2);
  let mut cur = Block::new(span, Vec::new_in(arena));
  for _ in 0..depth {
    let mut leaf_stmts = Vec::new_in(arena);
    leaf_stmts.try_reserve_exact(1).expect("arena room");
    leaf_stmts.push(Statement::Leave(Leave::new(span)));
    let leaf = Block::new(span, leaf_stmts);

    let mut stmts = Vec::new_in(arena);
    stmts.try_reserve_exact(2).expect("arena room");
    stmts.push(Statement::Block(leaf));
    stmts.push(Statement::Block(cur));
    cur = Block::new(span, stmts);
  }
  cur
}

fn build_deep_call_comb<'a>(
  arena: &'a Arena,
  depth: usize,
) -> FunctionCall<&'static str, SimpleSpan, &'a Arena> {
  let span = SimpleSpan::new(0, 1);
  let f_name = FunctionName::new(Ident::new(span, "f"));
  let g_name = FunctionName::new(Ident::new(span, "g"));
  let lit_one = || Expression::Literal(Spanned::new(span, Lit::lit_decimal("1")));

  let mut cur_expr = lit_one();
  for _ in 0..depth {
    let mut g_args = Vec::new_in(arena);
    g_args.try_reserve_exact(1).expect("arena room");
    g_args.push(lit_one());
    let g_call = Expression::FunctionCall(FunctionCall::new(span, g_name, g_args));

    let mut f_args = Vec::new_in(arena);
    f_args.try_reserve_exact(2).expect("arena room");
    f_args.push(g_call);
    f_args.push(cur_expr);
    cur_expr = Expression::FunctionCall(FunctionCall::new(span, f_name, f_args));
  }

  let mut root_args = Vec::new_in(arena);
  root_args.try_reserve_exact(1).expect("arena room");
  root_args.push(cur_expr);
  FunctionCall::new(span, f_name, root_args)
}

#[test]
fn deep_tree_eq_display_and_debug_spill_into_arena_without_heap() {
  // Depth 40 exceeds SmallStack's 32-slot inline buffer, forcing a spill into `&Arena`.
  const DEPTH: usize = 40;

  let mut arena = Arena::new();
  arena.reset(ARENA);
  let lent = &*arena;

  let ((b1, b2), build_asked) = asks(|| {
    (
      build_deep_block_comb(lent, DEPTH),
      build_deep_block_comb(lent, DEPTH),
    )
  });
  assert_eq!(build_asked, 0, "building deep blocks touched global heap");

  // 1) PartialEq spills into `&Arena` and never touches the global heap.
  let before_eq = lent.used.get();
  let (same, eq_asked) = asks(|| b1 == b2);
  assert!(same);
  assert_eq!(eq_asked, 0, "deep Block PartialEq touched global heap");
  assert!(
    lent.used.get() > before_eq,
    "deep Block PartialEq must spill into &Arena"
  );

  // 2) Display spills into `&Arena` and never touches the global heap.
  let before_disp = lent.used.get();
  let (disp_res, disp_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{b1}").map(|()| w.0)
  });
  assert_eq!(disp_asked, 0, "deep Block Display touched global heap");
  assert!(disp_res.expect("Display fits in arena") > DEPTH * 4);
  assert!(
    lent.used.get() > before_disp,
    "deep Block Display must spill into &Arena"
  );

  // 3) Debug spills into `&Arena` and never touches the global heap.
  let before_dbg = lent.used.get();
  let (dbg_res, dbg_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{b1:?}").map(|()| w.0)
  });
  assert_eq!(dbg_asked, 0, "deep Block Debug touched global heap");
  assert!(dbg_res.expect("Debug fits in arena") > DEPTH * 10);
  assert!(
    lent.used.get() > before_dbg,
    "deep Block Debug must spill into &Arena"
  );

  // 4) Exhausting `&Arena` causes Display and Debug to return `Err(fmt::Error)` with zero global
  //    heap allocations, and PartialEq to panic instead of falling back to the global heap.
  lent.size.set(lent.used.get());
  let (oom_disp, oom_disp_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{b1}")
  });
  assert_eq!(oom_disp, Err(fmt::Error));
  assert_eq!(oom_disp_asked, 0, "OOM Block Display touched global heap");

  let (oom_dbg, oom_dbg_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{b1:?}")
  });
  assert_eq!(oom_dbg, Err(fmt::Error));
  assert_eq!(oom_dbg_asked, 0, "OOM Block Debug touched global heap");

  let eq_panicked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| b1 == b2)).is_err();
  assert!(eq_panicked, "OOM Block PartialEq must panic");

  // 5) In-place Drop succeeds with zero global heap calls even while `&Arena` is completely full.
  let ((), drop_asked) = asks(|| {
    drop(b1);
    drop(b2);
  });
  assert_eq!(drop_asked, 0, "dropping deep blocks touched global heap");

  // Repeat for deeply nested `FunctionCall` expressions.
  arena.reset(ARENA);
  let lent = &*arena;

  let ((c1, c2), build_asked) = asks(|| {
    (
      build_deep_call_comb(lent, DEPTH),
      build_deep_call_comb(lent, DEPTH),
    )
  });
  assert_eq!(build_asked, 0, "building deep calls touched global heap");

  let before_eq = lent.used.get();
  let (same, eq_asked) = asks(|| c1 == c2);
  assert!(same);
  assert_eq!(eq_asked, 0, "deep Call PartialEq touched global heap");
  assert!(
    lent.used.get() > before_eq,
    "deep Call PartialEq must spill into &Arena"
  );

  let before_disp = lent.used.get();
  let (disp_res, disp_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{c1}").map(|()| w.0)
  });
  assert_eq!(disp_asked, 0, "deep Call Display touched global heap");
  assert!(disp_res.expect("Display fits in arena") > DEPTH * 4);
  assert!(
    lent.used.get() > before_disp,
    "deep Call Display must spill into &Arena"
  );

  let before_dbg = lent.used.get();
  let (dbg_res, dbg_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{c1:?}").map(|()| w.0)
  });
  assert_eq!(dbg_asked, 0, "deep Call Debug touched global heap");
  assert!(dbg_res.expect("Debug fits in arena") > DEPTH * 10);
  assert!(
    lent.used.get() > before_dbg,
    "deep Call Debug must spill into &Arena"
  );

  lent.size.set(lent.used.get());
  let (oom_disp, oom_disp_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{c1}")
  });
  assert_eq!(oom_disp, Err(fmt::Error));
  assert_eq!(oom_disp_asked, 0, "OOM Call Display touched global heap");

  let (oom_dbg, oom_dbg_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{c1:?}")
  });
  assert_eq!(oom_dbg, Err(fmt::Error));
  assert_eq!(oom_dbg_asked, 0, "OOM Call Debug touched global heap");

  let eq_panicked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| c1 == c2)).is_err();
  assert!(eq_panicked, "OOM Call PartialEq must panic");

  let ((), drop_asked) = asks(|| {
    drop(c1);
    drop(c2);
  });
  assert_eq!(drop_asked, 0, "dropping deep calls touched global heap");
}
