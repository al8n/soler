#![cfg(feature = "std")]

//! Proves that `parsol` takes all of its memory from the caller's allocator and never touches the
//! global heap — including Pratt expressions, single-pass `IndexAccessedPath`, boxed statements,
//! embedded inline Yul `assembly` (`paryul::ast::Block`), `Verbose` diagnostics, unwinding on
//! `Halt::Memory`, and deep-tree `PartialEq`/`Display`/`Debug` stack spills into `&A`.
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

use lexsol::tk::{Failure, Halt, Parts, Verbose, parse::parse_in, try_box_in};
use parsol::{
  DEFAULT_LIMITS, SolVerboseContext,
  ast::{
    ArrayTypeName, BinaryExpression, BinaryOp, Block, BreakStatement, ElementaryType,
    ElementaryTypeKind, Expression, Identifier, NewExpression, SourceUnit, Statement, TypeName,
  },
  parse_block_in, parse_source_unit_in,
};
use tokora::{SimpleSpan, span::Spanned};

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

fn asks<T>(f: impl FnOnce() -> T) -> (T, u64) {
  let before = CALLS.with(Cell::get);
  let out = f();
  (out, CALLS.with(Cell::get) - before)
}

// ── Fixed-buffer bump arena ─────────────────────────────────────────────────────────────────────

const ARENA: usize = 1 << 18;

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

type InArena<'inp, 'a> = SolVerboseContext<'inp, str, &'a Arena>;

fn check_every_size(src: &str, expected_errors: usize, full_sweep_under_miri: bool) {
  let (ref_res, ref_parts) = parse_block_in(src, Global);
  let ref_block: Block<&str, SimpleSpan, Global> =
    ref_res.expect("reference parse over Global must succeed");
  let ref_err_count = ref_parts.emitter.errors().count();
  assert_eq!(ref_err_count, expected_errors, "source: {src:?}");

  let mut arena = Arena::new();

  let needed = {
    arena.reset(ARENA);
    let lent = &*arena;
    let ((res, parts), asked) = asks(|| {
      let parts = Parts::new_in(Verbose::new_in(lent), lent);
      parse_in::<InArena<'_, '_>, _>(parsol::block, src, parts)
    });
    assert_eq!(asked, 0, "full arena touched global heap for {src:?}");
    let block = res.expect("full arena parse must succeed");
    assert_eq!(block, ref_block, "arena AST must equal Global AST");
    assert_eq!(parts.emitter.errors().count(), expected_errors);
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
    if cfg!(miri) && !full_sweep_under_miri && size > 64 && size + 64 < needed && size % 128 != 0 {
      continue;
    }

    arena.reset(size);
    let lent = &*arena;
    let ((res, parts), asked) = asks(|| {
      let parts = Parts::new_in(Verbose::new_in(lent), lent);
      parse_in::<InArena<'_, '_>, _>(parsol::block, src, parts)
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
fn statements_expressions_and_inline_assembly_sweep_without_heap() {
  // Sweep byte-by-byte even under Miri for focused statement + assembly cases.
  check_every_size("{ if (a ? b : c) d = e ** f; else g++; }", 0, true);
  check_every_size(
    r#"{ uint256 x = 1; assembly "evmasm" ("memory-safe") { let y := add(x, 2) mstore(0, y) } x += 3; }"#,
    0,
    true,
  );
  check_every_size(
    "{ a.b[0][1] memory x = y; a.b[0][1] = 2; (, c.d[0] z) = f(); (, c.d[0]) = f(); }",
    0,
    false,
  );
  check_every_size(
    "{ while (a) break; do continue; while (b); for (uint i = 0; i < 2; i++) {} try f{gas: 100}(1) returns (bool ok) { return ok; } catch Error(string memory s) { revert Err(s); } catch { emit Done(); } }",
    0,
    false,
  );
}

#[test]
fn recovering_solidity_and_inline_assembly_never_touch_global_heap() {
  // 1) ReservedKeyword(Var), 2) ArrayLengthExpression, 3) UnsupportedAssemblyDialect.
  let recovering = r#"{ uint256 var = 1; a.b[1:2] x; assembly "other" { let y := 1 } }"#;
  check_every_size(recovering, 3, false);
}

#[test]
fn whole_contract_sweep_without_heap() {
  let src = concat!(
    "pragma solidity ^0.8.28;\n",
    "import { Ownable } from \"./ownable.sol\";\n",
    "type Wad is uint256;\n",
    "using { addWad as + } for Wad global;\n",
    "function addWad(Wad a, Wad b) pure returns (Wad) { return a; }\n",
    "abstract contract Vault is Ownable(msg.sender) layout at 0x100 {\n",
    "  struct Entry { uint256 amount; }\n",
    "  enum Mode { Open, Closed }\n",
    "  event Deposit(address indexed who, uint256 value);\n",
    "  error Empty();\n",
    "  uint256 public immutable cap = 100;\n",
    "  uint256 transient lock;\n",
    "  modifier guarded { _; }\n",
    "  constructor(uint256 c) payable { cap = c; }\n",
    "  function deposit(uint256 v) external payable guarded returns (bool) {\n",
    "    if (v == 0) revert Empty();\n",
    "    else if (v > cap) return false;\n",
    "    assembly \"evmasm\" (\"memory-safe\") { let x := add(v, 1) mstore(0, x) }\n",
    "    emit Deposit(msg.sender, v);\n",
    "    return true;\n",
    "  }\n",
    "  receive() external payable {}\n",
    "}\n",
  );

  let (ref_res, ref_parts) = parse_source_unit_in(src, Global);
  let ref_unit: SourceUnit<&str, SimpleSpan, Global> =
    ref_res.expect("reference SourceUnit parse over Global must succeed");
  assert_eq!(ref_parts.emitter.errors().count(), 0);

  let mut arena = Arena::new();

  let needed = {
    arena.reset(ARENA);
    let lent = &*arena;
    let ((res, parts), asked) = asks(|| {
      let parts = Parts {
        limits: DEFAULT_LIMITS,
        ..Parts::new_in(Verbose::new_in(lent), lent)
      };
      parse_in::<InArena<'_, '_>, _>(parsol::source_unit, src, parts)
    });
    assert_eq!(asked, 0, "full-contract arena parse touched global heap");
    let unit = res.expect("full-contract arena parse must succeed");
    assert_eq!(unit, ref_unit, "arena SourceUnit must equal Global AST");
    assert_eq!(parts.emitter.errors().count(), 0);
    let ((), drop_asked) = asks(|| {
      drop(unit);
      drop(parts);
    });
    assert_eq!(
      drop_asked, 0,
      "dropping arena SourceUnit touched global heap"
    );
    arena.used.get()
  };
  assert!(needed > 0, "expected non-zero arena usage for contract");

  let mut oom_stops = 0usize;
  for size in 0..=needed {
    if cfg!(miri) && size > 64 && size + 64 < needed && size % 256 != 0 {
      continue;
    }

    arena.reset(size);
    let lent = &*arena;
    let ((res, parts), asked) = asks(|| {
      let parts = Parts {
        limits: DEFAULT_LIMITS,
        ..Parts::new_in(Verbose::new_in(lent), lent)
      };
      parse_in::<InArena<'_, '_>, _>(parsol::source_unit, src, parts)
    });
    assert_eq!(
      asked, 0,
      "contract parse over {size}-byte arena asked global heap"
    );

    match res {
      Ok(unit) => {
        assert_eq!(unit, ref_unit, "SourceUnit mismatch at {size} bytes");
        assert_eq!(parts.emitter.errors().count(), 0);
        let ((), drop_asked) = asks(|| {
          drop(unit);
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
        panic!("unexpected failure at {size}/{needed} bytes for whole contract: {other:?}");
      }
    }
  }

  assert!(
    oom_stops > 0,
    "expected at least one Halt::Memory below {needed} bytes for whole contract"
  );
}

struct CountingWriter(usize);

impl fmt::Write for CountingWriter {
  fn write_str(&mut self, s: &str) -> fmt::Result {
    self.0 += s.len();
    Ok(())
  }
}

fn build_deep_block_comb(arena: &Arena, depth: usize) -> Block<&'static str, SimpleSpan, &Arena> {
  let span = SimpleSpan::new(0, 2);
  let mut cur = Block::new(span, false, Vec::new_in(arena));
  for _ in 0..depth {
    let mut leaf_stmts = Vec::new_in(arena);
    leaf_stmts.try_reserve_exact(1).expect("arena room");
    leaf_stmts.push(Statement::Break(BreakStatement::new(span)));
    let leaf = Block::new(span, false, leaf_stmts);

    let mut stmts = Vec::new_in(arena);
    stmts.try_reserve_exact(2).expect("arena room");
    stmts.push(Statement::Block(leaf));
    stmts.push(Statement::Block(cur));
    cur = Block::new(span, false, stmts);
  }
  cur
}

fn build_deep_binary_comb(
  arena: &Arena,
  depth: usize,
) -> Expression<&'static str, SimpleSpan, &Arena> {
  let span = SimpleSpan::new(0, 1);
  // Left-deep chain `(((x + y) + y) + ...)` forces `PartialEq`, `Display`, and `Debug` to push
  // one pending right-hand operand per level, exceeding SmallStack's 32 inline slots.
  let mut cur = Expression::Identifier(Identifier::from_parts(span, "x"));
  for _ in 0..depth {
    let leaf = Expression::Identifier(Identifier::from_parts(span, "y"));
    let lhs = try_box_in(cur, arena).expect("arena box");
    let rhs = try_box_in(leaf, arena).expect("arena box");
    cur = Expression::Binary(BinaryExpression::new(
      span,
      lhs,
      Spanned::new(span, BinaryOp::Add),
      rhs,
    ));
  }
  cur
}

fn build_deep_array_type_comb(
  arena: &Arena,
  depth: usize,
) -> Expression<&'static str, SimpleSpan, &Arena> {
  let span = SimpleSpan::new(0, 1);
  // Nested `new bool[n][n]...[n]` accumulates one length expression per level on `SmallStack`.
  let mut ty = TypeName::Elementary(ElementaryType::new(span, ElementaryTypeKind::Bool));
  for _ in 0..depth {
    let len = Expression::Identifier(Identifier::from_parts(span, "n"));
    let base_box = try_box_in(ty, arena).expect("arena box");
    let len_box = try_box_in(len, arena).expect("arena box");
    ty = TypeName::Array(ArrayTypeName::new(span, base_box, Some(len_box)));
  }
  Expression::New(NewExpression::new(
    span,
    try_box_in(ty, arena).expect("arena box"),
  ))
}

fn assert_spill_and_oom<'a, T>(lent: &'a Arena, build: impl FnOnce(&'a Arena) -> (T, T))
where
  T: PartialEq + fmt::Display + fmt::Debug,
{
  let ((a, b), build_asked) = asks(|| build(lent));
  assert_eq!(build_asked, 0, "building deep tree touched global heap");

  // 1) PartialEq spills into `&Arena`, 0 global heap.
  let before_eq = lent.used.get();
  let (same, eq_asked) = asks(|| a == b);
  assert!(same);
  assert_eq!(eq_asked, 0, "deep PartialEq touched global heap");
  assert!(lent.used.get() > before_eq, "deep PartialEq must spill");

  // 2) Display spills into `&Arena`, 0 global heap.
  let before_disp = lent.used.get();
  let (disp_res, disp_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{a}").map(|()| w.0)
  });
  assert_eq!(disp_asked, 0, "deep Display touched global heap");
  assert!(disp_res.expect("Display fits in arena") > 40);
  assert!(lent.used.get() > before_disp, "deep Display must spill");

  // 3) Debug spills into `&Arena`, 0 global heap.
  let before_dbg = lent.used.get();
  let (dbg_res, dbg_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{a:?}").map(|()| w.0)
  });
  assert_eq!(dbg_asked, 0, "deep Debug touched global heap");
  assert!(dbg_res.expect("Debug fits in arena") > 100);
  assert!(lent.used.get() > before_dbg, "deep Debug must spill");

  // 4) Exhausting `&Arena` makes Display/Debug return `Err(fmt::Error)` (0 heap) and PartialEq panic.
  lent.size.set(lent.used.get());
  let (oom_disp, oom_disp_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{a}")
  });
  assert_eq!(oom_disp, Err(fmt::Error));
  assert_eq!(oom_disp_asked, 0, "OOM Display touched global heap");

  let (oom_dbg, oom_dbg_asked) = asks(|| {
    let mut w = CountingWriter(0);
    write!(w, "{a:?}")
  });
  assert_eq!(oom_dbg, Err(fmt::Error));
  assert_eq!(oom_dbg_asked, 0, "OOM Debug touched global heap");

  let eq_panicked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| a == b)).is_err();
  assert!(eq_panicked, "OOM PartialEq must panic");

  // 5) In-place Drop succeeds with 0 global heap even while `&Arena` is completely full.
  let ((), drop_asked) = asks(|| {
    drop(a);
    drop(b);
  });
  assert_eq!(drop_asked, 0, "dropping deep tree touched global heap");
}

#[test]
fn deep_solidity_trees_spill_into_arena_and_oom_without_heap() {
  // Depth 40 exceeds SmallStack's 32-slot inline buffer, forcing a spill into `&Arena`.
  const DEPTH: usize = 40;
  let mut arena = Arena::new();

  arena.reset(ARENA);
  assert_spill_and_oom(&arena, |a| {
    (
      build_deep_block_comb(a, DEPTH),
      build_deep_block_comb(a, DEPTH),
    )
  });

  arena.reset(ARENA);
  assert_spill_and_oom(&arena, |a| {
    (
      build_deep_binary_comb(a, DEPTH),
      build_deep_binary_comb(a, DEPTH),
    )
  });

  arena.reset(ARENA);
  assert_spill_and_oom(&arena, |a| {
    (
      build_deep_array_type_comb(a, DEPTH),
      build_deep_array_type_comb(a, DEPTH),
    )
  });
}
