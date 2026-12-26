//! Thread-local counting global allocator shared by `peak_alloc` and `comparative_memory`.
//!
//! Included via `#[path]` into each memory-measuring bench binary so every binary gets its own
//! `#[global_allocator]` and one definition of allocation counts and peak live bytes.

#![allow(dead_code)]

use std::{
  alloc::{GlobalAlloc, Layout, System},
  cell::Cell,
};

thread_local! {
  /// Allocation events on this thread (`alloc`, `alloc_zeroed`, and `realloc`).
  pub static ALLOCATIONS: Cell<u64> = const { Cell::new(0) };
  /// Bytes currently held live on this thread.
  pub static LIVE: Cell<usize> = const { Cell::new(0) };
  /// High-water mark of [`LIVE`] since the window was armed.
  pub static PEAK: Cell<usize> = const { Cell::new(0) };
}

/// Counting wrapper forwarding directly to [`System`].
pub struct Counting;

// SAFETY: Every method delegates directly to `std::alloc::System` with identical layout and
// pointer preconditions.
unsafe impl GlobalAlloc for Counting {
  unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
    bump();
    grew(layout.size());
    // SAFETY: Caller upholds `GlobalAlloc::alloc` layout invariants.
    unsafe { System.alloc(layout) }
  }

  unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
    bump();
    grew(layout.size());
    // SAFETY: Caller upholds `GlobalAlloc::alloc_zeroed` layout invariants.
    unsafe { System.alloc_zeroed(layout) }
  }

  unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
    bump();
    if new_size >= layout.size() {
      grew(new_size - layout.size());
    } else {
      shrank(layout.size() - new_size);
    }
    // SAFETY: Caller upholds `GlobalAlloc::realloc` preconditions.
    unsafe { System.realloc(ptr, layout, new_size) }
  }

  unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
    shrank(layout.size());
    // SAFETY: Caller upholds `GlobalAlloc::dealloc` preconditions.
    unsafe { System.dealloc(ptr, layout) }
  }
}

fn bump() {
  let _ = ALLOCATIONS.try_with(|count| count.set(count.get() + 1));
}

fn grew(bytes: usize) {
  let _ = LIVE.try_with(|live| {
    let now = live.get() + bytes;
    live.set(now);
    let _ = PEAK.try_with(|peak| {
      if now > peak.get() {
        peak.set(now);
      }
    });
  });
}

fn shrank(bytes: usize) {
  let _ = LIVE.try_with(|live| live.set(live.get().saturating_sub(bytes)));
}

/// Runs `body` and returns how many allocation events it caused on this thread.
pub fn allocations(body: impl FnOnce()) -> u64 {
  let before = ALLOCATIONS.with(Cell::get);
  body();
  ALLOCATIONS.with(Cell::get) - before
}

/// Runs `body` and returns the peak live bytes added on this thread above what was live before
/// the window opened.
pub fn peak_bytes(body: impl FnOnce()) -> usize {
  let before = LIVE.with(Cell::get);
  PEAK.with(|peak| peak.set(before));
  body();
  PEAK.with(Cell::get) - before
}

#[global_allocator]
static ALLOCATOR: Counting = Counting;
