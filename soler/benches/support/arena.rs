//! Fixed-capacity reusable bump arena implementing `core::alloc::Allocator` for benchmark rows.
//!
//! Allocated once outside the measured region and reset between iterations via `&mut Arena`,
//! matching the single-threaded caller-allocator pattern verified in `parsol/tests/no_heap.rs`.

#![allow(dead_code)]

use core::{
  alloc::{AllocError, Allocator, Layout},
  cell::{Cell, UnsafeCell},
  mem::MaybeUninit,
  ptr::NonNull,
};

/// Single-threaded reusable bump arena aligned to 16 bytes.
pub struct Arena {
  block: Box<[UnsafeCell<MaybeUninit<u128>>]>,
  used: Cell<usize>,
}

impl Arena {
  /// Allocates a new bump arena holding at least `bytes` bytes.
  pub fn with_capacity(bytes: usize) -> Self {
    let chunks = bytes.div_ceil(16).max(1);
    let mut backing = Vec::with_capacity(chunks);
    backing.resize_with(chunks, || UnsafeCell::new(MaybeUninit::uninit()));
    Self {
      block: backing.into_boxed_slice(),
      used: Cell::new(0),
    }
  }

  /// Resets the bump cursor to zero. Requiring `&mut self` statically guarantees no live
  /// allocations remain borrowed from `&Arena`.
  #[inline(always)]
  pub fn reset(&mut self) {
    self.used.set(0);
  }

  /// Returns the number of bytes bumped since the last reset.
  #[inline(always)]
  pub fn used(&self) -> usize {
    self.used.get()
  }

  #[inline(always)]
  fn capacity(&self) -> usize {
    self.block.len() * 16
  }
}

// SAFETY: Returned slices are non-overlapping, properly aligned up to 16 bytes, and remain valid
// for the entire shared borrow `&Arena`; `reset` requires `&mut self`, so no live allocations can
// overlap a reset. Zero-sized allocations return the 16-byte-aligned base pointer with length 0.
unsafe impl Allocator for &Arena {
  #[inline(always)]
  fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
    if layout.align() > 16 {
      return Err(AllocError);
    }
    let base = NonNull::new(self.block.as_ptr().cast::<u8>().cast_mut()).ok_or(AllocError)?;
    if layout.size() == 0 {
      return Ok(NonNull::slice_from_raw_parts(base, 0));
    }
    let start = self
      .used
      .get()
      .checked_next_multiple_of(layout.align())
      .ok_or(AllocError)?;
    let end = start.checked_add(layout.size()).ok_or(AllocError)?;
    if end > self.capacity() {
      return Err(AllocError);
    }
    self.used.set(end);
    // SAFETY: `start <= end <= self.capacity()`, so `base.add(start)` stays within `self.block`,
    // which uses `UnsafeCell` elements to permit interior-mutable slice provenance.
    let piece = unsafe { base.add(start) };
    Ok(NonNull::slice_from_raw_parts(piece, layout.size()))
  }

  #[inline(always)]
  unsafe fn deallocate(&self, _ptr: NonNull<u8>, _layout: Layout) {}
}
