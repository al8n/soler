#![doc = include_str!("../README.md")]
#![forbid(unsafe_code)]
#![cfg_attr(not(feature = "std"), no_std)]
#![cfg_attr(docsrs, feature(doc_cfg))]
#![cfg_attr(docsrs, allow(unused_attributes))]
#![deny(missing_docs)]

// Compatibility alias for heap-allocating code compiled without `std`.
#[cfg(all(not(feature = "std"), feature = "alloc"))]
#[allow(unused_extern_crates)]
extern crate alloc as std;

// Explicit extern crate so `std::` paths resolve uniformly across tiers.
#[cfg(feature = "std")]
#[allow(unused_extern_crates)]
extern crate std;

/// Re-exported lexer crate.
pub use lexsol;
/// Re-exported Yul parser crate (embedded inside inline `assembly` AST nodes).
pub use paryul;

/// Solidity AST types parameterized by slice `S`, span `Span`, and allocator `A`.
pub mod ast;
