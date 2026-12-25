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

/// Dialect trait and token adapter for Solidity with embedded inline Yul `assembly`.
#[cfg(any(feature = "std", feature = "alloc"))]
#[cfg_attr(docsrs, doc(cfg(any(feature = "std", feature = "alloc"))))]
pub mod context;

/// Parser error and diagnostic types for Solidity and embedded inline Yul.
pub mod error;

/// Solidity grammar productions.
#[cfg(any(feature = "std", feature = "alloc"))]
#[cfg_attr(docsrs, doc(cfg(any(feature = "std", feature = "alloc"))))]
pub mod parser;

#[cfg(any(feature = "std", feature = "alloc"))]
pub use context::{SolContext, SolError, SolFatalContext, SolToken, SolVerboseContext};
#[cfg(any(feature = "std", feature = "alloc"))]
pub use parser::{
  block, elementary_type_name, expression, function_type_name, identifier, identifier_path,
  literal, mapping_type_name, modifier_block, modifier_statement, parameter_list, statement,
  try_literal, type_name,
};
