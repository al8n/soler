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

/// Re-export of `tokora`'s input layer so the workspace names it in one place.
#[doc(hidden)]
pub use tokora::next as tk;

pub use state::{EvmVersion, Language, State};
pub use text::{CharUnit, SourceText};

/// Lexer mode state shared by Solidity and Yul.
pub mod state;

/// Source text traits implemented for supported backings.
pub mod text;

/// Lexing error types.
pub mod error;

/// Shared literal and keyword types.
pub mod types;

/// Yul lexers and tokens.
#[cfg(feature = "yul")]
#[cfg_attr(docsrs, doc(cfg(feature = "yul")))]
pub mod yul;

/// Solidity lexers and tokens.
#[cfg(feature = "solidity")]
#[cfg_attr(docsrs, doc(cfg(feature = "solidity")))]
pub mod sol;

/// Mode-switching syntactic lexer for Solidity with inline Yul `assembly` blocks.
#[cfg(all(feature = "solidity", feature = "yul"))]
#[cfg_attr(docsrs, doc(cfg(all(feature = "solidity", feature = "yul"))))]
pub mod syntactic;

/// Mode-switching lossless lexer for Solidity with inline Yul `assembly` blocks.
#[cfg(all(feature = "solidity", feature = "yul"))]
#[cfg_attr(docsrs, doc(cfg(all(feature = "solidity", feature = "yul"))))]
pub mod lossless;

/// Language metadata used to format lexical diagnostics.
#[doc(hidden)]
pub trait Lxr: sealed::Sealed {}

pub(crate) mod sealed {
  pub trait Sealed: core::fmt::Display + core::fmt::Debug + Copy + 'static {
    const INIT: Self;
    const NAME: &'static str;
    const HEX_NUMBER_PATTERN: &'static str;
    const DECIMAL_NUMBER_PATTERN: &'static str;
  }

  impl<T: Sealed> super::Lxr for T {}
}
