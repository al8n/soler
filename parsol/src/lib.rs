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
  inline_assembly, literal, mapping_type_name, modifier_block, modifier_statement, parameter_list,
  statement, try_literal, type_name,
};

#[cfg(any(feature = "std", feature = "alloc"))]
mod convenience {
  use core::alloc::Allocator;
  use std::alloc::Global;

  use lexsol::{
    text::SourceText,
    tk::{
      Fatal, PResult, Parts, Verbose,
      parse::{parse, parse_in},
    },
  };
  use tokora::SimpleSpan;

  use crate::{
    ast::{Block, Expression, Statement, TypeName},
    context::{SolFatalContext, SolVerboseContext},
    parser,
  };

  /// Outcome and collected parts of a verbose Solidity parse over source `S` and allocator `A`.
  pub type VerboseParse<'inp, T, S, A = Global> = (
    PResult<'inp, T, SolVerboseContext<'inp, S, A>>,
    Parts<'inp, SolVerboseContext<'inp, S, A>>,
  );

  /// Outcome and collected parts of a fatal Solidity parse over source `S` and allocator `A`.
  pub type FatalParse<'inp, T, S, A = Global> = (
    PResult<'inp, T, SolFatalContext<'inp, S, A>>,
    Parts<'inp, SolFatalContext<'inp, S, A>>,
  );

  /// Parses a Solidity type name from `src` on the global allocator, stopping at the first error.
  pub fn parse_type_name<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, TypeName<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse::<SolFatalContext<'inp, S>, _>(parser::type_name, src)
  }

  /// Parses a Solidity expression from `src` on the global allocator, stopping at the first error.
  pub fn parse_expression<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Expression<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse::<SolFatalContext<'inp, S>, _>(parser::expression, src)
  }

  /// Parses a Solidity statement from `src` on the global allocator, stopping at the first error.
  pub fn parse_statement<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Statement<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse::<SolFatalContext<'inp, S>, _>(parser::statement, src)
  }

  /// Parses a Solidity block (`{ ... }` or `unchecked { ... }`) from `src` on the global
  /// allocator, stopping at the first error.
  pub fn parse_block<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Block<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse::<SolFatalContext<'inp, S>, _>(parser::block, src)
  }

  /// Parses a Solidity statement from `src` using the caller's allocator `alloc` and a [`Verbose`]
  /// emitter, returning both the parse outcome and collected parts/diagnostics.
  pub fn parse_statement_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> VerboseParse<'inp, Statement<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts::new_in(Verbose::new_in(alloc.clone()), alloc);
    parse_in::<SolVerboseContext<'inp, S, A>, _>(parser::statement, src, parts)
  }

  /// Parses a Solidity block (`{ ... }`) from `src` using the caller's allocator `alloc` and a
  /// [`Verbose`] emitter, returning both the parse outcome and collected parts/diagnostics.
  pub fn parse_block_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> VerboseParse<'inp, Block<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts::new_in(Verbose::new_in(alloc.clone()), alloc);
    parse_in::<SolVerboseContext<'inp, S, A>, _>(parser::block, src, parts)
  }

  /// Parses a Solidity block (`{ ... }`) with a [`Fatal`] emitter in caller's allocator `alloc`.
  pub fn parse_block_fatal_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> FatalParse<'inp, Block<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts::new_in(Fatal, alloc);
    parse_in::<SolFatalContext<'inp, S, A>, _>(parser::block, src, parts)
  }
}

#[cfg(any(feature = "std", feature = "alloc"))]
pub use convenience::{
  FatalParse, VerboseParse, parse_block, parse_block_fatal_in, parse_block_in, parse_expression,
  parse_statement, parse_statement_in, parse_type_name,
};
