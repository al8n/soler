#![doc = include_str!("../README.md")]
#![forbid(unsafe_code)]
#![cfg_attr(not(feature = "std"), no_std)]
#![cfg_attr(docsrs, feature(doc_cfg))]
#![cfg_attr(docsrs, allow(unused_attributes))]
#![deny(missing_docs)]

#[cfg(all(not(feature = "std"), feature = "alloc"))]
#[allow(unused_extern_crates)]
extern crate alloc as std;

#[cfg(feature = "std")]
#[allow(unused_extern_crates)]
extern crate std;

/// Re-exported lexer crate.
pub use lexsol;

/// Yul AST types parameterized by slice `S`, span `Span`, and allocator `A`.
pub mod ast;

/// Parser combinators over the context's allocator.
#[cfg(any(feature = "std", feature = "alloc"))]
#[cfg_attr(docsrs, doc(cfg(any(feature = "std", feature = "alloc"))))]
pub mod combinator;

/// Dialect trait and token adapter bridging standalone Yul and combined Solidity+Yul lexers.
#[cfg(any(feature = "std", feature = "alloc"))]
#[cfg_attr(docsrs, doc(cfg(any(feature = "std", feature = "alloc"))))]
pub mod context;

/// Parser error and diagnostic types for Yul.
pub mod error;

/// Yul grammar productions.
#[cfg(any(feature = "std", feature = "alloc"))]
#[cfg_attr(docsrs, doc(cfg(any(feature = "std", feature = "alloc"))))]
pub mod parser;

#[cfg(all(any(feature = "std", feature = "alloc"), feature = "solidity"))]
pub use context::{SolYulError, SolYulFatalContext, SolYulVerboseContext};
#[cfg(any(feature = "std", feature = "alloc"))]
pub use context::{YulContext, YulError, YulFatalContext, YulToken, YulVerboseContext};
#[cfg(any(feature = "std", feature = "alloc"))]
pub use parser::{
  block, expression, for_statement, function_call, function_definition, if_statement, path,
  program, statement, switch_statement, try_expression, try_path, variable_declaration,
};

#[cfg(any(feature = "std", feature = "alloc"))]
mod convenience {
  use core::alloc::Allocator;
  use std::alloc::Global;
  use std::vec::Vec;

  use lexsol::{
    text::SourceText,
    tk::{
      Fatal, PResult, Parts, Verbose,
      parse::{parse, parse_in},
    },
  };
  use tokora::SimpleSpan;

  use crate::{
    ast::{Block, Expression, Statement},
    context::{YulFatalContext, YulVerboseContext},
    parser,
  };

  /// Statement list parsed into allocator `A`.
  pub type Program<S, A = Global> = Vec<Statement<S, SimpleSpan, A>, A>;

  /// Outcome and collected parts of a verbose Yul parse over source `S` and allocator `A`.
  pub type VerboseParse<'inp, T, S, A = Global> = (
    PResult<'inp, T, YulVerboseContext<'inp, S, A>>,
    Parts<'inp, YulVerboseContext<'inp, S, A>>,
  );

  /// Outcome and collected parts of a fatal Yul parse over source `S` and allocator `A`.
  pub type FatalParse<'inp, T, S, A = Global> = (
    PResult<'inp, T, YulFatalContext<'inp, S, A>>,
    Parts<'inp, YulFatalContext<'inp, S, A>>,
  );

  /// Parses a single Yul block (`{ ... }`) from `src` on the global allocator, stopping at the
  /// first error.
  pub fn parse_block<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Block<S::Piece, SimpleSpan, Global>, YulFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse::<YulFatalContext<'inp, S>, _>(parser::block, src)
  }

  /// Parses a single Yul block (`{ ... }`) from `src` using the caller's allocator `alloc` and a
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
    parse_in::<YulVerboseContext<'inp, S, A>, _>(parser::block, src, parts)
  }

  /// Parses a single Yul statement from `src` on the global allocator, stopping at the first error.
  pub fn parse_statement<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Statement<S::Piece, SimpleSpan, Global>, YulFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse::<YulFatalContext<'inp, S>, _>(parser::statement, src)
  }

  /// Parses a single Yul expression from `src` on the global allocator, stopping at the first error.
  pub fn parse_expression<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Expression<S::Piece, SimpleSpan, Global>, YulFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse::<YulFatalContext<'inp, S>, _>(parser::expression, src)
  }

  /// Parses a sequence of Yul statements until end of source on the global allocator.
  pub fn parse_program<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Program<S::Piece, Global>, YulFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse::<YulFatalContext<'inp, S>, _>(parser::program, src)
  }

  /// Parses a sequence of Yul statements until end of source using the caller's allocator `alloc`.
  pub fn parse_program_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> VerboseParse<'inp, Program<S::Piece, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts::new_in(Verbose::new_in(alloc.clone()), alloc);
    parse_in::<YulVerboseContext<'inp, S, A>, _>(parser::program, src, parts)
  }

  /// Parses a single Yul block with [`Fatal`] emitter in caller's allocator `alloc`.
  pub fn parse_block_fatal_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> FatalParse<'inp, Block<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts::new_in(Fatal, alloc);
    parse_in::<YulFatalContext<'inp, S, A>, _>(parser::block, src, parts)
  }
}

#[cfg(any(feature = "std", feature = "alloc"))]
pub use convenience::{
  FatalParse, Program, VerboseParse, parse_block, parse_block_fatal_in, parse_block_in,
  parse_expression, parse_program, parse_program_in, parse_statement,
};
