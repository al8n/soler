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
  block, contract_definition, contract_item, elementary_type_name, enum_definition,
  error_definition, event_definition, expression, function_definition, function_type_name,
  identifier, identifier_path, import_directive, inline_assembly, literal, mapping_type_name,
  modifier_block, modifier_definition, modifier_invocation, modifier_statement, override_specifier,
  parameter_list, pragma_directive, source_unit, source_unit_item, state_variable_declaration,
  statement, struct_definition, try_literal, type_name, user_defined_value_type_definition,
  using_directive,
};

#[cfg(any(feature = "std", feature = "alloc"))]
mod convenience {
  use core::alloc::Allocator;
  use std::alloc::Global;

  use lexsol::{
    text::SourceText,
    tk::{Fatal, Limits, PResult, Parts, Verbose, parse::parse_in},
  };
  use tokora::SimpleSpan;

  use crate::{
    ast::{Block, Expression, SourceUnit, Statement, TypeName},
    context::{SolFatalContext, SolVerboseContext},
    parser,
  };

  /// Default maximum nesting depth for `parsol`'s convenience entry points.
  ///
  /// Set to `64` (twice `tokora`'s default `32`, with single-level block descent and iterative
  /// `else if` chains): the largest power of two verified in CI debug builds on a 2 MiB thread
  /// with at least a 2x stack margin to spare (`2 * DEFAULT_MAX_DEPTH = 128` levels fit safely
  /// within 2 MiB across blocks, parenthesized expressions, right-associative chains, and nested
  /// mappings).
  ///
  /// Callers needing a higher or lower bound can override this directly via
  /// `lexsol::tk::Input::with(src, state, emitter, Limits::DEFAULT.with_levels(n))` or
  /// `Parts { limits: Limits::DEFAULT.with_levels(n), ..Parts::new_in(emitter, alloc) }`.
  pub const DEFAULT_MAX_DEPTH: usize = 64;

  /// Default [`Limits`] used by `parsol`'s convenience entry points (`levels = DEFAULT_MAX_DEPTH`).
  pub const DEFAULT_LIMITS: Limits = Limits::DEFAULT.with_levels(DEFAULT_MAX_DEPTH);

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

  /// Parses a complete Solidity source unit from `src` on the global allocator with
  /// [`DEFAULT_LIMITS`], stopping at the first error.
  pub fn parse_source_unit<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, SourceUnit<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Fatal, Global)
    };
    parse_in::<SolFatalContext<'inp, S>, _>(parser::source_unit, src, parts).0
  }

  /// Alias of [`parse_source_unit`]: parses a complete Solidity program (source unit) on the
  /// global allocator with [`DEFAULT_LIMITS`], stopping at the first error.
  #[inline]
  pub fn parse_program<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, SourceUnit<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    parse_source_unit(src)
  }

  /// Parses a complete Solidity source unit from `src` using the caller's allocator `alloc`,
  /// [`DEFAULT_LIMITS`], and a [`Verbose`] emitter.
  pub fn parse_source_unit_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> VerboseParse<'inp, SourceUnit<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Verbose::new_in(alloc.clone()), alloc)
    };
    parse_in::<SolVerboseContext<'inp, S, A>, _>(parser::source_unit, src, parts)
  }

  /// Parses a complete Solidity source unit from `src` with a [`Fatal`] emitter and
  /// [`DEFAULT_LIMITS`] in the caller's allocator `alloc`.
  pub fn parse_source_unit_fatal_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> FatalParse<'inp, SourceUnit<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Fatal, alloc)
    };
    parse_in::<SolFatalContext<'inp, S, A>, _>(parser::source_unit, src, parts)
  }

  /// Parses a Solidity type name from `src` on the global allocator with [`DEFAULT_LIMITS`],
  /// stopping at the first error.
  pub fn parse_type_name<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, TypeName<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Fatal, Global)
    };
    parse_in::<SolFatalContext<'inp, S>, _>(parser::type_name, src, parts).0
  }

  /// Parses a Solidity expression from `src` on the global allocator with [`DEFAULT_LIMITS`],
  /// stopping at the first error.
  pub fn parse_expression<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Expression<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Fatal, Global)
    };
    parse_in::<SolFatalContext<'inp, S>, _>(parser::expression, src, parts).0
  }

  /// Parses a Solidity statement from `src` on the global allocator with [`DEFAULT_LIMITS`],
  /// stopping at the first error.
  pub fn parse_statement<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Statement<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Fatal, Global)
    };
    parse_in::<SolFatalContext<'inp, S>, _>(parser::statement, src, parts).0
  }

  /// Parses a Solidity block (`{ ... }` or `unchecked { ... }`) from `src` on the global
  /// allocator with [`DEFAULT_LIMITS`], stopping at the first error.
  pub fn parse_block<'inp, S>(
    src: &'inp S,
  ) -> PResult<'inp, Block<S::Piece, SimpleSpan, Global>, SolFatalContext<'inp, S>>
  where
    S: SourceText<'inp> + ?Sized,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Fatal, Global)
    };
    parse_in::<SolFatalContext<'inp, S>, _>(parser::block, src, parts).0
  }

  /// Parses a Solidity statement from `src` using the caller's allocator `alloc`,
  /// [`DEFAULT_LIMITS`], and a [`Verbose`] emitter, returning both the parse outcome and collected
  /// parts/diagnostics.
  pub fn parse_statement_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> VerboseParse<'inp, Statement<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Verbose::new_in(alloc.clone()), alloc)
    };
    parse_in::<SolVerboseContext<'inp, S, A>, _>(parser::statement, src, parts)
  }

  /// Parses a Solidity block (`{ ... }`) from `src` using the caller's allocator `alloc`,
  /// [`DEFAULT_LIMITS`], and a [`Verbose`] emitter, returning both the parse outcome and collected
  /// parts/diagnostics.
  pub fn parse_block_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> VerboseParse<'inp, Block<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Verbose::new_in(alloc.clone()), alloc)
    };
    parse_in::<SolVerboseContext<'inp, S, A>, _>(parser::block, src, parts)
  }

  /// Parses a Solidity block (`{ ... }`) with a [`Fatal`] emitter and [`DEFAULT_LIMITS`] in the
  /// caller's allocator `alloc`.
  pub fn parse_block_fatal_in<'inp, S, A>(
    src: &'inp S,
    alloc: A,
  ) -> FatalParse<'inp, Block<S::Piece, SimpleSpan, A>, S, A>
  where
    S: SourceText<'inp> + ?Sized,
    A: Allocator + Clone,
  {
    let parts = Parts {
      limits: DEFAULT_LIMITS,
      ..Parts::new_in(Fatal, alloc)
    };
    parse_in::<SolFatalContext<'inp, S, A>, _>(parser::block, src, parts)
  }
}

#[cfg(any(feature = "std", feature = "alloc"))]
pub use convenience::{
  DEFAULT_LIMITS, DEFAULT_MAX_DEPTH, FatalParse, VerboseParse, parse_block, parse_block_fatal_in,
  parse_block_in, parse_expression, parse_program, parse_source_unit, parse_source_unit_fatal_in,
  parse_source_unit_in, parse_statement, parse_statement_in, parse_type_name,
};
