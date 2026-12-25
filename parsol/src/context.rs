//! Dialect trait and token adapter for Solidity with embedded inline Yul `assembly`.

use core::alloc::Allocator;
use std::alloc::Global;

use lexsol::{
  State,
  syntactic::{
    Lexer as CombinedLexer, SolBrace, SolBracket, SolComma, SolParen, Token as CombinedToken,
    TokenKind as CombinedTokenKind,
  },
  text::SourceText,
  tk::{
    Context, Fatal, Lexer, ParserContext, Verbose,
    problem::{NonAssociativeChainOf, TooFewOf},
    punct::{Pair, Punct},
  },
};
use paryul::{YulContext, YulToken};
use tokora::{SimpleSpan, Token};

use crate::error::{Error, SyntaxError};

mod sealed {
  pub trait Sealed {}
}

/// Sealed token trait for the combined Solidity + Yul syntactic token stream, exposing Solidity
/// delimiter pairs and punctuators alongside [`YulToken`].
pub trait SolToken<'inp>:
  Token<'inp, Kind = CombinedTokenKind> + YulToken<'inp> + sealed::Sealed
{
  /// Solidity `{ ... }` delimiter pair.
  type SolBrace: Pair<'inp, Self>;
  /// Solidity `( ... )` delimiter pair.
  type SolParen: Pair<'inp, Self>;
  /// Solidity `[ ... ]` delimiter pair.
  type SolBracket: Pair<'inp, Self>;
  /// Solidity `,` separator punctuator.
  type SolComma: Punct<'inp, Self>;
}

impl<S> sealed::Sealed for CombinedToken<S> {}

impl<'inp, S> SolToken<'inp> for CombinedToken<S>
where
  CombinedToken<S>: Token<'inp, Kind = CombinedTokenKind>,
  S: Clone,
{
  type SolBrace = SolBrace;
  type SolParen = SolParen;
  type SolBracket = SolBracket;
  type SolComma = SolComma;
}

/// Dialect trait for every Solidity grammar production.
///
/// Extends [`YulContext`] so embedded `assembly { ... }` blocks invoke [`paryul::block`] directly
/// on the same `Input` and allocator `C::Alloc`. Every `tokora` and `paryul` problem is listed
/// explicitly with no `BuiltIn` blanket and no `Alloc = DefaultAlloc` lock-in.
pub trait SolContext<'inp>:
  YulContext<'inp>
  + Context<
    'inp,
    Lexer: Lexer<
      'inp,
      Offset = usize,
      Span = SimpleSpan,
      State = State,
      Source: SourceText<'inp, Piece = Self::Text>,
      Token: SolToken<'inp> + YulToken<'inp, Slice = Self::Text>,
    >,
    Alloc: Allocator,
    Error: From<TooFewOf<'inp, Self>>
             + From<NonAssociativeChainOf<'inp, Self>>
             + From<SyntaxError<SimpleSpan>>,
  >
{
}

impl<'inp, C, S> SolContext<'inp> for C
where
  S: Clone,
  C: YulContext<'inp, Text = S>,
  C::Alloc: Allocator,
  C::Lexer: Lexer<'inp, Offset = usize, Span = SimpleSpan, State = State>,
  <C::Lexer as Lexer<'inp>>::Source: SourceText<'inp, Piece = S>,
  <C::Lexer as Lexer<'inp>>::Token: SolToken<'inp> + YulToken<'inp, Slice = S>,
  C::Error:
    From<TooFewOf<'inp, C>> + From<NonAssociativeChainOf<'inp, C>> + From<SyntaxError<SimpleSpan>>,
{
}

/// Default Solidity+Yul parser error type over source `S`.
pub type SolError<'inp, S> = Error<
  'inp,
  lexsol::error::Errors<<S as SourceText<'inp>>::Unit>,
  CombinedToken<<S as SourceText<'inp>>::Piece>,
  CombinedTokenKind,
  (),
>;

/// Solidity context that stops at the first error on allocator `A`.
pub type SolFatalContext<'inp, S, A = Global> =
  ParserContext<'inp, CombinedLexer<S>, SolError<'inp, S>, Fatal, (), A>;

/// Solidity context that collects all diagnostics in allocator `A`.
pub type SolVerboseContext<'inp, S, A = Global> = ParserContext<
  'inp,
  CombinedLexer<S>,
  SolError<'inp, S>,
  Verbose<SolError<'inp, S>, SimpleSpan, A>,
  (),
  A,
>;
