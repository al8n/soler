//! Dialect trait and token adapter bridging standalone Yul and combined Solidity+Yul lexers.

use core::alloc::Allocator;
use std::alloc::Global;

use lexsol::{
  text::SourceText,
  tk::{
    Context, Fatal, Lexer, ParserContext, Verbose,
    problem::{
      Between, Leading, MissingElementOf, MissingSeparatorOf, Trailing, UnclosedOf,
      UnexpectedEndOf, UnexpectedSeparatorOf, UnexpectedTokenOf,
    },
    punct::{Pair, Punct},
  },
  yul::syntactic::{Token as YulTok, TokenKind as YulTokenKind},
};
use tokora::{
  SimpleSpan, Source, Token,
  punct::{Brace, Comma, Paren},
};

use crate::error::{
  Error, InvalidFunctionName, InvalidPathSegment, InvalidVariableName, SyntaxError,
};

mod sealed {
  pub trait Sealed {}
}

/// Token types that carry Yul tokens, implemented for standalone [`lexsol::yul::syntactic::Token`]
/// and (under `feature = "solidity"`) combined [`lexsol::syntactic::Token`].
pub trait YulToken<'inp>: Token<'inp> + sealed::Sealed {
  /// Source slice type carried by identifier, literal, and built-in tokens.
  type Slice: Clone;
  /// `{ ... }` delimiter pair for this token type.
  type BracePair: Pair<'inp, Self>;
  /// `( ... )` delimiter pair for this token type.
  type ParenPair: Pair<'inp, Self>;
  /// `,` separator punctuator for this token type.
  type CommaPunct: Punct<'inp, Self>;

  /// Wraps a Yul token kind into this lexer's token kind.
  fn kind_of(kind: YulTokenKind) -> Self::Kind;

  /// Extracts a Yul token kind if this token kind belongs to Yul.
  fn as_yul_kind(kind: Self::Kind) -> Option<YulTokenKind>;

  /// Extracts the underlying Yul token if this token belongs to Yul.
  fn into_yul_token(self) -> Option<YulTok<Self::Slice>>;
}

impl<S> sealed::Sealed for YulTok<S> {}

impl<'inp, S> YulToken<'inp> for YulTok<S>
where
  YulTok<S>: Token<'inp, Kind = YulTokenKind>,
  S: Clone,
{
  type Slice = S;
  type BracePair = Brace;
  type ParenPair = Paren;
  type CommaPunct = Comma;

  #[inline(always)]
  fn kind_of(kind: YulTokenKind) -> Self::Kind {
    kind
  }

  #[inline(always)]
  fn as_yul_kind(kind: Self::Kind) -> Option<YulTokenKind> {
    Some(kind)
  }

  #[inline(always)]
  fn into_yul_token(self) -> Option<YulTok<Self::Slice>> {
    Some(self)
  }
}

#[cfg(feature = "solidity")]
#[cfg_attr(docsrs, doc(cfg(feature = "solidity")))]
impl<S> sealed::Sealed for lexsol::syntactic::Token<S> {}

#[cfg(feature = "solidity")]
#[cfg_attr(docsrs, doc(cfg(feature = "solidity")))]
impl<'inp, S> YulToken<'inp> for lexsol::syntactic::Token<S>
where
  lexsol::syntactic::Token<S>: Token<'inp, Kind = lexsol::syntactic::TokenKind>,
  S: Clone,
{
  type Slice = S;
  type BracePair = lexsol::syntactic::YulBrace;
  type ParenPair = lexsol::syntactic::YulParen;
  type CommaPunct = lexsol::syntactic::YulComma;

  #[inline(always)]
  fn kind_of(kind: YulTokenKind) -> Self::Kind {
    lexsol::syntactic::TokenKind::Yul(kind)
  }

  #[inline(always)]
  fn as_yul_kind(kind: Self::Kind) -> Option<YulTokenKind> {
    match kind {
      lexsol::syntactic::TokenKind::Yul(k) => Some(k),
      lexsol::syntactic::TokenKind::Sol(_) => None,
    }
  }

  #[inline(always)]
  fn into_yul_token(self) -> Option<YulTok<Self::Slice>> {
    match self {
      Self::Yul(t) => Some(t),
      Self::Sol(_) => None,
    }
  }
}

/// Dialect trait for every Yul grammar production.
///
/// Every `tokora` problem used by Yul is listed explicitly here; there is no blanket `BuiltIn`
/// conversion and no `Alloc = DefaultAlloc` restriction, so any `Allocator` (such as a fixed arena)
/// satisfies `YulContext`.
pub trait YulContext<'inp>:
  Context<
    'inp,
    Lexer: Lexer<
      'inp,
      Offset = usize,
      Span = SimpleSpan,
      Source: Source<usize, Slice<'inp> = Self::Text>,
      Token: YulToken<'inp, Slice = Self::Text>,
    >,
    Alloc: Allocator,
    Error: From<UnexpectedTokenOf<'inp, Self>>
             + From<UnexpectedEndOf<'inp, Self>>
             + From<UnclosedOf<'inp, Self>>
             + From<MissingElementOf<'inp, Self>>
             + From<MissingSeparatorOf<'inp, Self, Between>>
             + From<UnexpectedSeparatorOf<'inp, Self, Leading>>
             + From<UnexpectedSeparatorOf<'inp, Self, Trailing>>
             + From<InvalidPathSegment<SimpleSpan>>
             + From<InvalidVariableName<SimpleSpan>>
             + From<InvalidFunctionName<SimpleSpan>>
             + From<SyntaxError<SimpleSpan>>,
  >
{
  /// Source slice type placed in parsed AST leaves.
  type Text: Clone;
}

impl<'inp, C, S> YulContext<'inp> for C
where
  S: Clone,
  C: Context<'inp>,
  C::Alloc: Allocator,
  C::Lexer: Lexer<'inp, Offset = usize, Span = SimpleSpan>,
  <C::Lexer as Lexer<'inp>>::Source: Source<usize, Slice<'inp> = S>,
  <C::Lexer as Lexer<'inp>>::Token: YulToken<'inp, Slice = S>,
  C::Error: From<UnexpectedTokenOf<'inp, C>>
    + From<UnexpectedEndOf<'inp, C>>
    + From<UnclosedOf<'inp, C>>
    + From<MissingElementOf<'inp, C>>
    + From<MissingSeparatorOf<'inp, C, Between>>
    + From<UnexpectedSeparatorOf<'inp, C, Leading>>
    + From<UnexpectedSeparatorOf<'inp, C, Trailing>>
    + From<InvalidPathSegment<SimpleSpan>>
    + From<InvalidVariableName<SimpleSpan>>
    + From<InvalidFunctionName<SimpleSpan>>
    + From<SyntaxError<SimpleSpan>>,
{
  type Text = S;
}

/// Default parser error type for standalone Yul parsing over source `S`.
pub type YulError<'inp, S> = Error<
  'inp,
  lexsol::yul::syntactic::Errors<'inp, S>,
  YulTok<<S as SourceText<'inp>>::Piece>,
  YulTokenKind,
  (),
>;

/// Standalone Yul context that stops at the first error on allocator `A`.
pub type YulFatalContext<'inp, S, A = Global> =
  ParserContext<'inp, lexsol::yul::syntactic::Lexer<S>, YulError<'inp, S>, Fatal, (), A>;

/// Standalone Yul context that collects all diagnostics in allocator `A`.
pub type YulVerboseContext<'inp, S, A = Global> = ParserContext<
  'inp,
  lexsol::yul::syntactic::Lexer<S>,
  YulError<'inp, S>,
  Verbose<YulError<'inp, S>, SimpleSpan, A>,
  (),
  A,
>;

/// Default parser error type for Yul parsed inside a combined Solidity+Yul input stream.
#[cfg(feature = "solidity")]
#[cfg_attr(docsrs, doc(cfg(feature = "solidity")))]
pub type SolYulError<'inp, S> = Error<
  'inp,
  lexsol::error::Errors<<S as SourceText<'inp>>::Unit>,
  lexsol::syntactic::Token<<S as SourceText<'inp>>::Piece>,
  lexsol::syntactic::TokenKind,
  (),
>;

/// Combined Solidity+Yul context that stops at the first error on allocator `A`.
#[cfg(feature = "solidity")]
#[cfg_attr(docsrs, doc(cfg(feature = "solidity")))]
pub type SolYulFatalContext<'inp, S, A = Global> =
  ParserContext<'inp, lexsol::syntactic::Lexer<S>, SolYulError<'inp, S>, Fatal, (), A>;

/// Combined Solidity+Yul context that collects all diagnostics in allocator `A`.
#[cfg(feature = "solidity")]
#[cfg_attr(docsrs, doc(cfg(feature = "solidity")))]
pub type SolYulVerboseContext<'inp, S, A = Global> = ParserContext<
  'inp,
  lexsol::syntactic::Lexer<S>,
  SolYulError<'inp, S>,
  Verbose<SolYulError<'inp, S>, SimpleSpan, A>,
  (),
  A,
>;
