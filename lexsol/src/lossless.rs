use core::marker::PhantomData;

use derive_more::{Display, From, IsVariant, TryUnwrap, Unwrap};
use tokora::{ScanLookahead, SimpleSpan, Slice};

use crate::{
  Language, State,
  error::{Error, Errors},
  sol::lossless as sol,
  text::SourceText,
  tk::{self, Aside, Scan},
  yul::lossless as yul,
};

/// Mode-switching lossless lexer for Solidity and inline Yul `assembly` blocks.
///
/// Surfaces every byte of the source as a token or error, preserving whitespace and comments while
/// tracking `assembly` brace nesting depth in [`State`].
pub struct Lexer<S: ?Sized = str>(PhantomData<fn(&S)>);

impl<S: ?Sized> Clone for Lexer<S> {
  #[inline(always)]
  fn clone(&self) -> Self {
    *self
  }
}

impl<S: ?Sized> Copy for Lexer<S> {}

impl<S: ?Sized> Default for Lexer<S> {
  #[inline(always)]
  fn default() -> Self {
    Self(PhantomData)
  }
}

impl<S: ?Sized> core::fmt::Debug for Lexer<S> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.write_str("lexsol::lossless::Lexer")
  }
}

/// Lossless token emitted by [`Lexer`], tagged with its active language mode.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Token<S> {
  /// A Solidity lossless token.
  Sol(sol::Token<S>),
  /// A Yul lossless token.
  Yul(yul::Token<S>),
}

/// Payload-free kind of a lossless [`Token`], carrying the language mode in the kind.
#[derive(Debug, Display, Copy, Clone, PartialEq, Eq, Hash, From, IsVariant)]
pub enum TokenKind {
  /// A Solidity lossless token kind.
  Sol(sol::TokenKind),
  /// A Yul lossless token kind.
  Yul(yul::TokenKind),
}

impl<S> Token<S> {
  /// Returns the payload-free kind of this token.
  #[inline(always)]
  pub const fn kind(&self) -> TokenKind {
    match self {
      Self::Sol(tok) => TokenKind::Sol(tok.kind()),
      Self::Yul(tok) => TokenKind::Yul(tok.kind()),
    }
  }

  /// Returns `true` if this token is whitespace or a comment.
  #[inline(always)]
  pub const fn is_trivia(&self) -> bool {
    match self {
      Self::Sol(tok) => tok.is_trivia(),
      Self::Yul(tok) => tok.is_trivia(),
    }
  }
}

impl<'inp, S> tokora::Token<'inp> for Token<S>
where
  S: Slice<'inp> + Clone + core::fmt::Debug + 'inp,
  S::Char: crate::text::CharUnit,
{
  type Kind = TokenKind;
  type Error = Errors<S::Char>;

  const SURFACES_TRIVIA: bool = true;
  const SCAN_LOOKAHEAD: ScanLookahead = ScanLookahead::Unbounded;

  #[inline(always)]
  fn kind(&self) -> Self::Kind {
    Token::kind(self)
  }

  #[inline(always)]
  fn is_trivia(&self) -> bool {
    Token::is_trivia(self)
  }
}

#[cold]
#[inline(never)]
fn wrap_sol_errors<U>(errors: crate::error::sol::Errors<U>) -> Errors<U> {
  errors.into_iter().map(Error::Sol).collect()
}

#[cold]
#[inline(never)]
fn wrap_yul_errors<U>(errors: crate::error::yul::Errors<U>) -> Errors<U> {
  errors.into_iter().map(Error::Yul).collect()
}

impl<'inp, S> tk::Lexer<'inp> for Lexer<S>
where
  S: SourceText<'inp> + ?Sized,
{
  type Offset = usize;
  type Source = S;
  type Token = Token<S::Piece>;
  type State = State;
  type Scratch = ();
  type Span = SimpleSpan;

  #[inline(always)]
  fn scan(
    src: &'inp Self::Source,
    at: Self::Offset,
    state: &mut Self::State,
    out: &mut Aside<Self::Token, tk::LexErrorOf<'inp, Self>>,
    (): &mut Self::Scratch,
  ) -> Scan<TokenKind> {
    match state.language() {
      Language::Solidity => sol::scan_sol_lossless(src, at, out, TokenKind::Sol, wrap_sol_errors),
      Language::Yul => {
        let scan = yul::scan_yul_lossless(
          src,
          at,
          state.evm_version(),
          out,
          TokenKind::Yul,
          wrap_yul_errors,
        );
        match &scan {
          Scan::Token {
            kind: TokenKind::Yul(yul::TokenKind::LBrace),
            ..
          } => state.on_yul_lbrace(),
          Scan::Token {
            kind: TokenKind::Yul(yul::TokenKind::RBrace),
            ..
          } => state.on_yul_rbrace(),
          _ => {}
        }
        scan
      }
    }
  }

  #[inline(always)]
  fn token(kind: TokenKind, text: S::Piece) -> Self::Token {
    match kind {
      TokenKind::Sol(k) => Token::Sol(sol::make_sol_lossless_token(k, text)),
      TokenKind::Yul(k) => Token::Yul(yul::make_yul_lossless_token(k, text)),
    }
  }
}
