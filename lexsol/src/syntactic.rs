use core::marker::PhantomData;

use derive_more::{Display, From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  ScanLookahead, SimpleSpan, Slice,
  delimiter::DelimiterKind,
  punct::{CloseBrace, CloseBracket, CloseParen, Comma, OpenBrace, OpenBracket, OpenParen},
  utils::CowStr,
};

use crate::{
  Language, State,
  error::{Error, Errors},
  sol::syntactic as sol,
  text::SourceText,
  tk::{
    self, Aside, Scan,
    punct::{Pair, Punct},
  },
  yul::syntactic as yul,
};

/// Mode-switching syntactic lexer for Solidity and inline Yul `assembly` blocks.
///
/// The active language and `assembly` brace nesting depth are stored in [`State`]. When scanning
/// inside [`State::assembly()`], `{` increments the depth and `}` decrements it, automatically
/// returning to [`State::solidity()`] as soon as the outermost `assembly` block closes.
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
    f.write_str("lexsol::syntactic::Lexer")
  }
}

/// Syntactic token emitted by [`Lexer`], tagged with its active language mode.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, From, IsVariant, TryUnwrap, Unwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Token<S> {
  /// A Solidity token.
  Sol(sol::Token<S>),
  /// A Yul token.
  Yul(yul::Token<S>),
}

/// Payload-free kind of a [`Token`], carrying the language mode in the kind.
#[derive(Debug, Display, Copy, Clone, PartialEq, Eq, Hash, From, IsVariant)]
pub enum TokenKind {
  /// A Solidity token kind.
  Sol(sol::TokenKind),
  /// A Yul token kind.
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
}

impl<'inp, S> tokora::Token<'inp> for Token<S>
where
  S: Slice<'inp> + Clone + core::fmt::Debug + 'inp,
  S::Char: crate::text::CharUnit,
{
  type Kind = TokenKind;
  type Error = Errors<S::Char>;

  const SURFACES_TRIVIA: bool = false;
  const SCAN_LOOKAHEAD: ScanLookahead = ScanLookahead::Unbounded;

  #[inline(always)]
  fn kind(&self) -> Self::Kind {
    Token::kind(self)
  }

  #[inline(always)]
  fn is_trivia(&self) -> bool {
    false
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
      Language::Solidity => sol::scan_sol(src, at, out, TokenKind::Sol, wrap_sol_errors),
      Language::Yul => {
        let scan = yul::scan_yul(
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
      TokenKind::Sol(k) => Token::Sol(sol::make_sol_token(k, text)),
      TokenKind::Yul(k) => Token::Yul(yul::make_yul_token(k, text)),
    }
  }
}

// ── Yul delimiter pairs over the combined token stream ──────────────────────────────────────────

/// Yul `{` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct YulOpenBrace;

/// Yul `}` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct YulCloseBrace;

/// Yul `{ ... }` delimiter pair for [`Token`], reporting [`DelimiterKind::Brace`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct YulBrace;

/// Yul `(` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct YulOpenParen;

/// Yul `)` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct YulCloseParen;

/// Yul `( ... )` delimiter pair for [`Token`], reporting [`DelimiterKind::Paren`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct YulParen;

/// Yul `,` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct YulComma;

impl<'inp, S> Punct<'inp, Token<S>> for YulOpenBrace
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = OpenBrace<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("{")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Yul(yul::TokenKind::LBrace)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    OpenBrace::new(span).change_language()
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for YulCloseBrace
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = CloseBrace<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("}")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Yul(yul::TokenKind::RBrace)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    CloseBrace::new(span).change_language()
  }
}

impl<'inp, S> Pair<'inp, Token<S>> for YulBrace
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type Open = YulOpenBrace;
  type Close = YulCloseBrace;
  const KIND: DelimiterKind = DelimiterKind::Brace;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("{}")
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for YulOpenParen
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = OpenParen<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("(")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Yul(yul::TokenKind::LParen)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    OpenParen::new(span).change_language()
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for YulCloseParen
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = CloseParen<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static(")")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Yul(yul::TokenKind::RParen)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    CloseParen::new(span).change_language()
  }
}

impl<'inp, S> Pair<'inp, Token<S>> for YulParen
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type Open = YulOpenParen;
  type Close = YulCloseParen;
  const KIND: DelimiterKind = DelimiterKind::Paren;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("()")
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for YulComma
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = Comma<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static(",")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Yul(yul::TokenKind::Comma)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    Comma::new(span).change_language()
  }
}

// ── Solidity delimiter pairs & punctuators over the combined token stream ───────────────────────

/// Solidity `{` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolOpenBrace;

/// Solidity `}` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolCloseBrace;

/// Solidity `{ ... }` delimiter pair for [`Token`], reporting [`DelimiterKind::Brace`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolBrace;

/// Solidity `(` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolOpenParen;

/// Solidity `)` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolCloseParen;

/// Solidity `( ... )` delimiter pair for [`Token`], reporting [`DelimiterKind::Paren`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolParen;

/// Solidity `[` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolOpenBracket;

/// Solidity `]` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolCloseBracket;

/// Solidity `[ ... ]` delimiter pair for [`Token`], reporting [`DelimiterKind::Bracket`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolBracket;

/// Solidity `,` punctuator marker for [`Token`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolComma;

impl<'inp, S> Punct<'inp, Token<S>> for SolOpenBrace
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = OpenBrace<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("{")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Sol(sol::TokenKind::LBrace)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    OpenBrace::new(span).change_language()
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for SolCloseBrace
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = CloseBrace<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("}")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Sol(sol::TokenKind::RBrace)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    CloseBrace::new(span).change_language()
  }
}

impl<'inp, S> Pair<'inp, Token<S>> for SolBrace
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type Open = SolOpenBrace;
  type Close = SolCloseBrace;
  const KIND: DelimiterKind = DelimiterKind::Brace;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("{}")
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for SolOpenParen
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = OpenParen<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("(")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Sol(sol::TokenKind::LParen)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    OpenParen::new(span).change_language()
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for SolCloseParen
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = CloseParen<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static(")")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Sol(sol::TokenKind::RParen)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    CloseParen::new(span).change_language()
  }
}

impl<'inp, S> Pair<'inp, Token<S>> for SolParen
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type Open = SolOpenParen;
  type Close = SolCloseParen;
  const KIND: DelimiterKind = DelimiterKind::Paren;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("()")
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for SolOpenBracket
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = OpenBracket<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("[")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Sol(sol::TokenKind::LBracket)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    OpenBracket::new(span).change_language()
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for SolCloseBracket
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = CloseBracket<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("]")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Sol(sol::TokenKind::RBracket)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    CloseBracket::new(span).change_language()
  }
}

impl<'inp, S> Pair<'inp, Token<S>> for SolBracket
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type Open = SolOpenBracket;
  type Close = SolCloseBracket;
  const KIND: DelimiterKind = DelimiterKind::Bracket;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static("[]")
  }
}

impl<'inp, S> Punct<'inp, Token<S>> for SolComma
where
  Token<S>: tokora::Token<'inp, Kind = TokenKind>,
{
  type At<Sp, Lang: ?Sized> = Comma<Sp, (), Lang>;

  #[inline]
  fn name() -> CowStr {
    CowStr::from_static(",")
  }

  #[inline]
  fn kind() -> TokenKind {
    TokenKind::Sol(sol::TokenKind::Comma)
  }

  #[inline]
  fn at<Sp, Lang: ?Sized>(span: Sp) -> Self::At<Sp, Lang> {
    Comma::new(span).change_language()
  }
}
