use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan,
  delimiter::DelimiterKind,
  error::{DefaultContainer, Errors as TokoraErrors, Unclosed, UnexpectedEot, UnknownLexeme},
  utils::{CharLen, CowStr, DisplayHuman, Lexeme},
};

use crate::{
  error::{BlockComment, HexStringError, StringError},
  types::LitStrDelimiterKind,
  yul::Yul,
};

/// Knowledge marker for a Yul hexadecimal number literal.
pub type HexadecimalLiteral = super::hex_number::HexadecimalLiteral<Yul>;
/// Lexing error for Yul hexadecimal number literals.
pub type HexadecimalError<Char = char> = super::hex_number::HexadecimalError<Yul, Char>;
/// Knowledge marker for a Yul decimal number literal.
pub type DecimalLiteral = super::decimal_number::DecimalLiteral<Yul>;
/// Lexing error for Yul decimal number literals.
pub type DecimalError<Char = char> = super::decimal_number::DecimalError<Yul, Char>;

/// Error for an empty regular string literal (`""` or `''`) in Yul.
#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash)]
pub struct EmptyStringError {
  span: SimpleSpan,
  kind: LitStrDelimiterKind,
}

impl core::fmt::Display for EmptyStringError {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self.kind {
      LitStrDelimiterKind::Single => {
        write!(f, "empty single-quoted string literal at {}", self.span)
      }
      LitStrDelimiterKind::Double => {
        write!(f, "empty double-quoted string literal at {}", self.span)
      }
    }
  }
}

impl core::error::Error for EmptyStringError {}

impl EmptyStringError {
  /// Creates a new empty string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn new(span: SimpleSpan, kind: LitStrDelimiterKind) -> Self {
    Self { span, kind }
  }

  /// Returns the span of the empty string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn span(&self) -> SimpleSpan {
    self.span
  }

  /// Returns the quote delimiter kind.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn kind(&self) -> LitStrDelimiterKind {
    self.kind
  }
}

/// Lexing error for Yul.
#[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Error<Char = char> {
  /// Hexadecimal literal error.
  Hexadecimal(HexadecimalError<Char>),
  /// Decimal literal error.
  Decimal(DecimalError<Char>),
  /// Empty regular string literal error.
  EmptyString(EmptyStringError),
  /// Regular string literal error.
  String(StringError<Char>),
  /// Hex string literal error.
  HexString(HexStringError<Char>),
  /// Unclosed `/* ... */` block comment.
  UnclosedBlockComment(Unclosed<BlockComment>),
  /// Unknown lexeme encountered during lexing.
  Unknown(UnknownLexeme<Char, Yul>),
  /// Unexpected end of input.
  UnexpectedEndOfInput(UnexpectedEot),
  /// Other lexing error.
  Other(CowStr),
}

impl<Char> Default for Error<Char> {
  #[inline]
  fn default() -> Self {
    Self::Other(CowStr::from_static("unknown lexing error"))
  }
}

impl<Char> From<&'static str> for Error<Char> {
  #[inline]
  fn from(s: &'static str) -> Self {
    Self::Other(CowStr::from_static(s))
  }
}

#[cfg(any(feature = "std", feature = "alloc"))]
impl<Char> From<std::string::String> for Error<Char> {
  #[inline]
  fn from(s: std::string::String) -> Self {
    Self::Other(CowStr::from(s))
  }
}

impl<Char> core::fmt::Display for Error<Char>
where
  Char: DisplayHuman + CharLen,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Hexadecimal(err) => err.fmt(f),
      Self::Decimal(err) => err.fmt(f),
      Self::EmptyString(err) => err.fmt(f),
      Self::String(err) => err.fmt(f),
      Self::HexString(err) => err.fmt(f),
      Self::UnclosedBlockComment(err) => write!(f, "unclosed block comment at {}", err.span()),
      Self::Unknown(lexeme) => match lexeme.lexeme() {
        Lexeme::Char(pc) => {
          write!(
            f,
            "unknown character '{}' encountered at {}",
            pc.char_ref().display(),
            pc.position(),
          )
        }
        Lexeme::Range(span) => write!(f, "unknown lexeme encountered at {}", span),
      },
      Self::UnexpectedEndOfInput(_) => f.write_str("unexpected end of input"),
      Self::Other(msg) => msg.fmt(f),
    }
  }
}

impl<Char> core::error::Error for Error<Char>
where
  Char: DisplayHuman + CharLen + core::fmt::Debug + 'static,
{
  fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
    match self {
      Self::Hexadecimal(err) => Some(err),
      Self::Decimal(err) => Some(err),
      Self::String(err) => Some(err),
      Self::HexString(err) => Some(err),
      Self::EmptyString(err) => Some(err),
      Self::UnclosedBlockComment(err) => Some(err),
      Self::Unknown(err) => Some(err),
      Self::UnexpectedEndOfInput(_) => None,
      Self::Other(_) => None,
    }
  }
}

impl<Char> Error<Char> {
  /// Creates an `Other` error with the given message.
  #[inline]
  pub fn other<M>(msg: M) -> Self
  where
    M: Into<CowStr>,
  {
    Self::Other(msg.into())
  }

  /// Creates an unknown character error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unknown_char(ch: Char, pos: usize) -> Self {
    Self::Unknown(UnknownLexeme::from_char(pos, ch, Yul::new()))
  }

  /// Creates an unknown lexeme range error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unknown_lexeme(span: SimpleSpan) -> Self {
    Self::Unknown(UnknownLexeme::new(Lexeme::Range(span), Yul::new()))
  }

  /// Creates an unclosed block comment error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unclosed_block_comment(span: SimpleSpan) -> Self {
    Self::UnclosedBlockComment(Unclosed::new(
      span,
      DelimiterKind::Custom("lexsol::BlockComment"),
      CowStr::from_static("/*"),
    ))
  }

  /// Creates an unexpected end of input error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unexpected_eoi(offset: usize) -> Self {
    Self::UnexpectedEndOfInput(UnexpectedEot::eot(offset))
  }

  /// Creates an empty single-quoted string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn empty_single_quote(span: SimpleSpan) -> Self {
    Self::EmptyString(EmptyStringError::new(span, LitStrDelimiterKind::Single))
  }

  /// Creates an empty double-quoted string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn empty_double_quote(span: SimpleSpan) -> Self {
    Self::EmptyString(EmptyStringError::new(span, LitStrDelimiterKind::Double))
  }
}

/// A collection of Yul lexing errors.
pub type Errors<Char = char, Container = DefaultContainer<Error<Char>>> =
  TokoraErrors<Error<Char>, Container>;
