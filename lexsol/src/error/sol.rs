use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan,
  delimiter::DelimiterKind,
  error::{
    DefaultContainer, Errors as TokoraErrors, Unclosed, UnexpectedEot, UnexpectedLexeme,
    UnknownLexeme,
  },
  span::Spanned,
  utils::{
    CharLen, CowStr, DisplayHuman, EscapedLexeme, Lexeme, PositionedChar, knowledge::LineTerminator,
  },
};

use crate::{
  error::{BlockComment, EscapeSequenceError, HexStringError, StringError},
  sol::Solidity,
  types::LitStrDelimiterKind,
};

/// Knowledge marker for a Solidity hexadecimal number literal.
pub type HexadecimalLiteral = super::hex_number::HexadecimalLiteral<Solidity>;
/// Lexing error for Solidity hexadecimal number literals.
pub type HexadecimalError<Char = char> = super::hex_number::HexadecimalError<Solidity, Char>;
/// Knowledge marker for a Solidity decimal number literal.
pub type DecimalLiteral = super::decimal_number::DecimalLiteral<Solidity>;
/// Lexing error for Solidity decimal number literals.
pub type DecimalError<Char = char> = super::decimal_number::DecimalError<Solidity, Char>;

/// Lexing error for Solidity unicode string literals (`unicode"..."` and `unicode'...'`).
#[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum UnicodeStringError<Char = char> {
  /// Unescaped line terminator found in a unicode string literal.
  UnexpectedLineTerminator(UnexpectedLexeme<Char, LineTerminator>),
  /// Unclosed unicode string literal.
  Unclosed(Unclosed<LitStrDelimiterKind>),
  /// Invalid escape sequence found in a unicode string literal.
  EscapeSequenceError(EscapeSequenceError<Char>),
  /// Other unicode string literal error.
  Other(Spanned<CowStr>),
}

impl<Char> core::fmt::Display for UnicodeStringError<Char>
where
  Char: DisplayHuman + CharLen,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Unclosed(unclosed) => {
        if unclosed.name_ref() == "'" {
          write!(
            f,
            "unclosed single-quoted unicode string literal at {}",
            unclosed.span()
          )
        } else {
          write!(
            f,
            "unclosed double-quoted unicode string literal at {}",
            unclosed.span()
          )
        }
      }
      Self::UnexpectedLineTerminator(err) => {
        write!(
          f,
          "unexpected line terminator '{}' in unicode string literal",
          err.hint(),
        )
      }
      Self::EscapeSequenceError(err) => err.fmt(f),
      Self::Other(msg) => msg.fmt(f),
    }
  }
}

impl<Char> core::error::Error for UnicodeStringError<Char>
where
  Char: DisplayHuman + core::fmt::Debug + CharLen + 'static,
{
  fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
    match self {
      Self::UnexpectedLineTerminator(err) => Some(err),
      Self::Unclosed(err) => Some(err),
      Self::EscapeSequenceError(err) => Some(err),
      Self::Other(_) => None,
    }
  }
}

impl<Char> UnicodeStringError<Char> {
  /// Creates an unclosed unicode string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unclosed(span: SimpleSpan, delimiter: LitStrDelimiterKind) -> Self {
    match delimiter {
      LitStrDelimiterKind::Single => Self::Unclosed(Unclosed::new(
        span,
        DelimiterKind::Custom("lexsol::SingleQuote"),
        CowStr::from_static("'"),
      )),
      LitStrDelimiterKind::Double => Self::Unclosed(Unclosed::new(
        span,
        DelimiterKind::Custom("lexsol::DoubleQuote"),
        CowStr::from_static("\""),
      )),
    }
  }

  /// Creates an unclosed single-quoted unicode string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unclosed_single_quote(span: SimpleSpan) -> Self {
    Self::unclosed(span, LitStrDelimiterKind::Single)
  }

  /// Creates an unclosed double-quoted unicode string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unclosed_double_quote(span: SimpleSpan) -> Self {
    Self::unclosed(span, LitStrDelimiterKind::Double)
  }

  /// Creates an unexpected line terminator error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unexpected_line_terminator(lexeme: UnexpectedLexeme<Char, LineTerminator>) -> Self {
    Self::UnexpectedLineTerminator(lexeme)
  }

  /// Creates an unsupported escape character error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unsupported_escape_character(span: SimpleSpan, ch: PositionedChar<Char>) -> Self {
    Self::EscapeSequenceError(EscapeSequenceError::unsupported(
      EscapedLexeme::from_positioned_char(span, ch),
    ))
  }

  /// Creates an incomplete hexadecimal escape sequence error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn incomplete_hex_escape_sequence(span: SimpleSpan) -> Self {
    Self::EscapeSequenceError(EscapeSequenceError::incomplete_hex(span))
  }

  /// Creates an incomplete unicode escape sequence error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn incomplete_unicode_escape_sequence(span: SimpleSpan) -> Self {
    Self::EscapeSequenceError(EscapeSequenceError::incomplete_unicode(span))
  }

  /// Creates an `Other` unicode string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn other(span: SimpleSpan, message: impl Into<CowStr>) -> Self {
    Self::Other(Spanned::new(span, message.into()))
  }
}

/// Lexing error for Solidity.
#[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Error<Char = char> {
  /// Hexadecimal literal error.
  Hexadecimal(HexadecimalError<Char>),
  /// Decimal literal error.
  Decimal(DecimalError<Char>),
  /// Unicode string literal error.
  UnicodeString(UnicodeStringError<Char>),
  /// Regular string literal error.
  String(StringError<Char>),
  /// Hex string literal error.
  HexString(HexStringError<Char>),
  /// Unclosed `/* ... */` block comment.
  UnclosedBlockComment(Unclosed<BlockComment>),
  /// Unknown lexeme encountered during lexing.
  Unknown(UnknownLexeme<Char, Solidity>),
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
      Self::UnicodeString(err) => err.fmt(f),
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
  #[inline]
  fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
    match self {
      Self::Hexadecimal(err) => Some(err),
      Self::Decimal(err) => Some(err),
      Self::UnicodeString(err) => Some(err),
      Self::String(err) => Some(err),
      Self::HexString(err) => Some(err),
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
    Self::Unknown(UnknownLexeme::from_char(pos, ch, Solidity::new()))
  }

  /// Creates an unknown lexeme range error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unknown_lexeme(span: SimpleSpan) -> Self {
    Self::Unknown(UnknownLexeme::new(Lexeme::Range(span), Solidity::new()))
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
}

/// A collection of Solidity lexing errors.
pub type Errors<Char = char, Container = DefaultContainer<Error<Char>>> =
  TokoraErrors<Error<Char>, Container>;
