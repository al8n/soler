use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan,
  delimiter::DelimiterKind,
  error::{Unclosed, UnexpectedLexeme},
  span::Spanned,
  utils::{
    CharLen, CowStr, DisplayHuman, EscapedLexeme, Lexeme, PositionedChar, knowledge::LineTerminator,
  },
};

use crate::{error::EscapeSequenceError, types::LitStrDelimiterKind};

/// Lexing error for regular string literals (`"..."` and `'...'`).
#[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum StringError<Char = char> {
  /// Non-printable or non-ASCII character(s) found in a regular string literal.
  #[from(skip)]
  Unsupported(Lexeme<Char>),
  /// Unescaped line terminator found in a string literal.
  UnexpectedLineTerminator(UnexpectedLexeme<Char, LineTerminator>),
  /// Unclosed string literal.
  Unclosed(Unclosed<LitStrDelimiterKind>),
  /// Invalid escape sequence found in a string literal.
  EscapeSequenceError(EscapeSequenceError<Char>),
  /// Other string literal error.
  Other(Spanned<CowStr>),
}

impl<Char> core::fmt::Display for StringError<Char>
where
  Char: DisplayHuman + CharLen,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Unclosed(unclosed) => {
        if unclosed.name_ref() == "'" {
          write!(
            f,
            "unclosed single-quoted string literal at {}",
            unclosed.span()
          )
        } else {
          write!(
            f,
            "unclosed double-quoted string literal at {}",
            unclosed.span()
          )
        }
      }
      Self::UnexpectedLineTerminator(err) => {
        write!(
          f,
          "unexpected line terminator '{}' in string literal",
          err.hint(),
        )
      }
      Self::EscapeSequenceError(err) => err.fmt(f),
      Self::Unsupported(lexeme) => match lexeme {
        Lexeme::Char(pc) => {
          write!(
            f,
            "unsupported character '{}' in string literal at {}",
            pc.char_ref().display(),
            pc.position(),
          )
        }
        Lexeme::Range(span) => {
          write!(f, "unsupported characters in string literal at {}", span)
        }
      },
      Self::Other(msg) => msg.fmt(f),
    }
  }
}

impl<Char> core::error::Error for StringError<Char> where
  Char: DisplayHuman + core::fmt::Debug + CharLen
{
}

impl<Char> StringError<Char> {
  /// Creates an unclosed string literal error.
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

  /// Creates an unclosed single-quoted string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unclosed_single_quote(span: SimpleSpan) -> Self {
    Self::unclosed(span, LitStrDelimiterKind::Single)
  }

  /// Creates an unclosed double-quoted string literal error.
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

  /// Creates an unsupported single character error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unsupported_character(ch: PositionedChar<Char>) -> Self {
    Self::Unsupported(Lexeme::Char(ch))
  }

  /// Creates an unsupported character range error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unsupported_characters(span: SimpleSpan) -> Self {
    Self::Unsupported(Lexeme::Range(span))
  }

  /// Creates an `Other` string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn other(span: SimpleSpan, message: impl Into<CowStr>) -> Self {
    Self::Other(Spanned::new(span, message.into()))
  }
}
