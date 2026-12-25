use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan,
  delimiter::DelimiterKind,
  error::{Unclosed, UnexpectedLexeme},
  utils::{CowStr, DisplayHuman, Lexeme, PositionedChar, knowledge::LineTerminator},
};

use crate::types::LitStrDelimiterKind;

/// Lexing error for hex string literals (`hex"..."` and `hex'...'`).
#[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum HexStringError<Char = char> {
  /// Unclosed hex string literal.
  Unclosed(Unclosed<LitStrDelimiterKind>),
  /// Unsupported character(s) found in a hex string literal.
  #[from(skip)]
  Unsupported(Lexeme<Char>),
  /// Unexpected line terminator found in a hex string literal.
  UnexpectedLineTerminator(UnexpectedLexeme<Char, LineTerminator>),
  /// Leading underscore(s) in a hex string literal (e.g. `hex"_fe"`).
  #[from(skip)]
  LeadingUnderscore(Lexeme<Char>),
  /// Consecutive underscores in a hex string literal (e.g. `hex"fe__fe"`).
  #[from(skip)]
  ConsecutiveUnderscores(SimpleSpan),
  /// Unpaired hex digit in a hex string literal (e.g. `hex"f"`, `hex"fe_f"`).
  #[from(skip)]
  Unpaired(PositionedChar<Char>),
  /// Trailing underscore(s) in a hex string literal (e.g. `hex"fe_"`).
  #[from(skip)]
  TrailingUnderscore(Lexeme<Char>),
  /// Other hex string lexing error.
  Other(CowStr),
}

impl<Char> HexStringError<Char> {
  /// Creates an unclosed hex string literal error.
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

  /// Creates an unclosed single-quoted hex string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unclosed_single_quote(span: SimpleSpan) -> Self {
    Self::unclosed(span, LitStrDelimiterKind::Single)
  }

  /// Creates an unclosed double-quoted hex string literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unclosed_double_quote(span: SimpleSpan) -> Self {
    Self::unclosed(span, LitStrDelimiterKind::Double)
  }

  /// Creates an unexpected line terminator error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unexpected_line_terminator(lexeme: UnexpectedLexeme<Char, LineTerminator>) -> Self {
    Self::UnexpectedLineTerminator(lexeme)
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

  /// Creates a leading underscores range error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn leading_underscores(span: SimpleSpan) -> Self {
    Self::LeadingUnderscore(Lexeme::Range(span))
  }

  /// Creates a leading single underscore error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn leading_underscore(ch: PositionedChar<Char>) -> Self {
    Self::LeadingUnderscore(Lexeme::Char(ch))
  }

  /// Creates a consecutive underscores error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn consecutive_underscores(span: SimpleSpan) -> Self {
    Self::ConsecutiveUnderscores(span)
  }

  /// Creates a trailing underscores range error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn trailing_underscores(span: SimpleSpan) -> Self {
    Self::TrailingUnderscore(Lexeme::Range(span))
  }

  /// Creates a trailing single underscore error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn trailing_underscore(ch: PositionedChar<Char>) -> Self {
    Self::TrailingUnderscore(Lexeme::Char(ch))
  }

  /// Creates an unpaired hex digit error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unpaired(ch: PositionedChar<Char>) -> Self {
    Self::Unpaired(ch)
  }

  /// Creates an `Other` hex string lexing error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn other(message: impl Into<CowStr>) -> Self {
    Self::Other(message.into())
  }
}

impl<Char> core::fmt::Display for HexStringError<Char>
where
  Char: DisplayHuman,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Unclosed(err) => {
        if err.name_ref() == "'" {
          write!(
            f,
            "unclosed single-quoted hex string literal at {}",
            err.span()
          )
        } else {
          write!(
            f,
            "unclosed double-quoted hex string literal at {}",
            err.span()
          )
        }
      }
      Self::Unsupported(lexeme) => match lexeme {
        Lexeme::Range(span) => write!(
          f,
          "unsupported characters found in hex string literal at {}",
          span,
        ),
        Lexeme::Char(ch) => write!(
          f,
          "unsupported character '{}' found in hex string literal at {}",
          ch.char_ref().display(),
          ch.position(),
        ),
      },
      Self::UnexpectedLineTerminator(err) => {
        write!(
          f,
          "unexpected line terminator '{}' in hex string literal",
          err.hint(),
        )
      }
      Self::LeadingUnderscore(lexeme) => match lexeme {
        Lexeme::Range(span) => write!(
          f,
          "leading underscores found in hex string literal at {}",
          span,
        ),
        Lexeme::Char(ch) => write!(
          f,
          "leading underscore found in hex string literal at {}",
          ch.position(),
        ),
      },
      Self::ConsecutiveUnderscores(span) => write!(
        f,
        "consecutive underscores found in hex string literal at {}",
        span,
      ),
      Self::Unpaired(ch) => write!(
        f,
        "unpaired hex character '{}' found in hex string literal at {}",
        ch.char_ref().display(),
        ch.position(),
      ),
      Self::TrailingUnderscore(lexeme) => match lexeme {
        Lexeme::Range(span) => write!(
          f,
          "trailing underscores found in hex string literal at {}",
          span,
        ),
        Lexeme::Char(ch) => write!(
          f,
          "trailing underscore found in hex string literal at {}",
          ch.position(),
        ),
      },
      Self::Other(message) => message.fmt(f),
    }
  }
}

impl<Char> core::error::Error for HexStringError<Char> where Char: DisplayHuman + core::fmt::Debug {}
