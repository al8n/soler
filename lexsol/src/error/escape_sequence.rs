use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan,
  error::{
    FixedUnicodeEscapeError, HexEscapeError, IncompleteFixedUnicodeEscape, IncompleteHexEscape,
  },
  utils::{CharLen, DisplayHuman, EscapedLexeme, Lexeme},
};

/// Escape sequence error inside a regular or unicode string literal.
#[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum EscapeSequenceError<Char = char> {
  /// Malformed or incomplete `\xHH` hexadecimal escape sequence.
  Hexadecimal(HexEscapeError<Char>),
  /// Malformed or incomplete `\uHHHH` unicode escape sequence.
  Unicode(FixedUnicodeEscapeError<Char>),
  /// Unsupported escape character (e.g. `\o`).
  Unsupported(EscapedLexeme<Char>),
}

impl<Char> EscapeSequenceError<Char> {
  /// Creates an unsupported escape sequence error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unsupported(escaped_lexeme: EscapedLexeme<Char>) -> Self {
    Self::Unsupported(escaped_lexeme)
  }

  /// Creates an incomplete hexadecimal escape sequence error (`\x` with fewer than 2 hex digits).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn incomplete_hex(span: SimpleSpan) -> Self {
    Self::Hexadecimal(HexEscapeError::Incomplete(IncompleteHexEscape::new(span)))
  }

  /// Creates an incomplete unicode escape sequence error (`\u` with fewer than 4 hex digits).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn incomplete_unicode(span: SimpleSpan) -> Self {
    Self::Unicode(FixedUnicodeEscapeError::Incomplete(
      IncompleteFixedUnicodeEscape::new(span),
    ))
  }
}

impl<Char> core::fmt::Display for EscapeSequenceError<Char>
where
  Char: DisplayHuman + CharLen,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Hexadecimal(err) => err.fmt(f),
      Self::Unicode(err) => err.fmt(f),
      Self::Unsupported(escaped_lexeme) => match escaped_lexeme.lexeme_ref() {
        Lexeme::Char(pc) => {
          write!(
            f,
            "unsupported escape character '{}' at {}",
            pc.char_ref().display(),
            pc.position(),
          )
        }
        Lexeme::Range(span) => write!(f, "unsupported escape sequence at {}", span),
      },
    }
  }
}

impl<Char> core::error::Error for EscapeSequenceError<Char> where
  Char: DisplayHuman + core::fmt::Debug + CharLen
{
}
