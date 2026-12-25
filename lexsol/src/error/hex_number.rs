use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan,
  error::{IncompleteToken, Malformed, UnexpectedSuffix},
  utils::{DisplayHuman, Lexeme},
};

use crate::Lxr;

/// Knowledge marker for a hexadecimal number literal of language `L`.
#[derive(PartialEq, Eq, Clone, Copy, Hash)]
pub struct HexadecimalLiteral<L>(L);

impl<L> core::fmt::Debug for HexadecimalLiteral<L>
where
  L: core::fmt::Debug,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_tuple("HexadecimalLiteral").field(&self.0).finish()
  }
}

impl<L: Lxr> HexadecimalLiteral<L> {
  pub(crate) const INIT: Self = Self(L::INIT);
}

impl<L> core::fmt::Display for HexadecimalLiteral<L>
where
  L: core::fmt::Display,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    write!(f, "{} hex number literal", self.0)
  }
}

impl<L> DisplayHuman for HexadecimalLiteral<L>
where
  L: core::fmt::Display,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    core::fmt::Display::fmt(self, f)
  }
}

/// Lexing error for hexadecimal number literals.
#[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum HexadecimalError<L, Char = char> {
  /// Incomplete hexadecimal literal (`0x` with no following digits).
  Incomplete(IncompleteToken<HexadecimalLiteral<L>>),
  /// Malformed hexadecimal literal (e.g. `0X12`, `0xx12`, `0x_1`, `0x1_`, or `0x12_34` in Yul).
  Malformed(Malformed<HexadecimalLiteral<L>>),
  /// Unexpected identifier-like suffix following a valid hexadecimal literal (e.g. `0x1G`).
  UnexpectedSuffix(UnexpectedSuffix<Char, HexadecimalLiteral<L>>),
}

impl<Char, L> core::fmt::Display for HexadecimalError<L, Char>
where
  Char: DisplayHuman,
  L: Lxr,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Incomplete(_) => {
        f.write_str("incomplete hexadecimal literal, missing digits after '0x' prefix")
      }
      Self::UnexpectedSuffix(suffix) => match suffix.suffix() {
        Lexeme::Char(pc) => {
          write!(
            f,
            "unexpected character '{}' at {} after hexadecimal literal at {}",
            pc.char_ref().display(),
            pc.position(),
            suffix.token(),
          )
        }
        Lexeme::Range(span) => {
          write!(
            f,
            "unexpected suffix at {} after hexadecimal literal at {}",
            span,
            suffix.token(),
          )
        }
      },
      Self::Malformed(malformed) => {
        write!(
          f,
          "malformed hexadecimal literal at {}, {} hex number literal must match ('{}')",
          malformed.span(),
          L::NAME,
          L::HEX_NUMBER_PATTERN,
        )
      }
    }
  }
}

impl<L, Char> core::error::Error for HexadecimalError<L, Char>
where
  Char: DisplayHuman + core::fmt::Debug,
  L: Lxr,
{
}

impl<L, Char> HexadecimalError<L, Char>
where
  L: Lxr,
{
  /// Creates an unexpected-suffix error for a hexadecimal literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn unexpected_suffix(token: SimpleSpan, suffix: Lexeme<Char>) -> Self {
    Self::UnexpectedSuffix(
      UnexpectedSuffix::new(token, suffix).with_knowledge_const(HexadecimalLiteral::INIT),
    )
  }

  /// Creates a malformed hexadecimal literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn malformed(span: SimpleSpan) -> Self {
    Self::Malformed(Malformed::with_knowledge(span, HexadecimalLiteral::INIT))
  }

  /// Creates an incomplete hexadecimal literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn incomplete(span: SimpleSpan) -> Self {
    Self::Incomplete(IncompleteToken::with_knowledge(
      span,
      HexadecimalLiteral::INIT,
    ))
  }
}
