use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  SimpleSpan,
  error::{Malformed, UnexpectedSuffix},
  utils::{DisplayHuman, Lexeme},
};

use crate::Lxr;

/// Knowledge marker for a decimal number literal of language `L`.
#[derive(PartialEq, Eq, Clone, Copy, Hash)]
pub struct DecimalLiteral<L>(L);

impl<L> core::fmt::Debug for DecimalLiteral<L>
where
  L: core::fmt::Debug,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.debug_tuple("DecimalLiteral").field(&self.0).finish()
  }
}

impl<L: Lxr> DecimalLiteral<L> {
  pub(crate) const INIT: Self = Self(L::INIT);
}

impl<L: Lxr> core::fmt::Display for DecimalLiteral<L> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    write!(f, "{} decimal number literal", self.0)
  }
}

impl<L: Lxr> DisplayHuman for DecimalLiteral<L> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    core::fmt::Display::fmt(self, f)
  }
}

/// Lexing error for decimal number literals.
#[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum DecimalError<L, Char = char> {
  /// Leading zeros are not allowed in decimal literals (e.g. `01`, `0012`).
  #[from(skip)]
  LeadingZeros(Lexeme<Char>),
  /// Malformed decimal literal (e.g. `12_34` in Yul, or `1__2` / `1_` in Solidity).
  Malformed(Malformed<DecimalLiteral<L>>),
  /// Unexpected identifier-like suffix following a decimal literal (e.g. `123a`).
  UnexpectedSuffix(UnexpectedSuffix<Char, DecimalLiteral<L>>),
}

impl<Char, L> DecimalError<L, Char>
where
  L: Lxr,
{
  /// Creates an unexpected-suffix error for a decimal literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn unexpected_suffix(token: SimpleSpan, suffix: Lexeme<Char>) -> Self {
    Self::UnexpectedSuffix(
      UnexpectedSuffix::new(token, suffix).with_knowledge_const(DecimalLiteral::INIT),
    )
  }

  /// Creates a malformed decimal literal error.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn malformed(span: SimpleSpan) -> Self {
    Self::Malformed(Malformed::with_knowledge(span, DecimalLiteral::INIT))
  }
}

impl<L, Char> core::fmt::Display for DecimalError<L, Char>
where
  Char: DisplayHuman,
  L: Lxr,
{
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::LeadingZeros(l) => {
        if l.is_char() {
          f.write_str("leading zero is not allowed in decimal literal")
        } else {
          f.write_str("leading zeros are not allowed in decimal literal")
        }
      }
      Self::UnexpectedSuffix(suffix) => match suffix.suffix() {
        Lexeme::Char(pc) => {
          write!(
            f,
            "unexpected character '{}' at {} after decimal literal at {}",
            pc.char_ref().display(),
            pc.position(),
            suffix.token(),
          )
        }
        Lexeme::Range(span) => {
          write!(
            f,
            "unexpected suffix at {} after decimal literal at {}",
            span,
            suffix.token(),
          )
        }
      },
      Self::Malformed(malformed) => {
        write!(
          f,
          "malformed decimal literal at {}, {} decimal number literal must match ('{}')",
          malformed.span(),
          L::NAME,
          L::DECIMAL_NUMBER_PATTERN,
        )
      }
    }
  }
}

impl<Char, L> core::error::Error for DecimalError<L, Char>
where
  Char: DisplayHuman + core::fmt::Debug,
  L: Lxr,
{
}
