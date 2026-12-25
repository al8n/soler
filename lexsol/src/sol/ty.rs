use derive_more::{IsVariant, TryUnwrap, Unwrap};
use tokora::types::{LitFalse, LitTrue};

pub use denomination::*;
pub use fixed_bytes::*;
pub use int::*;
pub use keywords::*;
pub use reserved::*;
pub use string::*;
pub use uint::*;

use crate::types::{LitBool, LitDecimal, LitHexStr, LitHexadecimal, LitNumber, LitRegularStr};

mod denomination;
mod fixed_bytes;
mod int;
mod keywords;
mod reserved;
mod string;
mod uint;

/// A Solidity literal.
///
/// Spec: [Solidity literals](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.literal)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Lit<S = ()> {
  /// Boolean literal (`true` or `false`).
  Boolean(LitBool<S>),
  /// String literal (empty, regular, hex, or unicode).
  String(LitStr<S>),
  /// Number literal (decimal/rational/scientific or hexadecimal).
  Number(LitNumber<S>),
}

impl core::fmt::Display for Lit<()> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Boolean(b) => core::fmt::Display::fmt(b, f),
      Self::String(s) => core::fmt::Display::fmt(s, f),
      Self::Number(n) => core::fmt::Display::fmt(n, f),
    }
  }
}

impl<S> core::convert::From<LitRegularStr<S>> for Lit<S> {
  #[inline]
  fn from(lit: LitRegularStr<S>) -> Self {
    Self::String(lit.into())
  }
}

impl<S> core::convert::From<LitHexStr<S>> for Lit<S> {
  #[inline]
  fn from(lit: LitHexStr<S>) -> Self {
    Self::String(lit.into())
  }
}

impl<S> core::convert::From<LitEmptyStr<S>> for Lit<S> {
  #[inline]
  fn from(lit: LitEmptyStr<S>) -> Self {
    Self::String(lit.into())
  }
}

impl<S> core::convert::From<LitUnicodeStr<S>> for Lit<S> {
  #[inline]
  fn from(lit: LitUnicodeStr<S>) -> Self {
    Self::String(lit.into())
  }
}

impl<S> Lit<S> {
  /// Creates a `true` literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_true(s: S) -> Self {
    Self::Boolean(LitBool::True(LitTrue::new((), s)))
  }

  /// Creates a `false` literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_false(s: S) -> Self {
    Self::Boolean(LitBool::False(LitFalse::new((), s)))
  }

  /// Creates a decimal number literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_decimal(s: S) -> Self {
    Self::Number(LitNumber::Decimal(LitDecimal::new(s)))
  }

  /// Creates a hexadecimal number literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_hexadecimal(s: S) -> Self {
    Self::Number(LitNumber::Hexadecimal(LitHexadecimal::new(s)))
  }

  /// Creates an empty single-quoted string literal (`''`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_empty_single_quoted_string(s: S) -> Self {
    Self::String(LitStr::Empty(LitEmptyStr::single(s)))
  }

  /// Creates an empty double-quoted string literal (`""`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_empty_double_quoted_string(s: S) -> Self {
    Self::String(LitStr::Empty(LitEmptyStr::double(s)))
  }

  /// Creates a single-quoted regular string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_single_quoted_regular_string(s: S) -> Self {
    Self::String(LitStr::Regular(LitRegularStr::single(s)))
  }

  /// Creates a double-quoted regular string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_double_quoted_regular_string(s: S) -> Self {
    Self::String(LitStr::Regular(LitRegularStr::double(s)))
  }

  /// Creates a single-quoted hex string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_single_quoted_hex_string(s: S) -> Self {
    Self::String(LitStr::Hex(LitHexStr::single(s)))
  }

  /// Creates a double-quoted hex string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_double_quoted_hex_string(s: S) -> Self {
    Self::String(LitStr::Hex(LitHexStr::double(s)))
  }

  /// Creates a single-quoted unicode string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_single_quoted_unicode_string(s: S) -> Self {
    Self::String(LitStr::Unicode(LitUnicodeStr::single(s)))
  }

  /// Creates a double-quoted unicode string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_double_quoted_unicode_string(s: S) -> Self {
    Self::String(LitStr::Unicode(LitUnicodeStr::double(s)))
  }

  /// Returns a reference to the inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    match self {
      Self::Boolean(b) => b.source_ref(),
      Self::String(s) => s.source_ref(),
      Self::Number(n) => n.source_ref(),
    }
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    match self {
      Self::Boolean(b) => b.into_data(),
      Self::String(s) => s.into_data(),
      Self::Number(n) => n.into_data(),
    }
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<F, U>(self, f: F) -> Lit<U>
  where
    F: FnOnce(S) -> U,
  {
    match self {
      Self::Boolean(b) => Lit::Boolean(b.map(f)),
      Self::String(s) => Lit::String(s.map(f)),
      Self::Number(n) => Lit::Number(n.map(f)),
    }
  }

  /// Returns a payload-free copy of this literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> Lit {
    match self {
      Self::Boolean(l) => Lit::Boolean(l.unit()),
      Self::String(l) => Lit::String(l.unit()),
      Self::Number(l) => Lit::Number(l.unit()),
    }
  }
}
