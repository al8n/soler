use derive_more::{From, IsVariant, TryUnwrap, Unwrap};

use crate::types::{LitHexStr, LitRegularStr, LitStrDelimiterKind};

/// The kind of a Solidity string literal.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant)]
pub enum LitStrKind {
  /// Empty string literal (`""` or `''`).
  Empty,
  /// Non-empty regular string literal (`"..."` or `'...'`).
  Regular,
  /// Hex string literal (`hex"..."` or `hex'...'`).
  Hex,
  /// Unicode string literal (`unicode"..."` or `unicode'...'`).
  Unicode,
}

/// An empty string literal (`""` or `''`).
///
/// Spec: [Solidity empty string literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.EmptyStringLiteral)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct LitEmptyStr<S = ()> {
  delimiter: LitStrDelimiterKind,
  source: S,
}

impl<S> LitEmptyStr<S> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  const fn new(source: S, delimiter: LitStrDelimiterKind) -> Self {
    Self { delimiter, source }
  }

  /// Creates an empty single-quoted string literal (`''`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn single(source: S) -> Self {
    Self::new(source, LitStrDelimiterKind::Single)
  }

  /// Creates an empty double-quoted string literal (`""`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn double(source: S) -> Self {
    Self::new(source, LitStrDelimiterKind::Double)
  }

  /// Returns the quote delimiter kind.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn delimiter_kind(&self) -> LitStrDelimiterKind {
    self.delimiter
  }

  /// Returns a reference to the source slice (`""` or `''`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    &self.source
  }

  /// Returns a copy of the source slice (`""` or `''`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source(&self) -> S
  where
    S: Copy,
  {
    self.source
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    self.source
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<F, U>(self, f: F) -> LitEmptyStr<U>
  where
    F: FnOnce(S) -> U,
  {
    LitEmptyStr::new(f(self.source), self.delimiter)
  }

  /// Returns a payload-free copy of this empty string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitEmptyStr<()> {
    LitEmptyStr::new((), self.delimiter)
  }
}

/// A Solidity unicode string literal (`unicode"..."` or `unicode'...'`).
///
/// Spec: [Solidity unicode string literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.UnicodeStringLiteral)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct LitUnicodeStr<S = ()> {
  delimiter: LitStrDelimiterKind,
  lit: S,
}

impl<S> LitUnicodeStr<S> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  const fn new(delimiter: LitStrDelimiterKind, lit: S) -> Self {
    Self { delimiter, lit }
  }

  /// Creates a single-quoted unicode string literal (`unicode'...'`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn single(lit: S) -> Self {
    Self::new(LitStrDelimiterKind::Single, lit)
  }

  /// Creates a double-quoted unicode string literal (`unicode"..."`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn double(lit: S) -> Self {
    Self::new(LitStrDelimiterKind::Double, lit)
  }

  /// Returns the quote delimiter kind.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn delimiter_kind(&self) -> LitStrDelimiterKind {
    self.delimiter
  }

  /// Returns a reference to the source slice (delimiters included).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    &self.lit
  }

  /// Returns a copy of the source slice (delimiters included).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source(&self) -> S
  where
    S: Copy,
  {
    self.lit
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    self.lit
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<F, U>(self, f: F) -> LitUnicodeStr<U>
  where
    F: FnOnce(S) -> U,
  {
    LitUnicodeStr::new(self.delimiter, f(self.lit))
  }

  /// Returns a payload-free copy of this unicode string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitUnicodeStr<()> {
    LitUnicodeStr::new(self.delimiter, ())
  }
}

/// A Solidity string literal.
///
/// Spec:
/// - [Solidity string literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.stringLiteral)
/// - [hex string](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.HexString)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum LitStr<S = ()> {
  /// Empty string literal.
  Empty(LitEmptyStr<S>),
  /// Non-empty regular string literal.
  Regular(LitRegularStr<S>),
  /// Hex string literal.
  Hex(LitHexStr<S>),
  /// Unicode string literal.
  Unicode(LitUnicodeStr<S>),
}

impl core::fmt::Display for LitStr {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match (self.delimiter_kind(), self.kind()) {
      (LitStrDelimiterKind::Single, LitStrKind::Empty) => {
        f.write_str("empty single-quoted string literal")
      }
      (LitStrDelimiterKind::Single, LitStrKind::Regular) => {
        f.write_str("non-empty single-quoted string literal")
      }
      (LitStrDelimiterKind::Single, LitStrKind::Hex) => {
        f.write_str("hexadecimal single-quoted string literal")
      }
      (LitStrDelimiterKind::Single, LitStrKind::Unicode) => {
        f.write_str("unicode single-quoted string literal")
      }
      (LitStrDelimiterKind::Double, LitStrKind::Empty) => {
        f.write_str("empty double-quoted string literal")
      }
      (LitStrDelimiterKind::Double, LitStrKind::Regular) => {
        f.write_str("non-empty double-quoted string literal")
      }
      (LitStrDelimiterKind::Double, LitStrKind::Hex) => {
        f.write_str("hexadecimal double-quoted string literal")
      }
      (LitStrDelimiterKind::Double, LitStrKind::Unicode) => {
        f.write_str("unicode double-quoted string literal")
      }
    }
  }
}

impl<S> From<LitStr<S>> for LitStrKind {
  #[inline]
  fn from(s: LitStr<S>) -> Self {
    s.kind()
  }
}

impl<S> From<&LitStr<S>> for LitStrKind {
  #[inline]
  fn from(s: &LitStr<S>) -> Self {
    s.kind()
  }
}

impl<S> LitStr<S> {
  /// Returns the quote delimiter kind.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn delimiter_kind(&self) -> LitStrDelimiterKind {
    match self {
      Self::Regular(non_empty) => non_empty.delimiter_kind(),
      Self::Hex(hex) => hex.delimiter_kind(),
      Self::Empty(empty) => empty.delimiter_kind(),
      Self::Unicode(unicode) => unicode.delimiter_kind(),
    }
  }

  /// Returns the kind of the string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn kind(&self) -> LitStrKind {
    match self {
      Self::Regular(_) => LitStrKind::Regular,
      Self::Hex(_) => LitStrKind::Hex,
      Self::Empty(_) => LitStrKind::Empty,
      Self::Unicode(_) => LitStrKind::Unicode,
    }
  }

  /// Returns a reference to the inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    match self {
      Self::Empty(e) => e.source_ref(),
      Self::Regular(r) => r.source_ref(),
      Self::Hex(h) => h.source_ref(),
      Self::Unicode(u) => u.source_ref(),
    }
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    match self {
      Self::Empty(e) => e.into_data(),
      Self::Regular(r) => r.into_data(),
      Self::Hex(h) => h.into_data(),
      Self::Unicode(u) => u.into_data(),
    }
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<F, U>(self, f: F) -> LitStr<U>
  where
    F: FnOnce(S) -> U,
  {
    match self {
      Self::Empty(e) => LitStr::Empty(e.map(f)),
      Self::Regular(r) => LitStr::Regular(r.map(f)),
      Self::Hex(h) => LitStr::Hex(h.map(f)),
      Self::Unicode(u) => LitStr::Unicode(u.map(f)),
    }
  }

  /// Returns a payload-free copy of this string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitStr {
    match self {
      Self::Empty(e) => LitStr::Empty(e.unit()),
      Self::Regular(r) => LitStr::Regular(r.unit()),
      Self::Hex(h) => LitStr::Hex(h.unit()),
      Self::Unicode(u) => LitStr::Unicode(u.unit()),
    }
  }
}
