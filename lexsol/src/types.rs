use core::marker::PhantomData;

use derive_more::{Display, From, IsVariant, TryUnwrap, Unwrap};
use tokora::{span::Spanned, types::Ident};

/// Shared keyword marker types.
pub mod keywords;

/// The `true` literal.
pub type LitTrue<S = (), Lang = ()> = tokora::types::LitTrue<S, (), Lang>;

/// The `false` literal.
pub type LitFalse<S = (), Lang = ()> = tokora::types::LitFalse<S, (), Lang>;

/// A boolean literal (`true` or `false`).
///
/// Spec:
/// - [Yul boolean literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulBoolean)
/// - [Solidity boolean literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.booleanLiteral)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum LitBool<S = (), Lang: ?Sized = ()> {
  /// The `true` literal.
  True(LitTrue<S, Lang>),
  /// The `false` literal.
  False(LitFalse<S, Lang>),
}

impl<S, Lang: ?Sized> core::fmt::Display for LitBool<S, Lang> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::True(_) => "true".fmt(f),
      Self::False(_) => "false".fmt(f),
    }
  }
}

impl<S, Lang: ?Sized> LitBool<S, Lang> {
  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<U>(self, f: impl FnOnce(S) -> U) -> LitBool<U, Lang> {
    use tokora::{
      types::recovery::{Components, FromComponents as _},
      utils::IntoComponents as _,
    };
    match self {
      Self::True(s) => {
        let Components {
          span,
          payload,
          status,
        } = s.into_components();
        LitBool::True(LitTrue::from_components(Components {
          span,
          payload: f(payload),
          status,
        }))
      }
      Self::False(s) => {
        let Components {
          span,
          payload,
          status,
        } = s.into_components();
        LitBool::False(LitFalse::from_components(Components {
          span,
          payload: f(payload),
          status,
        }))
      }
    }
  }

  /// Returns a payload-free copy of this boolean literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitBool<(), Lang> {
    match self {
      Self::True(_) => LitBool::True(LitTrue::new((), ())),
      Self::False(_) => LitBool::False(LitFalse::new((), ())),
    }
  }

  /// Returns a reference to the inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    match self {
      Self::True(s) => s.data_ref(),
      Self::False(s) => s.data_ref(),
    }
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    use tokora::utils::IntoComponents as _;
    match self {
      Self::True(s) => s.into_components().payload,
      Self::False(s) => s.into_components().payload,
    }
  }

  /// Converts a spanned boolean literal into an [`Ident`].
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_identifier<Span>(this: Spanned<Self, Span>) -> Ident<S, Span, Lang> {
    let span = this.span;
    let source = this.data.into_data();
    Ident::new(span, source)
  }
}

/// The kind of a numeric literal.
#[derive(Debug, Display, Copy, Clone, PartialEq, Eq, Hash, IsVariant)]
pub enum LitNumberKind {
  /// Decimal number literal.
  #[display("decimal")]
  Decimal,
  /// Hexadecimal number literal.
  #[display("hexadecimal")]
  Hex,
}

/// A decimal number literal for Yul or Solidity.
///
/// Spec:
/// - [Yul decimal number literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.YulDecimalNumber)
/// - [Solidity decimal number literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.DecimalNumber)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct LitDecimal<S = (), Lang: ?Sized = ()> {
  lit: S,
  _lang: PhantomData<Lang>,
}

impl<Lang: ?Sized> core::fmt::Display for LitDecimal<(), Lang> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.write_str("decimal number literal")
  }
}

impl<S, Lang: ?Sized> LitDecimal<S, Lang> {
  /// Creates a new decimal literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn new(lit: S) -> Self {
    Self {
      lit,
      _lang: PhantomData,
    }
  }

  /// Returns a reference to the source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    &self.lit
  }

  /// Returns a copy of the source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source(&self) -> S
  where
    S: Copy,
  {
    self.lit
  }

  /// Converts a spanned decimal literal into an [`Ident`].
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_identifier<Span>(this: Spanned<Self, Span>) -> Ident<S, Span, Lang> {
    Ident::new(this.span, this.data.lit)
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<U>(self, f: impl FnOnce(S) -> U) -> LitDecimal<U, Lang> {
    LitDecimal {
      lit: f(self.lit),
      _lang: PhantomData,
    }
  }

  /// Returns a payload-free copy of this decimal literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitDecimal<(), Lang> {
    LitDecimal {
      lit: (),
      _lang: PhantomData,
    }
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    self.lit
  }
}

/// A hexadecimal number literal for Yul or Solidity.
///
/// Spec:
/// - [Yul hex number literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.YulHexNumber)
/// - [Solidity hex number literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.HexNumber)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct LitHexadecimal<S = (), Lang: ?Sized = ()> {
  lit: S,
  _lang: PhantomData<Lang>,
}

impl<Lang: ?Sized> core::fmt::Display for LitHexadecimal<(), Lang> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.write_str("hexadecimal number literal")
  }
}

impl<S, Lang: ?Sized> LitHexadecimal<S, Lang> {
  /// Creates a new hexadecimal literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn new(lit: S) -> Self {
    Self {
      lit,
      _lang: PhantomData,
    }
  }

  /// Returns a reference to the source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    &self.lit
  }

  /// Returns a copy of the source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source(&self) -> S
  where
    S: Copy,
  {
    self.lit
  }

  /// Converts a spanned hexadecimal literal into an [`Ident`].
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_identifier<Span>(this: Spanned<Self, Span>) -> Ident<S, Span, Lang> {
    Ident::new(this.span, this.data.lit)
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<U>(self, f: impl FnOnce(S) -> U) -> LitHexadecimal<U, Lang> {
    LitHexadecimal {
      lit: f(self.lit),
      _lang: PhantomData,
    }
  }

  /// Returns a payload-free copy of this hexadecimal literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitHexadecimal<(), Lang> {
    LitHexadecimal {
      lit: (),
      _lang: PhantomData,
    }
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    self.lit
  }
}

/// A numeric literal (decimal or hexadecimal).
///
/// Spec:
/// - [Yul hex number literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.YulHexNumber)
/// - [Yul decimal number literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.YulDecimalNumber)
/// - [Solidity number literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.numberLiteral)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum LitNumber<S = (), Lang: ?Sized = ()> {
  /// Decimal number literal.
  Decimal(LitDecimal<S, Lang>),
  /// Hexadecimal number literal.
  Hexadecimal(LitHexadecimal<S, Lang>),
}

impl<Lang: ?Sized> core::fmt::Display for LitNumber<(), Lang> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Decimal(d) => core::fmt::Display::fmt(d, f),
      Self::Hexadecimal(h) => core::fmt::Display::fmt(h, f),
    }
  }
}

impl<S, Lang: ?Sized> From<LitNumber<S, Lang>> for LitNumberKind {
  #[inline]
  fn from(num: LitNumber<S, Lang>) -> Self {
    num.kind()
  }
}

impl<S, Lang: ?Sized> From<&LitNumber<S, Lang>> for LitNumberKind {
  #[inline]
  fn from(num: &LitNumber<S, Lang>) -> Self {
    num.kind()
  }
}

impl<S, Lang: ?Sized> LitNumber<S, Lang> {
  /// Returns the kind of the number literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn kind(&self) -> LitNumberKind {
    match self {
      Self::Decimal(_) => LitNumberKind::Decimal,
      Self::Hexadecimal(_) => LitNumberKind::Hex,
    }
  }

  /// Returns a reference to the inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    match self {
      Self::Decimal(d) => d.source_ref(),
      Self::Hexadecimal(h) => h.source_ref(),
    }
  }

  /// Converts a spanned numeric literal into an [`Ident`].
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_identifier<Span>(this: Spanned<Self, Span>) -> Ident<S, Span, Lang> {
    let (span, data) = (this.span, this.data);
    Ident::new(span, data.into_data())
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<U>(self, f: impl FnOnce(S) -> U) -> LitNumber<U, Lang> {
    match self {
      Self::Decimal(s) => LitNumber::Decimal(s.map(f)),
      Self::Hexadecimal(s) => LitNumber::Hexadecimal(s.map(f)),
    }
  }

  /// Returns a payload-free copy of this numeric literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitNumber<(), Lang> {
    match self {
      Self::Decimal(d) => LitNumber::Decimal(d.unit()),
      Self::Hexadecimal(h) => LitNumber::Hexadecimal(h.unit()),
    }
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    match self {
      Self::Decimal(d) => d.into_data(),
      Self::Hexadecimal(h) => h.into_data(),
    }
  }
}

/// The quote delimiter kind of a string literal.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant, Display)]
pub enum LitStrDelimiterKind {
  /// Single quote `'`.
  #[display("'")]
  Single,
  /// Double quote `"`.
  #[display("\"")]
  Double,
}

/// A hex string literal (`hex"..."` or `hex'...'`).
///
/// Spec: [hex string](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.HexString)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct LitHexStr<S = (), Lang: ?Sized = ()> {
  delimiter: LitStrDelimiterKind,
  lit: S,
  _lang: PhantomData<Lang>,
}

impl<S, Lang: ?Sized> LitHexStr<S, Lang> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  const fn new(delimiter: LitStrDelimiterKind, lit: S) -> Self {
    Self {
      delimiter,
      lit,
      _lang: PhantomData,
    }
  }

  /// Creates a single-quoted hex string literal (`hex'...'`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn single(lit: S) -> Self {
    Self::new(LitStrDelimiterKind::Single, lit)
  }

  /// Creates a double-quoted hex string literal (`hex"..."`).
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

  /// Returns a payload-free copy of this hex string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitHexStr<(), Lang> {
    LitHexStr::new(self.delimiter, ())
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    self.lit
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<F, U>(self, f: F) -> LitHexStr<U, Lang>
  where
    F: FnOnce(S) -> U,
  {
    LitHexStr::new(self.delimiter, f(self.lit))
  }
}

/// A non-empty regular string literal (`"..."` or `'...'`).
///
/// Spec:
/// - [Solidity non-empty string literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.NonEmptyStringLiteral)
/// - [Yul string literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.YulStringLiteral)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct LitRegularStr<S = (), Lang: ?Sized = ()> {
  delimiter: LitStrDelimiterKind,
  lit: S,
  _lang: PhantomData<Lang>,
}

impl<S, Lang: ?Sized> LitRegularStr<S, Lang> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  const fn new(delimiter: LitStrDelimiterKind, lit: S) -> Self {
    Self {
      delimiter,
      lit,
      _lang: PhantomData,
    }
  }

  /// Creates a single-quoted regular string literal (`'...'`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn single(lit: S) -> Self {
    Self::new(LitStrDelimiterKind::Single, lit)
  }

  /// Creates a double-quoted regular string literal (`"..."`).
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

  /// Returns a payload-free copy of this string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitRegularStr<(), Lang> {
    LitRegularStr::new(self.delimiter, ())
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<F, U>(self, f: F) -> LitRegularStr<U, Lang>
  where
    F: FnOnce(S) -> U,
  {
    LitRegularStr::new(self.delimiter, f(self.lit))
  }
}
