//! Non-allocating Solidity AST leaf types (no allocator parameter).

use core::fmt;

use derive_more::{Display, IsVariant};
use lexsol::{
  sol::{Denomination, FixedBytes, Int, LitStr, Uint},
  types::{LitBool, LitNumber},
};
use tokora::{
  SimpleSpan,
  span::{AsSpan, Spanned},
  types::Ident,
};

/// A Solidity identifier leaf (`foo`, `_`, `from`, `revert`, etc.).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct Identifier<S, Span = SimpleSpan> {
  ident: Ident<S, Span>,
}

impl<S, Span> AsSpan<Span> for Identifier<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    self.ident.span_ref()
  }
}

impl<S, Span> From<Ident<S, Span>> for Identifier<S, Span> {
  #[inline(always)]
  fn from(ident: Ident<S, Span>) -> Self {
    Self::new(ident)
  }
}

impl<S, Span> From<Identifier<S, Span>> for Ident<S, Span> {
  #[inline(always)]
  fn from(value: Identifier<S, Span>) -> Self {
    value.ident
  }
}

impl<S: fmt::Display, Span> fmt::Display for Identifier<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(self.ident.source_ref(), f)
  }
}

impl<S, Span> Identifier<S, Span> {
  /// Creates a new identifier wrapper.
  #[inline(always)]
  pub const fn new(ident: Ident<S, Span>) -> Self {
    Self { ident }
  }

  /// Creates an identifier from its span and source slice.
  #[inline(always)]
  pub const fn from_parts(span: Span, data: S) -> Self {
    Self {
      ident: Ident::new(span, data),
    }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.ident.span()
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    self.ident.span_ref()
  }

  /// Returns a reference to the underlying [`Ident`].
  #[inline(always)]
  pub const fn ident(&self) -> &Ident<S, Span> {
    &self.ident
  }

  /// Returns a reference to the source slice.
  #[inline(always)]
  pub const fn source_ref(&self) -> &S {
    self.ident.source_ref()
  }

  /// Consumes the identifier and returns its source slice.
  #[inline(always)]
  pub fn into_data(self) -> S {
    self.ident.into_data()
  }
}

/// Storage location specifier for variables and parameters.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum DataLocation {
  /// `memory`
  #[display("memory")]
  Memory,
  /// `storage`
  #[display("storage")]
  Storage,
  /// `calldata`
  #[display("calldata")]
  Calldata,
  /// `transient` (EIP-1153 transient storage on state variables)
  #[display("transient")]
  Transient,
}

/// Visibility specifier for functions and state variables.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum Visibility {
  /// `public`
  #[display("public")]
  Public,
  /// `private`
  #[display("private")]
  Private,
  /// `internal`
  #[display("internal")]
  Internal,
  /// `external`
  #[display("external")]
  External,
}

/// State mutability specifier for functions and `address` types.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum StateMutability {
  /// `pure`
  #[display("pure")]
  Pure,
  /// `view`
  #[display("view")]
  View,
  /// `payable`
  #[display("payable")]
  Payable,
}

/// Mutability specifier for state/local variables.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum VariableMutability {
  /// `constant`
  #[display("constant")]
  Constant,
  /// `immutable`
  #[display("immutable")]
  Immutable,
}

/// Kind of a Solidity elementary type name.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum ElementaryTypeKind<S> {
  /// `address`
  Address,
  /// `address payable`
  AddressPayable,
  /// `bool`
  Bool,
  /// `string`
  String,
  /// Dynamic `bytes`
  Bytes,
  /// Fixed-size `bytes1`..`bytes32`
  FixedBytes(FixedBytes),
  /// Signed integer `int`, `int8`..`int256`
  Int(Int),
  /// Unsigned integer `uint`, `uint8`..`uint256`
  Uint(Uint),
  /// Signed fixed-point `fixed` / `fixedMxN`
  Fixed(S),
  /// Unsigned fixed-point `ufixed` / `ufixedMxN`
  UFixed(S),
}

impl<S: fmt::Display> fmt::Display for ElementaryTypeKind<S> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Address => f.write_str("address"),
      Self::AddressPayable => f.write_str("address payable"),
      Self::Bool => f.write_str("bool"),
      Self::String => f.write_str("string"),
      Self::Bytes => f.write_str("bytes"),
      Self::FixedBytes(fb) => fmt::Display::fmt(fb, f),
      Self::Int(i) => fmt::Display::fmt(i, f),
      Self::Uint(u) => fmt::Display::fmt(u, f),
      Self::Fixed(s) | Self::UFixed(s) => fmt::Display::fmt(s, f),
    }
  }
}

/// A Solidity elementary type name (`uint256`, `address payable`, `bytes32`, `bool`, etc.).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct ElementaryType<S, Span = SimpleSpan> {
  span: Span,
  kind: ElementaryTypeKind<S>,
}

impl<S, Span> AsSpan<Span> for ElementaryType<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S: fmt::Display, Span> fmt::Display for ElementaryType<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.kind, f)
  }
}

impl<S, Span> ElementaryType<S, Span> {
  /// Creates a new elementary type leaf.
  #[inline(always)]
  pub const fn new(span: Span, kind: ElementaryTypeKind<S>) -> Self {
    Self { span, kind }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns a reference to the elementary type kind.
  #[inline(always)]
  pub const fn kind(&self) -> &ElementaryTypeKind<S> {
    &self.kind
  }
}

/// Prefix unary operator (`!`, `~`, `++`, `--`, `delete`, `-`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum UnaryOp {
  /// `!`
  #[display("!")]
  Not,
  /// `~`
  #[display("~")]
  BitNot,
  /// `++`
  #[display("++")]
  Inc,
  /// `--`
  #[display("--")]
  Dec,
  /// `delete`
  #[display("delete")]
  Delete,
  /// `-`
  #[display("-")]
  Neg,
}

/// Postfix unary operator (`++`, `--`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum PostfixOp {
  /// `++`
  #[display("++")]
  Inc,
  /// `--`
  #[display("--")]
  Dec,
}

/// Binary expression operator.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum BinaryOp {
  /// `||`
  #[display("||")]
  Or,
  /// `&&`
  #[display("&&")]
  And,
  /// `==`
  #[display("==")]
  Eq,
  /// `!=`
  #[display("!=")]
  Ne,
  /// `<`
  #[display("<")]
  Lt,
  /// `<=`
  #[display("<=")]
  Le,
  /// `>`
  #[display(">")]
  Gt,
  /// `>=`
  #[display(">=")]
  Ge,
  /// `|`
  #[display("|")]
  BitOr,
  /// `^`
  #[display("^")]
  BitXor,
  /// `&`
  #[display("&")]
  BitAnd,
  /// `<<`
  #[display("<<")]
  Shl,
  /// `>>`
  #[display(">>")]
  Sar,
  /// `>>>`
  #[display(">>>")]
  Shr,
  /// `+`
  #[display("+")]
  Add,
  /// `-`
  #[display("-")]
  Sub,
  /// `*`
  #[display("*")]
  Mul,
  /// `/`
  #[display("/")]
  Div,
  /// `%`
  #[display("%")]
  Mod,
  /// `**`
  #[display("**")]
  Exp,
}

/// Assignment operator (`=` and compound assignments).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum AssignOp {
  /// `=`
  #[display("=")]
  Assign,
  /// `|=`
  #[display("|=")]
  BitOrAssign,
  /// `^=`
  #[display("^=")]
  BitXorAssign,
  /// `&=`
  #[display("&=")]
  BitAndAssign,
  /// `<<=`
  #[display("<<=")]
  ShlAssign,
  /// `>>=`
  #[display(">>=")]
  SarAssign,
  /// `>>>=`
  #[display(">>>=")]
  ShrAssign,
  /// `+=`
  #[display("+=")]
  AddAssign,
  /// `-=`
  #[display("-=")]
  SubAssign,
  /// `*=`
  #[display("*=")]
  MulAssign,
  /// `/=`
  #[display("/=")]
  DivAssign,
  /// `%=`
  #[display("%=")]
  ModAssign,
}

/// A boolean literal (`true` or `false`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct BoolLiteral<S, Span = SimpleSpan> {
  span: Span,
  value: LitBool<S>,
}

impl<S, Span> AsSpan<Span> for BoolLiteral<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S: fmt::Display, Span> fmt::Display for BoolLiteral<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(self.value.source_ref(), f)
  }
}

impl<S, Span> BoolLiteral<S, Span> {
  /// Creates a new boolean literal leaf.
  #[inline(always)]
  pub const fn new(span: Span, value: LitBool<S>) -> Self {
    Self { span, value }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns a reference to the boolean literal value.
  #[inline(always)]
  pub const fn value(&self) -> &LitBool<S> {
    &self.value
  }
}

/// A decimal, rational, scientific, or hexadecimal number literal with an optional subdenomination
/// (`1 ether`, `30 days`, `0xff`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct NumberLiteral<S, Span = SimpleSpan> {
  span: Span,
  value: Spanned<LitNumber<S>, Span>,
  denomination: Option<Spanned<Denomination, Span>>,
}

impl<S, Span> AsSpan<Span> for NumberLiteral<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S: fmt::Display, Span> fmt::Display for NumberLiteral<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(self.value.data().source_ref(), f)?;
    if let Some(denom) = &self.denomination {
      write!(f, " {}", denom.data())?;
    }
    Ok(())
  }
}

impl<S, Span> NumberLiteral<S, Span> {
  /// Creates a new number literal leaf.
  #[inline(always)]
  pub const fn new(
    span: Span,
    value: Spanned<LitNumber<S>, Span>,
    denomination: Option<Spanned<Denomination, Span>>,
  ) -> Self {
    Self {
      span,
      value,
      denomination,
    }
  }

  /// Returns a copy of the span (covering the optional denomination).
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns the spanned numeric literal.
  #[inline(always)]
  pub const fn value(&self) -> &Spanned<LitNumber<S>, Span> {
    &self.value
  }

  /// Returns the optional unit denomination (`wei`, `ether`, `seconds`, etc.).
  #[inline(always)]
  pub const fn denomination(&self) -> Option<&Spanned<Denomination, Span>> {
    self.denomination.as_ref()
  }
}

macro_rules! unit_stmt {
  ($(#[$meta:meta])* pub struct $name:ident => $text:literal;) => {
    $(#[$meta])*
    #[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
    pub struct $name<Span = SimpleSpan> {
      span: Span,
    }

    impl<Span> AsSpan<Span> for $name<Span> {
      #[inline(always)]
      fn as_span(&self) -> &Span {
        &self.span
      }
    }

    impl<Span> fmt::Display for $name<Span> {
      fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str($text)
      }
    }

    impl<Span> $name<Span> {
      /// Creates a new keyword statement leaf.
      #[inline(always)]
      pub const fn new(span: Span) -> Self {
        Self { span }
      }

      /// Returns a copy of the span.
      #[inline(always)]
      pub const fn span(&self) -> Span
      where
        Span: Copy,
      {
        self.span
      }

      /// Returns a reference to the span.
      #[inline(always)]
      pub const fn span_ref(&self) -> &Span {
        &self.span
      }
    }
  };
}

unit_stmt! {
  /// A `break;` statement.
  pub struct BreakStatement => "break;";
}

unit_stmt! {
  /// A `continue;` statement.
  pub struct ContinueStatement => "continue;";
}

unit_stmt! {
  /// A legacy `throw;` statement (accepted by `solc`'s parser and rejected in analysis).
  pub struct ThrowStatement => "throw;";
}

unit_stmt! {
  /// A modifier body placeholder statement (`_;`).
  pub struct PlaceholderStatement => "_;";
}

// ── Top-level & contract item leaves (non-allocating) ───────────────────────────────────────────

/// Kind of a Solidity contract-like declaration (`contract`, `interface`, or `library`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum ContractKind {
  /// `contract`
  #[display("contract")]
  Contract,
  /// `interface`
  #[display("interface")]
  Interface,
  /// `library`
  #[display("library")]
  Library,
}

/// Kind of a Solidity callable definition (`function`, `constructor`, `fallback`, or `receive`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum FunctionKind {
  /// `function`
  #[display("function")]
  Function,
  /// `constructor`
  #[display("constructor")]
  Constructor,
  /// `fallback`
  #[display("fallback")]
  Fallback,
  /// `receive`
  #[display("receive")]
  Receive,
}

/// One of the 15 user-definable operators allowed in `using { f as <op> } for T global;`.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, IsVariant)]
#[non_exhaustive]
pub enum UserDefinedOperator {
  /// `&`
  #[display("&")]
  BitAnd,
  /// `|`
  #[display("|")]
  BitOr,
  /// `^`
  #[display("^")]
  BitXor,
  /// `~`
  #[display("~")]
  BitNot,
  /// `+`
  #[display("+")]
  Add,
  /// `-`
  #[display("-")]
  Sub,
  /// `*`
  #[display("*")]
  Mul,
  /// `/`
  #[display("/")]
  Div,
  /// `%`
  #[display("%")]
  Mod,
  /// `==`
  #[display("==")]
  Eq,
  /// `!=`
  #[display("!=")]
  Ne,
  /// `<`
  #[display("<")]
  Lt,
  /// `<=`
  #[display("<=")]
  Le,
  /// `>`
  #[display(">")]
  Gt,
  /// `>=`
  #[display(">=")]
  Ge,
}

/// A `pragma <name> [<value>];` directive.
///
/// The directive body after `name` is stored as a single raw source slice up to `;` without
/// allocating, matching `solc`'s token scan through `;`.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct PragmaDirective<S, Span = SimpleSpan> {
  span: Span,
  name: Spanned<S, Span>,
  value: Option<Spanned<S, Span>>,
}

impl<S, Span> AsSpan<Span> for PragmaDirective<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S: fmt::Display, Span> fmt::Display for PragmaDirective<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "pragma {}", self.name.data())?;
    if let Some(val) = &self.value {
      write!(f, " {}", val.data())?;
    }
    f.write_str(";")
  }
}

impl<S, Span> PragmaDirective<S, Span> {
  /// Creates a new pragma directive.
  #[inline(always)]
  pub const fn new(span: Span, name: Spanned<S, Span>, value: Option<Spanned<S, Span>>) -> Self {
    Self { span, name, value }
  }

  /// Returns a copy of the span covering `pragma ... ;`.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns the pragma target name (e.g. `solidity`, `abicoder`, `experimental`).
  #[inline(always)]
  pub const fn name(&self) -> &Spanned<S, Span> {
    &self.name
  }

  /// Returns the optional raw value slice between `name` and `;`.
  #[inline(always)]
  pub const fn value(&self) -> Option<&Spanned<S, Span>> {
    self.value.as_ref()
  }
}

/// A user-defined value type definition (`type MyInt is uint256;`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct UserDefinedValueTypeDefinition<S, Span = SimpleSpan> {
  span: Span,
  name: Identifier<S, Span>,
  underlying: ElementaryType<S, Span>,
}

impl<S, Span> AsSpan<Span> for UserDefinedValueTypeDefinition<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S: fmt::Display, Span> fmt::Display for UserDefinedValueTypeDefinition<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "type {} is {};", self.name, self.underlying)
  }
}

impl<S, Span> UserDefinedValueTypeDefinition<S, Span> {
  /// Creates a new user-defined value type definition.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: Identifier<S, Span>,
    underlying: ElementaryType<S, Span>,
  ) -> Self {
    Self {
      span,
      name,
      underlying,
    }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns the declared type name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the underlying elementary type.
  #[inline(always)]
  pub const fn underlying(&self) -> &ElementaryType<S, Span> {
    &self.underlying
  }
}

/// A single imported symbol alias (`Foo` or `Foo as Bar`) in `import { ... } from "...";`.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct ImportAlias<S, Span = SimpleSpan> {
  span: Span,
  symbol: Identifier<S, Span>,
  alias: Option<Identifier<S, Span>>,
}

impl<S, Span> AsSpan<Span> for ImportAlias<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S: fmt::Display, Span> fmt::Display for ImportAlias<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.symbol, f)?;
    if let Some(alias) = &self.alias {
      write!(f, " as {alias}")?;
    }
    Ok(())
  }
}

impl<S, Span> ImportAlias<S, Span> {
  /// Creates a new import symbol alias.
  #[inline(always)]
  pub const fn new(
    span: Span,
    symbol: Identifier<S, Span>,
    alias: Option<Identifier<S, Span>>,
  ) -> Self {
    Self {
      span,
      symbol,
      alias,
    }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns the imported symbol identifier.
  #[inline(always)]
  pub const fn symbol(&self) -> &Identifier<S, Span> {
    &self.symbol
  }

  /// Returns the optional local alias after `as`.
  #[inline(always)]
  pub const fn alias(&self) -> Option<&Identifier<S, Span>> {
    self.alias.as_ref()
  }
}

/// A direct path import (`import "a.sol";` or `import "a.sol" as A;`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct ImportPath<S, Span = SimpleSpan> {
  span: Span,
  path: Spanned<LitStr<S>, Span>,
  alias: Option<Identifier<S, Span>>,
}

impl<S, Span> AsSpan<Span> for ImportPath<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S: fmt::Display, Span> fmt::Display for ImportPath<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(self.path.data().source_ref(), f)?;
    if let Some(alias) = &self.alias {
      write!(f, " as {alias}")?;
    }
    Ok(())
  }
}

impl<S, Span> ImportPath<S, Span> {
  /// Creates a new path import.
  #[inline(always)]
  pub const fn new(
    span: Span,
    path: Spanned<LitStr<S>, Span>,
    alias: Option<Identifier<S, Span>>,
  ) -> Self {
    Self { span, path, alias }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns the imported path string literal.
  #[inline(always)]
  pub const fn path(&self) -> &Spanned<LitStr<S>, Span> {
    &self.path
  }

  /// Returns the optional unit alias after `as`.
  #[inline(always)]
  pub const fn alias(&self) -> Option<&Identifier<S, Span>> {
    self.alias.as_ref()
  }
}

/// A wildcard namespace import (`import * as A from "a.sol";`).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct ImportWildcard<S, Span = SimpleSpan> {
  span: Span,
  alias: Identifier<S, Span>,
  path: Spanned<LitStr<S>, Span>,
}

impl<S, Span> AsSpan<Span> for ImportWildcard<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S: fmt::Display, Span> fmt::Display for ImportWildcard<S, Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(
      f,
      "* as {} from {}",
      self.alias,
      self.path.data().source_ref()
    )
  }
}

impl<S, Span> ImportWildcard<S, Span> {
  /// Creates a new wildcard import.
  #[inline(always)]
  pub const fn new(span: Span, alias: Identifier<S, Span>, path: Spanned<LitStr<S>, Span>) -> Self {
    Self { span, alias, path }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns the namespace alias after `* as`.
  #[inline(always)]
  pub const fn alias(&self) -> &Identifier<S, Span> {
    &self.alias
  }

  /// Returns the imported path string literal.
  #[inline(always)]
  pub const fn path(&self) -> &Spanned<LitStr<S>, Span> {
    &self.path
  }
}
