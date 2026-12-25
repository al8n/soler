//! Solidity parser error types and explicit `Problem` conversions.
//!
//! Every `tokora` problem and every embedded `paryul` problem has its own explicit `From`
//! conversion into [`Error`]; there is no catch-all `BuiltIn` blanket implementation.

use core::fmt;

use derive_more::{Display, IsVariant, TryUnwrap, Unwrap};
pub use lexsol::error::{Error as LexerError, Errors as LexerErrors};
use lexsol::{
  sol::ReservedKeyword,
  tk::{
    Lexer, Problem,
    problem::{Between, Leading, MissingSeparator, Trailing, UnexpectedSeparator},
  },
};
use tokora::{
  SimpleSpan,
  error::{
    MissingSyntax, NonAssociativeChain, TokenHint, TooFew, Unclosed, UnexpectedEnd, UnexpectedToken,
  },
};

/// Which Solidity grammar rule or parser-only restriction was violated.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display)]
#[non_exhaustive]
pub enum ExpectedConstruct {
  /// A Solidity identifier.
  #[display("identifier")]
  Identifier,
  /// A reserved Solidity keyword was used where an identifier is required.
  #[display("identifier (got reserved keyword `{_0}`)")]
  ReservedKeyword(ReservedKeyword),
  /// The legacy `throw` keyword was used where an identifier is required.
  #[display("identifier (got keyword `throw`)")]
  ThrowAsIdentifier,
  /// A Solidity type name.
  #[display("type name")]
  TypeName,
  /// An elementary type name or identifier path for a `mapping` key.
  #[display("elementary type name or identifier for mapping key type")]
  MappingKeyType,
  /// A Solidity literal.
  #[display("literal")]
  Literal,
  /// A Solidity expression.
  #[display("expression")]
  Expression,
  /// A Solidity primary expression.
  #[display("primary expression")]
  PrimaryExpression,
  /// Unary `+` is disallowed in Solidity 0.8.
  #[display("use of unary `+` is disallowed")]
  UnaryPlusDisallowed,
  /// An array type length cannot use range slice syntax (`T[1:2] x;`).
  #[display("array length expression")]
  ArrayLengthExpression,
  /// State mutability (`payable` / `view` / `pure`) is only valid on `address`.
  #[display("state mutability can only be specified for `address` types")]
  StateMutabilityOnlyOnAddress,
  /// Duplicate visibility specifier on a function type.
  #[display("duplicate visibility specifier")]
  DuplicateVisibility,
  /// Duplicate state mutability specifier on a function type.
  #[display("duplicate state mutability specifier")]
  DuplicateStateMutability,
  /// Duplicate data location specifier on a variable or parameter.
  #[display("duplicate data location specifier")]
  DuplicateDataLocation,
  /// A Solidity statement.
  #[display("statement")]
  Statement,
  /// `unchecked { ... }` is only allowed inside a regular block.
  #[display("`unchecked` blocks can only be used inside regular blocks")]
  UncheckedOnlyInBlock,
  /// An event name or path after `emit`.
  #[display("event name or path")]
  EventPath,
  /// A custom error name or path after `revert`.
  #[display("error name or path")]
  ErrorPath,
  /// At least one `catch` clause in a `try` statement.
  #[display("`catch` clause")]
  CatchClause,
  /// Only `"evmasm"` is supported as an inline assembly dialect string.
  #[display("only `\"evmasm\"` is supported as inline assembly dialect")]
  UnsupportedAssemblyDialect,
  /// A string literal flag inside `assembly ("memory-safe")`.
  #[display("assembly flag string literal")]
  AssemblyFlag,
  /// A pragma directive token before `;`.
  #[display("pragma token")]
  PragmaToken,
  /// An import path string literal, `*`, or `{ ... }`.
  #[display("import path, `*`, or `{{ ... }}`")]
  ImportPath,
  /// Contextual `from` keyword in an `import` directive.
  #[display("`from`")]
  FromKeyword,
  /// Contextual `at` keyword in a contract `layout at <expr>` clause.
  #[display("`at`")]
  AtKeyword,
  /// Contextual `error` keyword starting a custom error definition.
  #[display("`error`")]
  ErrorKeyword,
  /// A user-definable operator after `as` in `using { f as <op> }`.
  #[display("user-definable operator")]
  UsingOperator,
  /// `contract`, `interface`, or `library`.
  #[display("`contract`, `interface`, or `library`")]
  ContractKeyword,
  /// Duplicate `virtual` specifier.
  #[display("duplicate `virtual` specifier")]
  DuplicateVirtual,
  /// Duplicate `override` specifier.
  #[display("duplicate `override` specifier")]
  DuplicateOverride,
  /// Duplicate variable mutability (`constant` / `immutable`) specifier.
  #[display("duplicate variable mutability specifier")]
  DuplicateVariableMutability,
  /// Duplicate `is` inheritance clause on a contract.
  #[display("duplicate inheritance specifier")]
  DuplicateInheritance,
  /// Duplicate `layout at` storage layout clause on a contract.
  #[display("duplicate storage layout specifier")]
  DuplicateStorageLayout,
  /// Function body `{ ... }` or `;`.
  #[display("`{{` or `;`")]
  FunctionBody,
  /// Modifier body `{ ... }` or `;`.
  #[display("`{{` or `;`")]
  ModifierBody,
  /// A contract body declaration item.
  #[display("contract item")]
  ContractItem,
  /// A top-level source unit declaration or directive.
  #[display("source unit item")]
  SourceUnitItem,
}

/// Grammar-level Solidity syntax error at `span`.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct SyntaxError<Span = SimpleSpan> {
  span: Span,
  expected: ExpectedConstruct,
}

impl<Span> SyntaxError<Span> {
  /// Creates a new syntax error.
  #[inline(always)]
  pub const fn new(span: Span, expected: ExpectedConstruct) -> Self {
    Self { span, expected }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns the violated expectation or parser rule.
  #[inline(always)]
  pub const fn expected(&self) -> ExpectedConstruct {
    self.expected
  }
}

impl<Span> fmt::Display for SyntaxError<Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self.expected {
      ExpectedConstruct::UnaryPlusDisallowed
      | ExpectedConstruct::StateMutabilityOnlyOnAddress
      | ExpectedConstruct::DuplicateVisibility
      | ExpectedConstruct::DuplicateStateMutability
      | ExpectedConstruct::DuplicateDataLocation
      | ExpectedConstruct::DuplicateVirtual
      | ExpectedConstruct::DuplicateOverride
      | ExpectedConstruct::DuplicateVariableMutability
      | ExpectedConstruct::DuplicateInheritance
      | ExpectedConstruct::DuplicateStorageLayout
      | ExpectedConstruct::UncheckedOnlyInBlock
      | ExpectedConstruct::UnsupportedAssemblyDialect => fmt::Display::fmt(&self.expected, f),
      other => write!(f, "expected {other}"),
    }
  }
}

impl<'inp, L: Lexer<'inp>> Problem<'inp, L> for SyntaxError<L::Span> {}

/// The Solidity parser error type, covering both Solidity and embedded inline Yul `assembly`.
#[derive(Clone, PartialEq, Eq, IsVariant, TryUnwrap, Unwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Error<'inp, LE, T, K: Clone + 'static, Lang: ?Sized = ()> {
  /// Error produced by the combined Solidity/Yul lexer.
  Lexer(LE),
  /// A token appeared where another token kind was expected.
  UnexpectedToken(UnexpectedToken<'inp, T, K, SimpleSpan, Lang>),
  /// The source ended before a required token or construct finished.
  UnexpectedEnd(UnexpectedEnd<TokenHint, usize, Lang, K>),
  /// An opening delimiter (`{`, `(`, `[`) was never closed.
  Unclosed(Unclosed<(), SimpleSpan, Lang>),
  /// A separator lacked an item beside it.
  MissingElement(MissingSyntax<usize, Lang>),
  /// A required separator (`,`) was missing between items.
  MissingSeparator(MissingSeparator<'inp, K, usize, Between, Lang>),
  /// An unexpected leading separator appeared before the first item.
  UnexpectedLeadingSeparator(UnexpectedSeparator<'inp, T, K, SimpleSpan, Leading, Lang>),
  /// An unexpected trailing separator appeared after the last item.
  UnexpectedTrailingSeparator(UnexpectedSeparator<'inp, T, K, SimpleSpan, Trailing, Lang>),
  /// A list had fewer items than required.
  TooFew(TooFew<SimpleSpan, Lang>),
  /// Two non-associative operators were chained at the same precedence.
  NonAssociativeChain(NonAssociativeChain<usize, Lang>),
  /// Invalid leading path segment inside an embedded Yul `assembly` block.
  YulInvalidPathSegment(paryul::error::InvalidPathSegment<SimpleSpan>),
  /// Invalid variable name inside an embedded Yul `assembly` block.
  YulInvalidVariableName(paryul::error::InvalidVariableName<SimpleSpan>),
  /// Invalid function name inside an embedded Yul `assembly` block.
  YulInvalidFunctionName(paryul::error::InvalidFunctionName<SimpleSpan>),
  /// Syntax error inside an embedded Yul `assembly` block.
  YulSyntax(paryul::error::SyntaxError<SimpleSpan>),
  /// Solidity grammar-level syntax error.
  Syntax(SyntaxError<SimpleSpan>),
}

impl<LE, T, K, Lang> fmt::Debug for Error<'_, LE, T, K, Lang>
where
  LE: fmt::Debug,
  T: fmt::Debug,
  K: Clone + fmt::Debug + 'static,
  Lang: ?Sized + fmt::Debug,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Lexer(e) => f.debug_tuple("Lexer").field(e).finish(),
      Self::UnexpectedToken(e) => f.debug_tuple("UnexpectedToken").field(e).finish(),
      Self::UnexpectedEnd(e) => f.debug_tuple("UnexpectedEnd").field(e).finish(),
      Self::Unclosed(e) => f.debug_tuple("Unclosed").field(e).finish(),
      Self::MissingElement(e) => f.debug_tuple("MissingElement").field(e).finish(),
      Self::MissingSeparator(e) => f.debug_tuple("MissingSeparator").field(e).finish(),
      Self::UnexpectedLeadingSeparator(e) => f
        .debug_tuple("UnexpectedLeadingSeparator")
        .field(e)
        .finish(),
      Self::UnexpectedTrailingSeparator(e) => f
        .debug_tuple("UnexpectedTrailingSeparator")
        .field(e)
        .finish(),
      Self::TooFew(e) => f.debug_tuple("TooFew").field(e).finish(),
      Self::NonAssociativeChain(e) => f.debug_tuple("NonAssociativeChain").field(e).finish(),
      Self::YulInvalidPathSegment(e) => f.debug_tuple("YulInvalidPathSegment").field(e).finish(),
      Self::YulInvalidVariableName(e) => f.debug_tuple("YulInvalidVariableName").field(e).finish(),
      Self::YulInvalidFunctionName(e) => f.debug_tuple("YulInvalidFunctionName").field(e).finish(),
      Self::YulSyntax(e) => f.debug_tuple("YulSyntax").field(e).finish(),
      Self::Syntax(e) => f.debug_tuple("Syntax").field(e).finish(),
    }
  }
}

impl<LE, T, K, Lang> fmt::Display for Error<'_, LE, T, K, Lang>
where
  LE: fmt::Display,
  T: fmt::Display,
  K: Clone + fmt::Display + 'static,
  Lang: ?Sized,
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Lexer(e) => fmt::Display::fmt(e, f),
      Self::UnexpectedToken(e) => fmt::Display::fmt(e, f),
      Self::UnexpectedEnd(e) => fmt::Display::fmt(e, f),
      Self::Unclosed(e) => fmt::Display::fmt(e, f),
      Self::MissingElement(e) => fmt::Display::fmt(e, f),
      Self::MissingSeparator(e) => fmt::Display::fmt(e, f),
      Self::UnexpectedLeadingSeparator(e) => fmt::Display::fmt(e, f),
      Self::UnexpectedTrailingSeparator(e) => fmt::Display::fmt(e, f),
      Self::TooFew(e) => fmt::Display::fmt(e, f),
      Self::NonAssociativeChain(e) => fmt::Display::fmt(e, f),
      Self::YulInvalidPathSegment(e) => fmt::Display::fmt(e, f),
      Self::YulInvalidVariableName(e) => fmt::Display::fmt(e, f),
      Self::YulInvalidFunctionName(e) => fmt::Display::fmt(e, f),
      Self::YulSyntax(e) => fmt::Display::fmt(e, f),
      Self::Syntax(e) => fmt::Display::fmt(e, f),
    }
  }
}

impl<LE, T, K, Lang> core::error::Error for Error<'_, LE, T, K, Lang>
where
  LE: fmt::Debug + fmt::Display,
  T: fmt::Debug + fmt::Display,
  K: Clone + fmt::Debug + fmt::Display + 'static,
  Lang: ?Sized + fmt::Debug,
{
}

impl<U, T, K: Clone + 'static, Lang: ?Sized> From<LexerErrors<U>>
  for Error<'_, LexerErrors<U>, T, K, Lang>
{
  #[inline]
  fn from(e: LexerErrors<U>) -> Self {
    Self::Lexer(e)
  }
}

impl<'inp, LE, T, K: Clone + 'static, Lang: ?Sized>
  From<UnexpectedToken<'inp, T, K, SimpleSpan, Lang>> for Error<'inp, LE, T, K, Lang>
{
  #[inline]
  fn from(e: UnexpectedToken<'inp, T, K, SimpleSpan, Lang>) -> Self {
    Self::UnexpectedToken(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<UnexpectedEnd<TokenHint, usize, Lang, K>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: UnexpectedEnd<TokenHint, usize, Lang, K>) -> Self {
    Self::UnexpectedEnd(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<Unclosed<(), SimpleSpan, Lang>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: Unclosed<(), SimpleSpan, Lang>) -> Self {
    Self::Unclosed(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<MissingSyntax<usize, Lang>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: MissingSyntax<usize, Lang>) -> Self {
    Self::MissingElement(e)
  }
}

impl<'inp, LE, T, K: Clone + 'static, Lang: ?Sized>
  From<MissingSeparator<'inp, K, usize, Between, Lang>> for Error<'inp, LE, T, K, Lang>
{
  #[inline]
  fn from(e: MissingSeparator<'inp, K, usize, Between, Lang>) -> Self {
    Self::MissingSeparator(e)
  }
}

impl<'inp, LE, T, K: Clone + 'static, Lang: ?Sized>
  From<UnexpectedSeparator<'inp, T, K, SimpleSpan, Leading, Lang>> for Error<'inp, LE, T, K, Lang>
{
  #[inline]
  fn from(e: UnexpectedSeparator<'inp, T, K, SimpleSpan, Leading, Lang>) -> Self {
    Self::UnexpectedLeadingSeparator(e)
  }
}

impl<'inp, LE, T, K: Clone + 'static, Lang: ?Sized>
  From<UnexpectedSeparator<'inp, T, K, SimpleSpan, Trailing, Lang>>
  for Error<'inp, LE, T, K, Lang>
{
  #[inline]
  fn from(e: UnexpectedSeparator<'inp, T, K, SimpleSpan, Trailing, Lang>) -> Self {
    Self::UnexpectedTrailingSeparator(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<TooFew<SimpleSpan, Lang>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: TooFew<SimpleSpan, Lang>) -> Self {
    Self::TooFew(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<NonAssociativeChain<usize, Lang>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: NonAssociativeChain<usize, Lang>) -> Self {
    Self::NonAssociativeChain(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<paryul::error::InvalidPathSegment<SimpleSpan>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: paryul::error::InvalidPathSegment<SimpleSpan>) -> Self {
    Self::YulInvalidPathSegment(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<paryul::error::InvalidVariableName<SimpleSpan>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: paryul::error::InvalidVariableName<SimpleSpan>) -> Self {
    Self::YulInvalidVariableName(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<paryul::error::InvalidFunctionName<SimpleSpan>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: paryul::error::InvalidFunctionName<SimpleSpan>) -> Self {
    Self::YulInvalidFunctionName(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<paryul::error::SyntaxError<SimpleSpan>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: paryul::error::SyntaxError<SimpleSpan>) -> Self {
    Self::YulSyntax(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<SyntaxError<SimpleSpan>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: SyntaxError<SimpleSpan>) -> Self {
    Self::Syntax(e)
  }
}
