//! Yul parser error types and explicit `Problem` conversions.
//!
//! Every `tokora` problem used by the Yul grammar has its own explicit `From` conversion into
//! `Error`; there is no catch-all `BuiltIn` blanket implementation.

use core::fmt;

use derive_more::{Display, From, IsVariant, TryUnwrap, Unwrap};
pub use lexsol::error::yul::{Error as LexerError, Errors as LexerErrors};
use lexsol::{
  tk::{
    Lexer, Problem,
    problem::{Between, Leading, MissingSeparator, Trailing, UnexpectedSeparator},
  },
  types::{LitBool, LitDecimal, LitHexadecimal},
};
use tokora::{
  SimpleSpan,
  error::{MissingSyntax, TokenHint, Unclosed, UnexpectedEnd, UnexpectedToken},
};

/// Describes a token that looks like an identifier in a leading path segment position but is
/// disallowed by Yul grammar rules.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, From, IsVariant, TryUnwrap, Unwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum InvalidPathSegmentData {
  /// An EVM built-in function name cannot be the leading segment of a Yul path.
  #[cfg(feature = "evm")]
  #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
  #[display("EVM built-in function `{_0}`")]
  EvmBuiltinFunction(lexsol::yul::EvmBuiltinFunction),
  /// A Yul keyword cannot be a path segment.
  #[display("keyword `{_0}`")]
  Keyword(&'static str),
  /// A boolean literal cannot be a path segment.
  #[display("boolean literal `{_0}`")]
  LitBool(LitBool),
}

/// Describes a token that looks like an identifier in a variable or function name position but is
/// disallowed by Yul grammar rules.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display, From, IsVariant, TryUnwrap, Unwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum InvalidIdentifierData {
  /// An EVM built-in function name cannot be declared as a variable or function name.
  #[cfg(feature = "evm")]
  #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
  #[display("EVM built-in function `{_0}`")]
  EvmBuiltinFunction(lexsol::yul::EvmBuiltinFunction),
  /// A Yul keyword cannot be declared as a variable or function name.
  #[display("keyword `{_0}`")]
  Keyword(&'static str),
  /// A boolean literal cannot be declared as a variable or function name.
  #[display("boolean literal `{_0}`")]
  LitBool(LitBool),
  /// A decimal literal cannot be declared as a variable or function name.
  #[display("decimal literal `{_0}`")]
  LitDecimal(LitDecimal),
  /// A hexadecimal literal cannot be declared as a variable or function name.
  #[display("hexadecimal literal `{_0}`")]
  LitHexadecimal(LitHexadecimal),
}

/// Invalid leading path segment problem.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct InvalidPathSegment<Span = SimpleSpan> {
  span: Span,
  data: InvalidPathSegmentData,
}

impl<Span> InvalidPathSegment<Span> {
  /// Creates a new invalid path segment error.
  #[inline(always)]
  pub const fn new(span: Span, data: InvalidPathSegmentData) -> Self {
    Self { span, data }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns the invalid segment data.
  #[inline(always)]
  pub const fn data(&self) -> InvalidPathSegmentData {
    self.data
  }
}

impl<Span> fmt::Display for InvalidPathSegment<Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "invalid Yul path segment: {}", self.data)
  }
}

impl<'inp, L: Lexer<'inp>> Problem<'inp, L> for InvalidPathSegment<L::Span> {}

/// Invalid Yul variable name problem.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct InvalidVariableName<Span = SimpleSpan> {
  span: Span,
  data: InvalidIdentifierData,
}

impl<Span> InvalidVariableName<Span> {
  /// Creates a new invalid variable name error.
  #[inline(always)]
  pub const fn new(span: Span, data: InvalidIdentifierData) -> Self {
    Self { span, data }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns the invalid identifier data.
  #[inline(always)]
  pub const fn data(&self) -> InvalidIdentifierData {
    self.data
  }
}

impl<Span> fmt::Display for InvalidVariableName<Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "invalid Yul variable name: {}", self.data)
  }
}

impl<'inp, L: Lexer<'inp>> Problem<'inp, L> for InvalidVariableName<L::Span> {}

/// Invalid Yul function definition name problem.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct InvalidFunctionName<Span = SimpleSpan> {
  span: Span,
  data: InvalidIdentifierData,
}

impl<Span> InvalidFunctionName<Span> {
  /// Creates a new invalid function name error.
  #[inline(always)]
  pub const fn new(span: Span, data: InvalidIdentifierData) -> Self {
    Self { span, data }
  }

  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns the invalid identifier data.
  #[inline(always)]
  pub const fn data(&self) -> InvalidIdentifierData {
    self.data
  }
}

impl<Span> fmt::Display for InvalidFunctionName<Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "invalid Yul function name: {}", self.data)
  }
}

impl<'inp, L: Lexer<'inp>> Problem<'inp, L> for InvalidFunctionName<L::Span> {}

/// Which Yul construct failed to supply a required component.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, Display)]
#[non_exhaustive]
pub enum ExpectedConstruct {
  /// A Yul expression.
  #[display("expression")]
  Expression,
  /// A Yul function call (required on the right-hand side of a multi-target declaration or
  /// assignment).
  #[display("function call")]
  FunctionCall,
  /// A Yul path.
  #[display("path")]
  Path,
  /// A Yul literal (required after `case`).
  #[display("literal")]
  Literal,
  /// A Yul statement.
  #[display("statement")]
  Statement,
  /// At least one `case` or `default` arm in a `switch` statement.
  #[display("`case` or `default`")]
  SwitchArm,
  /// A variable name.
  #[display("variable name")]
  VariableName,
  /// A function name.
  #[display("function name")]
  FunctionName,
  /// Duplicate `default` arm in a `switch` statement.
  #[display("duplicate `default` arm")]
  DuplicateDefault,
  /// A `case` arm appearing after a `default` arm in a `switch` statement.
  #[display("`case` arm after `default`")]
  CaseAfterDefault,
}

/// Grammar-level syntax expectation or structural violation at `span`.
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

  /// Returns the expected construct or structural error kind.
  #[inline(always)]
  pub const fn expected(&self) -> ExpectedConstruct {
    self.expected
  }
}

impl<Span> fmt::Display for SyntaxError<Span> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self.expected {
      ExpectedConstruct::DuplicateDefault => f.write_str("duplicate `default` arm in switch"),
      ExpectedConstruct::CaseAfterDefault => f.write_str("`case` arm cannot follow `default`"),
      other => write!(f, "expected Yul {other}"),
    }
  }
}

impl<'inp, L: Lexer<'inp>> Problem<'inp, L> for SyntaxError<L::Span> {}

/// The Yul parser error type, generic over lexer error `LE`, token `T`, token kind `K`, and
/// language marker `Lang`.
#[derive(Clone, PartialEq, Eq, IsVariant, TryUnwrap, Unwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Error<'inp, LE, T, K: Clone + 'static, Lang: ?Sized = ()> {
  /// Error produced by the underlying lexer.
  Lexer(LE),
  /// A token appeared where another token kind was expected.
  UnexpectedToken(UnexpectedToken<'inp, T, K, SimpleSpan, Lang>),
  /// The source ended before a required token or construct finished.
  UnexpectedEnd(UnexpectedEnd<TokenHint, usize, Lang, K>),
  /// An opening delimiter (`{` or `(`) was never closed.
  Unclosed(Unclosed<(), SimpleSpan, Lang>),
  /// A separator lacked an item beside it.
  MissingElement(MissingSyntax<usize, Lang>),
  /// A required separator (`,` or `.`) was missing between items.
  MissingSeparator(MissingSeparator<'inp, K, usize, Between, Lang>),
  /// An unexpected leading separator (`,` or `.`) appeared before the first item.
  UnexpectedLeadingSeparator(UnexpectedSeparator<'inp, T, K, SimpleSpan, Leading, Lang>),
  /// An unexpected trailing separator (`,` or `.`) appeared after the last item.
  UnexpectedTrailingSeparator(UnexpectedSeparator<'inp, T, K, SimpleSpan, Trailing, Lang>),
  /// An invalid leading path segment (e.g. an EVM built-in function used as a variable path).
  InvalidPathSegment(InvalidPathSegment<SimpleSpan>),
  /// An invalid variable name (e.g. a keyword or EVM built-in declared with `let`).
  InvalidVariableName(InvalidVariableName<SimpleSpan>),
  /// An invalid function definition name.
  InvalidFunctionName(InvalidFunctionName<SimpleSpan>),
  /// A grammar-level missing construct or structural violation.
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
      Self::InvalidPathSegment(e) => f.debug_tuple("InvalidPathSegment").field(e).finish(),
      Self::InvalidVariableName(e) => f.debug_tuple("InvalidVariableName").field(e).finish(),
      Self::InvalidFunctionName(e) => f.debug_tuple("InvalidFunctionName").field(e).finish(),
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
      Self::InvalidPathSegment(e) => fmt::Display::fmt(e, f),
      Self::InvalidVariableName(e) => fmt::Display::fmt(e, f),
      Self::InvalidFunctionName(e) => fmt::Display::fmt(e, f),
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

#[cfg(feature = "solidity")]
#[cfg_attr(docsrs, doc(cfg(feature = "solidity")))]
impl<U, T, K: Clone + 'static, Lang: ?Sized> From<lexsol::error::Errors<U>>
  for Error<'_, lexsol::error::Errors<U>, T, K, Lang>
{
  #[inline]
  fn from(e: lexsol::error::Errors<U>) -> Self {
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

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<InvalidPathSegment<SimpleSpan>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: InvalidPathSegment<SimpleSpan>) -> Self {
    Self::InvalidPathSegment(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<InvalidVariableName<SimpleSpan>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: InvalidVariableName<SimpleSpan>) -> Self {
    Self::InvalidVariableName(e)
  }
}

impl<LE, T, K: Clone + 'static, Lang: ?Sized> From<InvalidFunctionName<SimpleSpan>>
  for Error<'_, LE, T, K, Lang>
{
  #[inline]
  fn from(e: InvalidFunctionName<SimpleSpan>) -> Self {
    Self::InvalidFunctionName(e)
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
