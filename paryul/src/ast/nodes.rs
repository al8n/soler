//! Allocating Yul AST nodes parameterized over `A: Allocator = Global`.

use core::alloc::Allocator;
use std::{alloc::Global, boxed::Box, vec::Vec};

use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use lexsol::{
  types::keywords::{Break, Continue, Leave},
  yul::Lit,
};
use tokora::{
  SimpleSpan,
  span::{AsSpan, Spanned},
};

use super::leaves::{FunctionName, PathSegment, VariableName};

/// A dot-separated Yul path (`x` or `x.slot` or `a.b.c`).
///
/// Spec: [Yul Path](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulPath)
#[derive(Clone)]
pub struct Path<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) segments: Vec<PathSegment<S, Span>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for Path<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> Path<S, Span, A> {
  /// Creates a new Yul path.
  #[inline(always)]
  pub const fn new(span: Span, segments: Vec<PathSegment<S, Span>, A>) -> Self {
    Self { span, segments }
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

  /// Returns a mutable reference to the span.
  #[inline(always)]
  pub const fn span_mut(&mut self) -> &mut Span {
    &mut self.span
  }

  /// Returns the path segments slice.
  #[inline(always)]
  pub fn segments(&self) -> &[PathSegment<S, Span>] {
    &self.segments
  }

  /// Consumes the path and returns its span and segments.
  #[inline(always)]
  pub fn into_components(self) -> (Span, Vec<PathSegment<S, Span>, A>) {
    (self.span, self.segments)
  }
}

/// A Yul function call (`add(1, 2)` or `foo()`).
///
/// Recursive cycles in [`Expression`] pass through `FunctionCall::arguments`, which implements an
/// iterative zero-allocation [`Drop`], plus iterative [`PartialEq`], [`core::fmt::Debug`], and
/// [`core::fmt::Display`].
///
/// Spec: [Yul Function Call](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulFunctionCall)
#[derive(Clone)]
pub struct FunctionCall<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: FunctionName<S, Span>,
  pub(crate) arguments: Vec<Expression<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for FunctionCall<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> FunctionCall<S, Span, A> {
  /// Creates a new Yul function call.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: FunctionName<S, Span>,
    arguments: Vec<Expression<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      name,
      arguments,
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

  /// Returns a mutable reference to the span.
  #[inline(always)]
  pub const fn span_mut(&mut self) -> &mut Span {
    &mut self.span
  }

  /// Returns the called function name.
  #[inline(always)]
  pub const fn name(&self) -> &FunctionName<S, Span> {
    &self.name
  }

  /// Returns the argument expressions slice.
  #[inline(always)]
  pub fn arguments(&self) -> &[Expression<S, Span, A>] {
    &self.arguments
  }
}

/// A Yul expression: a literal, path, or function call.
///
/// Spec: [Yul Expression](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulExpression)
#[derive(Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Expression<S, Span = SimpleSpan, A: Allocator = Global> {
  /// A Yul path (`x` or `x.slot`).
  Path(Path<S, Span, A>),
  /// A Yul function call (`add(1, x)`).
  FunctionCall(FunctionCall<S, Span, A>),
  /// A Yul literal (`42`, `0xff`, `true`, `"hello"`, `hex"ab"`).
  Literal(Spanned<Lit<S>, Span>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for Expression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Path(p) => p.as_span(),
      Self::FunctionCall(c) => c.as_span(),
      Self::Literal(l) => l.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> Expression<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Path(p) => p.span,
      Self::FunctionCall(c) => c.span,
      Self::Literal(l) => l.span,
    }
  }

  /// Returns a reference to the span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    match self {
      Self::Path(p) => &p.span,
      Self::FunctionCall(c) => &c.span,
      Self::Literal(l) => l.span_ref(),
    }
  }
}

/// A single-variable Yul declaration (`let x := expr` or `let x`).
///
/// Spec: [Yul Variable Declaration](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulVariableDeclaration)
#[derive(Clone)]
pub struct SingleVariableDeclaration<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: VariableName<S, Span>,
  pub(crate) value: Option<Expression<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for SingleVariableDeclaration<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> SingleVariableDeclaration<S, Span, A> {
  /// Creates a new single-variable declaration.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: VariableName<S, Span>,
    value: Option<Expression<S, Span, A>>,
  ) -> Self {
    Self { span, name, value }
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

  /// Returns the declared variable name.
  #[inline(always)]
  pub const fn name(&self) -> &VariableName<S, Span> {
    &self.name
  }

  /// Returns the optional initializer expression.
  #[inline(always)]
  pub const fn value(&self) -> Option<&Expression<S, Span, A>> {
    self.value.as_ref()
  }
}

/// A multi-variable Yul declaration (`let a, b := foo()` or `let a, b`).
///
/// Spec: [Yul Variable Declaration](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulVariableDeclaration)
#[derive(Clone)]
pub struct MultipleVariablesDeclaration<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) names: Vec<VariableName<S, Span>, A>,
  pub(crate) value: Option<FunctionCall<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for MultipleVariablesDeclaration<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> MultipleVariablesDeclaration<S, Span, A> {
  /// Creates a new multi-variable declaration.
  #[inline(always)]
  pub const fn new(
    span: Span,
    names: Vec<VariableName<S, Span>, A>,
    value: Option<FunctionCall<S, Span, A>>,
  ) -> Self {
    Self { span, names, value }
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

  /// Returns the declared variable names.
  #[inline(always)]
  pub fn names(&self) -> &[VariableName<S, Span>] {
    &self.names
  }

  /// Returns the optional initializer function call.
  #[inline(always)]
  pub const fn value(&self) -> Option<&FunctionCall<S, Span, A>> {
    self.value.as_ref()
  }
}

/// A Yul `let` variable declaration (single or multiple variables).
///
/// Spec: [Yul Variable Declaration](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulVariableDeclaration)
#[derive(Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum VariableDeclaration<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Single-variable declaration (`let x := expr` or `let x`).
  Single(SingleVariableDeclaration<S, Span, A>),
  /// Multi-variable declaration (`let a, b := foo()` or `let a, b`).
  Multiple(MultipleVariablesDeclaration<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for VariableDeclaration<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Single(s) => s.as_span(),
      Self::Multiple(m) => m.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> VariableDeclaration<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Single(s) => s.span,
      Self::Multiple(m) => m.span,
    }
  }
}

/// A single-target Yul assignment (`x := expr`).
///
/// Spec: [Yul Assignment](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulAssignment)
#[derive(Clone)]
pub struct SingleTargetAssignment<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) path: Path<S, Span, A>,
  pub(crate) value: Option<Expression<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for SingleTargetAssignment<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> SingleTargetAssignment<S, Span, A> {
  /// Creates a complete single-target assignment.
  #[inline(always)]
  pub const fn new(span: Span, path: Path<S, Span, A>, value: Expression<S, Span, A>) -> Self {
    Self {
      span,
      path,
      value: Some(value),
    }
  }

  /// Creates a recovered partial assignment missing its right-hand side.
  #[inline(always)]
  pub const fn new_partial(span: Span, path: Path<S, Span, A>) -> Self {
    Self {
      span,
      path,
      value: None,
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

  /// Returns the target path.
  #[inline(always)]
  pub const fn path(&self) -> &Path<S, Span, A> {
    &self.path
  }

  /// Returns the right-hand side expression, if present.
  #[inline(always)]
  pub const fn value(&self) -> Option<&Expression<S, Span, A>> {
    self.value.as_ref()
  }
}

/// A multi-target Yul assignment (`x, y := foo()`).
///
/// Spec: [Yul Assignment](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulAssignment)
#[derive(Clone)]
pub struct MultipleTargetsAssignment<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) paths: Vec<Path<S, Span, A>, A>,
  pub(crate) value: Option<FunctionCall<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for MultipleTargetsAssignment<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> MultipleTargetsAssignment<S, Span, A> {
  /// Creates a complete multi-target assignment.
  #[inline(always)]
  pub const fn new(
    span: Span,
    paths: Vec<Path<S, Span, A>, A>,
    value: FunctionCall<S, Span, A>,
  ) -> Self {
    Self {
      span,
      paths,
      value: Some(value),
    }
  }

  /// Creates a recovered partial multi-target assignment missing its right-hand side.
  #[inline(always)]
  pub const fn new_partial(span: Span, paths: Vec<Path<S, Span, A>, A>) -> Self {
    Self {
      span,
      paths,
      value: None,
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

  /// Returns the target paths.
  #[inline(always)]
  pub fn paths(&self) -> &[Path<S, Span, A>] {
    &self.paths
  }

  /// Returns the right-hand side function call, if present.
  #[inline(always)]
  pub const fn value(&self) -> Option<&FunctionCall<S, Span, A>> {
    self.value.as_ref()
  }
}

/// A Yul assignment statement (single or multiple targets).
///
/// Spec: [Yul Assignment](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulAssignment)
#[derive(Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Assignment<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Single-target assignment (`x := expr`).
  Single(SingleTargetAssignment<S, Span, A>),
  /// Multi-target assignment (`x, y := foo()`).
  Multiple(MultipleTargetsAssignment<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for Assignment<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Single(s) => s.as_span(),
      Self::Multiple(m) => m.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> Assignment<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Single(s) => s.span,
      Self::Multiple(m) => m.span,
    }
  }
}

/// A Yul block (`{ stmt* }`).
///
/// Every recursive cycle in [`Statement`] passes through `Block::statements`, which implements an
/// iterative zero-allocation [`Drop`], plus iterative [`PartialEq`], [`core::fmt::Debug`], and
/// [`core::fmt::Display`].
///
/// Spec: [Yul Block](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulBlock)
#[derive(Clone)]
pub struct Block<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) statements: Vec<Statement<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for Block<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> Block<S, Span, A> {
  /// Creates a new Yul block.
  #[inline(always)]
  pub const fn new(span: Span, statements: Vec<Statement<S, Span, A>, A>) -> Self {
    Self { span, statements }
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

  /// Returns a mutable reference to the span.
  #[inline(always)]
  pub const fn span_mut(&mut self) -> &mut Span {
    &mut self.span
  }

  /// Returns the statements slice.
  #[inline(always)]
  pub fn statements(&self) -> &[Statement<S, Span, A>] {
    &self.statements
  }
}

/// A Yul `if` statement (`if cond { ... }`).
///
/// Spec: [Yul If Statement](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulIfStatement)
#[derive(Clone)]
pub struct IfStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) condition: Expression<S, Span, A>,
  pub(crate) block: Block<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for IfStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> IfStatement<S, Span, A> {
  /// Creates a new `if` statement.
  #[inline(always)]
  pub const fn new(
    span: Span,
    condition: Expression<S, Span, A>,
    block: Block<S, Span, A>,
  ) -> Self {
    Self {
      span,
      condition,
      block,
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

  /// Returns the condition expression.
  #[inline(always)]
  pub const fn condition(&self) -> &Expression<S, Span, A> {
    &self.condition
  }

  /// Returns the body block.
  #[inline(always)]
  pub const fn block(&self) -> &Block<S, Span, A> {
    &self.block
  }
}

/// A Yul `for` loop (`for { init } cond { post } { body }`).
///
/// Spec: [Yul For Statement](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulForStatement)
#[derive(Clone)]
pub struct ForStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) init: Block<S, Span, A>,
  pub(crate) condition: Expression<S, Span, A>,
  pub(crate) post: Block<S, Span, A>,
  pub(crate) block: Block<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ForStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ForStatement<S, Span, A> {
  /// Creates a new `for` statement.
  #[inline(always)]
  pub const fn new(
    span: Span,
    init: Block<S, Span, A>,
    condition: Expression<S, Span, A>,
    post: Block<S, Span, A>,
    block: Block<S, Span, A>,
  ) -> Self {
    Self {
      span,
      init,
      condition,
      post,
      block,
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

  /// Returns the initializer block.
  #[inline(always)]
  pub const fn init(&self) -> &Block<S, Span, A> {
    &self.init
  }

  /// Returns the loop condition expression.
  #[inline(always)]
  pub const fn condition(&self) -> &Expression<S, Span, A> {
    &self.condition
  }

  /// Returns the post-iteration block.
  #[inline(always)]
  pub const fn post(&self) -> &Block<S, Span, A> {
    &self.post
  }

  /// Returns the loop body block.
  #[inline(always)]
  pub const fn block(&self) -> &Block<S, Span, A> {
    &self.block
  }
}

/// A `case <literal> { ... }` arm in a Yul `switch` statement.
#[derive(Clone)]
pub struct SwitchCase<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) literal: Spanned<Lit<S>, Span>,
  pub(crate) block: Block<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for SwitchCase<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> SwitchCase<S, Span, A> {
  /// Creates a new switch case.
  #[inline(always)]
  pub const fn new(span: Span, literal: Spanned<Lit<S>, Span>, block: Block<S, Span, A>) -> Self {
    Self {
      span,
      literal,
      block,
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

  /// Returns the case literal.
  #[inline(always)]
  pub const fn literal(&self) -> &Spanned<Lit<S>, Span> {
    &self.literal
  }

  /// Returns the case body block.
  #[inline(always)]
  pub const fn block(&self) -> &Block<S, Span, A> {
    &self.block
  }
}

/// A `default { ... }` arm in a Yul `switch` statement.
#[derive(Clone)]
pub struct DefaultCase<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) block: Block<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for DefaultCase<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> DefaultCase<S, Span, A> {
  /// Creates a new default case.
  #[inline(always)]
  pub const fn new(span: Span, block: Block<S, Span, A>) -> Self {
    Self { span, block }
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

  /// Returns the default body block.
  #[inline(always)]
  pub const fn block(&self) -> &Block<S, Span, A> {
    &self.block
  }
}

/// A single arm of a `switch` statement (`case` or `default`).
#[derive(Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Case<S, Span = SimpleSpan, A: Allocator = Global> {
  /// A `case <literal> { ... }` arm.
  Switch(SwitchCase<S, Span, A>),
  /// A `default { ... }` arm.
  Default(DefaultCase<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for Case<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Switch(c) => c.as_span(),
      Self::Default(d) => d.as_span(),
    }
  }
}

/// A Yul `switch` statement (`switch expr case 0 { ... } default { ... }`).
///
/// Spec: [Yul Switch Statement](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulSwitchStatement)
#[derive(Clone)]
pub struct SwitchStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) expression: Expression<S, Span, A>,
  pub(crate) cases: Vec<SwitchCase<S, Span, A>, A>,
  pub(crate) default: Option<DefaultCase<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for SwitchStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> SwitchStatement<S, Span, A> {
  /// Creates a new `switch` statement.
  #[inline(always)]
  pub const fn new(
    span: Span,
    expression: Expression<S, Span, A>,
    cases: Vec<SwitchCase<S, Span, A>, A>,
    default: Option<DefaultCase<S, Span, A>>,
  ) -> Self {
    Self {
      span,
      expression,
      cases,
      default,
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

  /// Returns the switched expression.
  #[inline(always)]
  pub const fn expression(&self) -> &Expression<S, Span, A> {
    &self.expression
  }

  /// Returns the `case` arms.
  #[inline(always)]
  pub fn cases(&self) -> &[SwitchCase<S, Span, A>] {
    &self.cases
  }

  /// Returns the optional `default` arm.
  #[inline(always)]
  pub const fn default_case(&self) -> Option<&DefaultCase<S, Span, A>> {
    self.default.as_ref()
  }
}

/// Parameter list of a Yul function definition (`(a, b)`).
#[derive(Clone)]
pub struct FunctionDefinitionArguments<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) arguments: Vec<VariableName<S, Span>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for FunctionDefinitionArguments<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> FunctionDefinitionArguments<S, Span, A> {
  /// Creates a new function definition argument list.
  #[inline(always)]
  pub const fn new(span: Span, arguments: Vec<VariableName<S, Span>, A>) -> Self {
    Self { span, arguments }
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

  /// Returns the argument parameter slice.
  #[inline(always)]
  pub fn arguments(&self) -> &[VariableName<S, Span>] {
    &self.arguments
  }
}

/// Return-parameter list of a Yul function definition (`-> r1, r2`).
#[derive(Clone)]
pub struct FunctionDefinitionReturnParameters<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) return_parameters: Vec<VariableName<S, Span>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for FunctionDefinitionReturnParameters<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> FunctionDefinitionReturnParameters<S, Span, A> {
  /// Creates a new function definition return-parameter list.
  #[inline(always)]
  pub const fn new(span: Span, return_parameters: Vec<VariableName<S, Span>, A>) -> Self {
    Self {
      span,
      return_parameters,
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

  /// Returns the return parameters slice.
  #[inline(always)]
  pub fn return_parameters(&self) -> &[VariableName<S, Span>] {
    &self.return_parameters
  }
}

/// A Yul function definition (`function f(a, b) -> r { ... }`).
///
/// Spec: [Yul Function Definition](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulFunctionDefinition)
#[derive(Clone)]
pub struct FunctionDefinition<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: FunctionName<S, Span>,
  pub(crate) arguments: FunctionDefinitionArguments<S, Span, A>,
  pub(crate) return_parameters: Option<FunctionDefinitionReturnParameters<S, Span, A>>,
  pub(crate) block: Block<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for FunctionDefinition<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> FunctionDefinition<S, Span, A> {
  /// Creates a new Yul function definition.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: FunctionName<S, Span>,
    arguments: FunctionDefinitionArguments<S, Span, A>,
    return_parameters: Option<FunctionDefinitionReturnParameters<S, Span, A>>,
    block: Block<S, Span, A>,
  ) -> Self {
    Self {
      span,
      name,
      arguments,
      return_parameters,
      block,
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

  /// Returns the function name.
  #[inline(always)]
  pub const fn name(&self) -> &FunctionName<S, Span> {
    &self.name
  }

  /// Returns the parameter list.
  #[inline(always)]
  pub const fn arguments(&self) -> &FunctionDefinitionArguments<S, Span, A> {
    &self.arguments
  }

  /// Returns the optional return-parameter list.
  #[inline(always)]
  pub const fn return_parameters(&self) -> Option<&FunctionDefinitionReturnParameters<S, Span, A>> {
    self.return_parameters.as_ref()
  }

  /// Returns the function body block.
  #[inline(always)]
  pub const fn block(&self) -> &Block<S, Span, A> {
    &self.block
  }
}

/// A Yul statement.
///
/// Larger compound forms (`For`, `Switch`, `FunctionDefinition`) are boxed in the tree's allocator
/// `A` to keep `Statement` compact and cache-friendly.
///
/// Spec: [Yul Statement](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulStatement)
#[derive(Clone, From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Statement<S, Span = SimpleSpan, A: Allocator = Global> {
  /// A `leave` statement.
  Leave(Leave<Span>),
  /// A `break` statement.
  Break(Break<Span>),
  /// A `continue` statement.
  Continue(Continue<Span>),
  /// A block `{ ... }`.
  Block(Block<S, Span, A>),
  /// A variable declaration `let ...`.
  VariableDeclaration(VariableDeclaration<S, Span, A>),
  /// An assignment `x := ...`.
  Assignment(Assignment<S, Span, A>),
  /// A standalone function call `f(...)`.
  FunctionCall(FunctionCall<S, Span, A>),
  /// An `if` statement.
  If(IfStatement<S, Span, A>),
  /// A `for` loop.
  For(Box<ForStatement<S, Span, A>, A>),
  /// A `switch` statement.
  Switch(Box<SwitchStatement<S, Span, A>, A>),
  /// A `function` definition.
  FunctionDefinition(Box<FunctionDefinition<S, Span, A>, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for Statement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Leave(s) => s.as_span(),
      Self::Break(s) => s.as_span(),
      Self::Continue(s) => s.as_span(),
      Self::Block(s) => s.as_span(),
      Self::VariableDeclaration(s) => s.as_span(),
      Self::Assignment(s) => s.as_span(),
      Self::FunctionCall(s) => s.as_span(),
      Self::If(s) => s.as_span(),
      Self::For(s) => s.as_span(),
      Self::Switch(s) => s.as_span(),
      Self::FunctionDefinition(s) => s.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> Statement<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Leave(s) => *s.span(),
      Self::Break(s) => *s.span(),
      Self::Continue(s) => *s.span(),
      Self::Block(s) => s.span,
      Self::VariableDeclaration(s) => s.span(),
      Self::Assignment(s) => s.span(),
      Self::FunctionCall(s) => s.span,
      Self::If(s) => s.span,
      Self::For(s) => s.span,
      Self::Switch(s) => s.span,
      Self::FunctionDefinition(s) => s.span,
    }
  }
}
