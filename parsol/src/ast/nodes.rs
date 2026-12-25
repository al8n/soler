//! Allocating Solidity AST nodes parameterized over `A: Allocator = Global`.
//!
//! Recursive `Box` fields are held through private `ExprBox` / `TypeBox` / `StmtBox` wrappers whose
//! `Drop` implementations release trees iteratively in O(1) native stack and zero allocations,
//! while keeping the public enums (`Expression`, `TypeName`, `Statement`) free of direct `Drop`
//! impls so `derive_more::{Unwrap, TryUnwrap}` work by value.

use core::alloc::Allocator;
use std::{alloc::Global, boxed::Box, vec::Vec};

use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use lexsol::sol::LitStr;
use tokora::{
  SimpleSpan,
  span::{AsSpan, Spanned},
};

use super::leaves::{
  AssignOp, BinaryOp, BoolLiteral, BreakStatement, ContinueStatement, DataLocation, ElementaryType,
  Identifier, NumberLiteral, PlaceholderStatement, PostfixOp, StateMutability, ThrowStatement,
  UnaryOp, Visibility,
};
use super::ops::{ExprBox, StmtBox, TypeBox};

// ── Paths & literals ────────────────────────────────────────────────────────────────────────────

/// A dot-separated Solidity identifier path (`A`, `A.B.C`).
pub struct IdentifierPath<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) segments: Vec<Identifier<S, Span>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for IdentifierPath<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> IdentifierPath<S, Span, A> {
  /// Creates a new identifier path.
  #[inline(always)]
  pub const fn new(span: Span, segments: Vec<Identifier<S, Span>, A>) -> Self {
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

  /// Returns the path segments.
  #[inline(always)]
  pub fn segments(&self) -> &[Identifier<S, Span>] {
    &self.segments
  }
}

/// A Solidity string, hex string, or unicode string literal, supporting consecutive parts
/// (`"foo" "bar"`, `hex"aa" hex"bb"`, `unicode"a" unicode"b"`) without copying.
pub struct StringLiteral<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) parts: Vec<Spanned<LitStr<S>, Span>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for StringLiteral<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> StringLiteral<S, Span, A> {
  /// Creates a new string literal from one or more consecutive parts.
  #[inline(always)]
  pub const fn new(span: Span, parts: Vec<Spanned<LitStr<S>, Span>, A>) -> Self {
    Self { span, parts }
  }

  /// Returns a copy of the span covering all parts.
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

  /// Returns the consecutive string literal parts.
  #[inline(always)]
  pub fn parts(&self) -> &[Spanned<LitStr<S>, Span>] {
    &self.parts
  }
}

/// A Solidity literal expression (boolean, number with optional denomination, or string).
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Literal<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Boolean literal (`true` or `false`).
  Bool(BoolLiteral<S, Span>),
  /// Number literal with optional denomination (`42`, `1 ether`, `0xff`).
  Number(NumberLiteral<S, Span>),
  /// Regular, hex, or unicode string literal (possibly multi-part).
  String(StringLiteral<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for Literal<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Bool(b) => b.as_span(),
      Self::Number(n) => n.as_span(),
      Self::String(s) => s.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> Literal<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Bool(b) => b.span(),
      Self::Number(n) => n.span(),
      Self::String(s) => s.span,
    }
  }
}

// ── Types ───────────────────────────────────────────────────────────────────────────────────────

/// An array type name (`T[]` or `T[N]`).
pub struct ArrayTypeName<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) base: TypeBox<S, Span, A>,
  pub(crate) length: Option<ExprBox<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ArrayTypeName<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ArrayTypeName<S, Span, A> {
  /// Creates a new array type name.
  #[inline(always)]
  pub fn new(
    span: Span,
    base: Box<TypeName<S, Span, A>, A>,
    length: Option<Box<Expression<S, Span, A>, A>>,
  ) -> Self {
    Self {
      span,
      base: TypeBox::new(base),
      length: length.map(ExprBox::new),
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

  /// Returns the element base type.
  #[inline(always)]
  pub fn base(&self) -> &TypeName<S, Span, A> {
    self.base.get()
  }

  /// Returns the optional length expression.
  #[inline(always)]
  pub fn length(&self) -> Option<&Expression<S, Span, A>> {
    self.length.as_ref().map(ExprBox::get)
  }
}

/// A `mapping(KeyType keyName? => ValueType valueName?)` type name.
pub struct MappingTypeName<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) key_type: TypeBox<S, Span, A>,
  pub(crate) key_name: Option<Identifier<S, Span>>,
  pub(crate) value_type: TypeBox<S, Span, A>,
  pub(crate) value_name: Option<Identifier<S, Span>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for MappingTypeName<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> MappingTypeName<S, Span, A> {
  /// Creates a new mapping type name.
  #[inline(always)]
  pub fn new(
    span: Span,
    key_type: Box<TypeName<S, Span, A>, A>,
    key_name: Option<Identifier<S, Span>>,
    value_type: Box<TypeName<S, Span, A>, A>,
    value_name: Option<Identifier<S, Span>>,
  ) -> Self {
    Self {
      span,
      key_type: TypeBox::new(key_type),
      key_name,
      value_type: TypeBox::new(value_type),
      value_name,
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

  /// Returns the mapping key type.
  #[inline(always)]
  pub fn key_type(&self) -> &TypeName<S, Span, A> {
    self.key_type.get()
  }

  /// Returns the optional mapping key parameter name.
  #[inline(always)]
  pub const fn key_name(&self) -> Option<&Identifier<S, Span>> {
    self.key_name.as_ref()
  }

  /// Returns the mapping value type.
  #[inline(always)]
  pub fn value_type(&self) -> &TypeName<S, Span, A> {
    self.value_type.get()
  }

  /// Returns the optional mapping value parameter name.
  #[inline(always)]
  pub const fn value_name(&self) -> Option<&Identifier<S, Span>> {
    self.value_name.as_ref()
  }
}

/// A parameter declaration (`uint256 memory x`, `bytes memory`, `address`).
pub struct ParameterDeclaration<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) ty: TypeName<S, Span, A>,
  pub(crate) location: Option<Spanned<DataLocation, Span>>,
  pub(crate) name: Option<Identifier<S, Span>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ParameterDeclaration<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ParameterDeclaration<S, Span, A> {
  /// Creates a new parameter declaration.
  #[inline(always)]
  pub const fn new(
    span: Span,
    ty: TypeName<S, Span, A>,
    location: Option<Spanned<DataLocation, Span>>,
    name: Option<Identifier<S, Span>>,
  ) -> Self {
    Self {
      span,
      ty,
      location,
      name,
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

  /// Returns the parameter type.
  #[inline(always)]
  pub const fn ty(&self) -> &TypeName<S, Span, A> {
    &self.ty
  }

  /// Returns the optional data location specifier.
  #[inline(always)]
  pub const fn location(&self) -> Option<&Spanned<DataLocation, Span>> {
    self.location.as_ref()
  }

  /// Returns the optional parameter name.
  #[inline(always)]
  pub const fn name(&self) -> Option<&Identifier<S, Span>> {
    self.name.as_ref()
  }
}

/// A function type name (`function(uint) external view returns (bool)`).
pub struct FunctionTypeName<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) parameters: Vec<ParameterDeclaration<S, Span, A>, A>,
  pub(crate) visibility: Option<Spanned<Visibility, Span>>,
  pub(crate) mutability: Option<Spanned<StateMutability, Span>>,
  pub(crate) returns: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for FunctionTypeName<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> FunctionTypeName<S, Span, A> {
  /// Creates a new function type name.
  #[inline(always)]
  pub const fn new(
    span: Span,
    parameters: Vec<ParameterDeclaration<S, Span, A>, A>,
    visibility: Option<Spanned<Visibility, Span>>,
    mutability: Option<Spanned<StateMutability, Span>>,
    returns: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
  ) -> Self {
    Self {
      span,
      parameters,
      visibility,
      mutability,
      returns,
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

  /// Returns the parameter list.
  #[inline(always)]
  pub fn parameters(&self) -> &[ParameterDeclaration<S, Span, A>] {
    &self.parameters
  }

  /// Returns the optional visibility specifier.
  #[inline(always)]
  pub const fn visibility(&self) -> Option<&Spanned<Visibility, Span>> {
    self.visibility.as_ref()
  }

  /// Returns the optional state mutability specifier.
  #[inline(always)]
  pub const fn mutability(&self) -> Option<&Spanned<StateMutability, Span>> {
    self.mutability.as_ref()
  }

  /// Returns the optional return parameter list.
  #[inline(always)]
  pub fn returns(&self) -> Option<&[ParameterDeclaration<S, Span, A>]> {
    self.returns.as_deref()
  }
}

/// A Solidity type name.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum TypeName<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Elementary type (`uint256`, `address payable`, `bytes32`, `bool`, `string`, etc.).
  Elementary(ElementaryType<S, Span>),
  /// User-defined type path (`MyStruct`, `Lib.MyType`).
  UserDefined(IdentifierPath<S, Span, A>),
  /// Array type (`T[]` or `T[N]`).
  Array(ArrayTypeName<S, Span, A>),
  /// Mapping type (`mapping(K => V)`).
  Mapping(MappingTypeName<S, Span, A>),
  /// Function type (`function(...) external pure returns (...)`).
  Function(FunctionTypeName<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for TypeName<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Elementary(e) => e.as_span(),
      Self::UserDefined(p) => p.as_span(),
      Self::Array(a) => a.as_span(),
      Self::Mapping(m) => m.as_span(),
      Self::Function(f) => f.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> TypeName<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Elementary(e) => e.span(),
      Self::UserDefined(p) => p.span,
      Self::Array(a) => a.span,
      Self::Mapping(m) => m.span,
      Self::Function(f) => f.span,
    }
  }
}

// ── Expressions ─────────────────────────────────────────────────────────────────────────────────

/// A prefix unary operation (`!x`, `~x`, `++x`, `--x`, `delete x`, `-x`).
pub struct UnaryExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) op: Spanned<UnaryOp, Span>,
  pub(crate) operand: ExprBox<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for UnaryExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> UnaryExpression<S, Span, A> {
  /// Creates a new prefix unary expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    op: Spanned<UnaryOp, Span>,
    operand: Box<Expression<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      op,
      operand: ExprBox::new(operand),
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

  /// Returns the spanned unary operator.
  #[inline(always)]
  pub const fn op(&self) -> &Spanned<UnaryOp, Span> {
    &self.op
  }

  /// Returns the operand expression.
  #[inline(always)]
  pub fn operand(&self) -> &Expression<S, Span, A> {
    self.operand.get()
  }
}

/// A postfix unary operation (`x++`, `x--`).
pub struct PostfixExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) operand: ExprBox<S, Span, A>,
  pub(crate) op: Spanned<PostfixOp, Span>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for PostfixExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> PostfixExpression<S, Span, A> {
  /// Creates a new postfix expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    operand: Box<Expression<S, Span, A>, A>,
    op: Spanned<PostfixOp, Span>,
  ) -> Self {
    Self {
      span,
      operand: ExprBox::new(operand),
      op,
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

  /// Returns the operand expression.
  #[inline(always)]
  pub fn operand(&self) -> &Expression<S, Span, A> {
    self.operand.get()
  }

  /// Returns the spanned postfix operator.
  #[inline(always)]
  pub const fn op(&self) -> &Spanned<PostfixOp, Span> {
    &self.op
  }
}

/// A binary operation (`a + b`, `a ** b`, `a && b`, etc.).
pub struct BinaryExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) lhs: ExprBox<S, Span, A>,
  pub(crate) op: Spanned<BinaryOp, Span>,
  pub(crate) rhs: ExprBox<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for BinaryExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> BinaryExpression<S, Span, A> {
  /// Creates a new binary expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    lhs: Box<Expression<S, Span, A>, A>,
    op: Spanned<BinaryOp, Span>,
    rhs: Box<Expression<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      lhs: ExprBox::new(lhs),
      op,
      rhs: ExprBox::new(rhs),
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

  /// Returns the left-hand operand.
  #[inline(always)]
  pub fn lhs(&self) -> &Expression<S, Span, A> {
    self.lhs.get()
  }

  /// Returns the spanned binary operator.
  #[inline(always)]
  pub const fn op(&self) -> &Spanned<BinaryOp, Span> {
    &self.op
  }

  /// Returns the right-hand operand.
  #[inline(always)]
  pub fn rhs(&self) -> &Expression<S, Span, A> {
    self.rhs.get()
  }
}

/// An assignment expression (`a = b`, `a += b`, etc.).
pub struct AssignExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) lhs: ExprBox<S, Span, A>,
  pub(crate) op: Spanned<AssignOp, Span>,
  pub(crate) rhs: ExprBox<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for AssignExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> AssignExpression<S, Span, A> {
  /// Creates a new assignment expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    lhs: Box<Expression<S, Span, A>, A>,
    op: Spanned<AssignOp, Span>,
    rhs: Box<Expression<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      lhs: ExprBox::new(lhs),
      op,
      rhs: ExprBox::new(rhs),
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

  /// Returns the left-hand target expression.
  #[inline(always)]
  pub fn lhs(&self) -> &Expression<S, Span, A> {
    self.lhs.get()
  }

  /// Returns the spanned assignment operator.
  #[inline(always)]
  pub const fn op(&self) -> &Spanned<AssignOp, Span> {
    &self.op
  }

  /// Returns the right-hand value expression.
  #[inline(always)]
  pub fn rhs(&self) -> &Expression<S, Span, A> {
    self.rhs.get()
  }
}

/// A ternary conditional expression (`cond ? then_branch : else_branch`).
pub struct ConditionalExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) condition: ExprBox<S, Span, A>,
  pub(crate) then_branch: ExprBox<S, Span, A>,
  pub(crate) else_branch: ExprBox<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ConditionalExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ConditionalExpression<S, Span, A> {
  /// Creates a new conditional expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    condition: Box<Expression<S, Span, A>, A>,
    then_branch: Box<Expression<S, Span, A>, A>,
    else_branch: Box<Expression<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      condition: ExprBox::new(condition),
      then_branch: ExprBox::new(then_branch),
      else_branch: ExprBox::new(else_branch),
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
  pub fn condition(&self) -> &Expression<S, Span, A> {
    self.condition.get()
  }

  /// Returns the true branch expression.
  #[inline(always)]
  pub fn then_branch(&self) -> &Expression<S, Span, A> {
    self.then_branch.get()
  }

  /// Returns the false branch expression.
  #[inline(always)]
  pub fn else_branch(&self) -> &Expression<S, Span, A> {
    self.else_branch.get()
  }
}

/// A `name: value` pair inside named call arguments (`f({a: 1})`) or call options (`f{gas: 100}`).
pub struct NamedArgument<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: Identifier<S, Span>,
  pub(crate) value: Expression<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for NamedArgument<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> NamedArgument<S, Span, A> {
  /// Creates a new named argument.
  #[inline(always)]
  pub const fn new(span: Span, name: Identifier<S, Span>, value: Expression<S, Span, A>) -> Self {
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

  /// Returns the argument name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the argument value expression.
  #[inline(always)]
  pub const fn value(&self) -> &Expression<S, Span, A> {
    &self.value
  }
}

/// Positional function call arguments (`(a, b, c)`).
pub struct PositionalArguments<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) args: Vec<Expression<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for PositionalArguments<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> PositionalArguments<S, Span, A> {
  /// Creates positional call arguments.
  #[inline(always)]
  pub const fn new(span: Span, args: Vec<Expression<S, Span, A>, A>) -> Self {
    Self { span, args }
  }

  /// Returns a copy of the span (including parentheses).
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

  /// Returns the argument expressions.
  #[inline(always)]
  pub fn args(&self) -> &[Expression<S, Span, A>] {
    &self.args
  }
}

/// Named function call arguments (`({a: 1, b: 2})`).
pub struct NamedArguments<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) args: Vec<NamedArgument<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for NamedArguments<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> NamedArguments<S, Span, A> {
  /// Creates named call arguments.
  #[inline(always)]
  pub const fn new(span: Span, args: Vec<NamedArgument<S, Span, A>, A>) -> Self {
    Self { span, args }
  }

  /// Returns a copy of the span (including parentheses).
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

  /// Returns the named argument entries.
  #[inline(always)]
  pub fn args(&self) -> &[NamedArgument<S, Span, A>] {
    &self.args
  }
}

/// Argument list of a function, event, or custom error call.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum CallArguments<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Positional arguments `(e1, e2)`.
  Positional(PositionalArguments<S, Span, A>),
  /// Named arguments `({k1: e1, k2: e2})`.
  Named(NamedArguments<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for CallArguments<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Positional(p) => p.as_span(),
      Self::Named(n) => n.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> CallArguments<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Positional(p) => p.span,
      Self::Named(n) => n.span,
    }
  }
}

/// A function call expression (`f(a, b)` or `f({a: 1})`).
pub struct CallExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) callee: ExprBox<S, Span, A>,
  pub(crate) arguments: CallArguments<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for CallExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> CallExpression<S, Span, A> {
  /// Creates a new function call expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    callee: Box<Expression<S, Span, A>, A>,
    arguments: CallArguments<S, Span, A>,
  ) -> Self {
    Self {
      span,
      callee: ExprBox::new(callee),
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

  /// Returns the callee expression.
  #[inline(always)]
  pub fn callee(&self) -> &Expression<S, Span, A> {
    self.callee.get()
  }

  /// Returns the call arguments.
  #[inline(always)]
  pub const fn arguments(&self) -> &CallArguments<S, Span, A> {
    &self.arguments
  }
}

/// Function call options (`callee{value: 1 ether, gas: 5000}`).
pub struct CallOptionsExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) callee: ExprBox<S, Span, A>,
  pub(crate) options: Vec<NamedArgument<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for CallOptionsExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> CallOptionsExpression<S, Span, A> {
  /// Creates a new function call options expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    callee: Box<Expression<S, Span, A>, A>,
    options: Vec<NamedArgument<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      callee: ExprBox::new(callee),
      options,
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

  /// Returns the underlying expression receiving options.
  #[inline(always)]
  pub fn callee(&self) -> &Expression<S, Span, A> {
    self.callee.get()
  }

  /// Returns the named options.
  #[inline(always)]
  pub fn options(&self) -> &[NamedArgument<S, Span, A>] {
    &self.options
  }
}

/// A member access expression (`obj.member` or `fn.address`).
pub struct MemberAccessExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) object: ExprBox<S, Span, A>,
  pub(crate) member: Identifier<S, Span>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for MemberAccessExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> MemberAccessExpression<S, Span, A> {
  /// Creates a new member access expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    object: Box<Expression<S, Span, A>, A>,
    member: Identifier<S, Span>,
  ) -> Self {
    Self {
      span,
      object: ExprBox::new(object),
      member,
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

  /// Returns the base object expression.
  #[inline(always)]
  pub fn object(&self) -> &Expression<S, Span, A> {
    self.object.get()
  }

  /// Returns the member identifier.
  #[inline(always)]
  pub const fn member(&self) -> &Identifier<S, Span> {
    &self.member
  }
}

/// An index access expression (`arr[i]` or `uint[]` in type expressions).
pub struct IndexAccessExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) base: ExprBox<S, Span, A>,
  pub(crate) index: Option<ExprBox<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for IndexAccessExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> IndexAccessExpression<S, Span, A> {
  /// Creates a new index access expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    base: Box<Expression<S, Span, A>, A>,
    index: Option<Box<Expression<S, Span, A>, A>>,
  ) -> Self {
    Self {
      span,
      base: ExprBox::new(base),
      index: index.map(ExprBox::new),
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

  /// Returns the indexed base expression.
  #[inline(always)]
  pub fn base(&self) -> &Expression<S, Span, A> {
    self.base.get()
  }

  /// Returns the optional index expression.
  #[inline(always)]
  pub fn index(&self) -> Option<&Expression<S, Span, A>> {
    self.index.as_ref().map(ExprBox::get)
  }
}

/// An index range (slice) expression (`arr[start:end]`, `arr[:end]`, `arr[start:]`, `arr[:]`).
pub struct IndexRangeAccessExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) base: ExprBox<S, Span, A>,
  pub(crate) start: Option<ExprBox<S, Span, A>>,
  pub(crate) end: Option<ExprBox<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for IndexRangeAccessExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> IndexRangeAccessExpression<S, Span, A> {
  /// Creates a new slice expression.
  #[inline(always)]
  pub fn new(
    span: Span,
    base: Box<Expression<S, Span, A>, A>,
    start: Option<Box<Expression<S, Span, A>, A>>,
    end: Option<Box<Expression<S, Span, A>, A>>,
  ) -> Self {
    Self {
      span,
      base: ExprBox::new(base),
      start: start.map(ExprBox::new),
      end: end.map(ExprBox::new),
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

  /// Returns the sliced base expression.
  #[inline(always)]
  pub fn base(&self) -> &Expression<S, Span, A> {
    self.base.get()
  }

  /// Returns the optional start index expression.
  #[inline(always)]
  pub fn start(&self) -> Option<&Expression<S, Span, A>> {
    self.start.as_ref().map(ExprBox::get)
  }

  /// Returns the optional end index expression.
  #[inline(always)]
  pub fn end(&self) -> Option<&Expression<S, Span, A>> {
    self.end.as_ref().map(ExprBox::get)
  }
}

/// A `new TypeName` expression.
pub struct NewExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) ty: TypeBox<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for NewExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> NewExpression<S, Span, A> {
  /// Creates a new `new TypeName` expression.
  #[inline(always)]
  pub fn new(span: Span, ty: Box<TypeName<S, Span, A>, A>) -> Self {
    Self {
      span,
      ty: TypeBox::new(ty),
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

  /// Returns the allocated type name.
  #[inline(always)]
  pub fn ty(&self) -> &TypeName<S, Span, A> {
    self.ty.get()
  }
}

/// A parenthesized or tuple expression (`(a)`, `(a, , c)`, `()`).
pub struct TupleExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) elements: Vec<Option<Expression<S, Span, A>>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for TupleExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> TupleExpression<S, Span, A> {
  /// Creates a new tuple expression.
  #[inline(always)]
  pub const fn new(span: Span, elements: Vec<Option<Expression<S, Span, A>>, A>) -> Self {
    Self { span, elements }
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

  /// Returns the tuple components (`None` marks omitted slots like `(a, , c)`).
  #[inline(always)]
  pub fn elements(&self) -> &[Option<Expression<S, Span, A>>] {
    &self.elements
  }
}

/// An inline array literal expression (`[1, 2, 3]`).
pub struct InlineArrayExpression<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) elements: Vec<Expression<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for InlineArrayExpression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> InlineArrayExpression<S, Span, A> {
  /// Creates a new inline array expression.
  #[inline(always)]
  pub const fn new(span: Span, elements: Vec<Expression<S, Span, A>, A>) -> Self {
    Self { span, elements }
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

  /// Returns the array elements.
  #[inline(always)]
  pub fn elements(&self) -> &[Expression<S, Span, A>] {
    &self.elements
  }
}

/// A Solidity expression.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Expression<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Identifier (`x`, `type`).
  Identifier(Identifier<S, Span>),
  /// Literal (`true`, `42 ether`, `"hi" "there"`).
  Literal(Literal<S, Span, A>),
  /// Elementary type expression (`uint256`, `address`, `payable` in `payable(x)`).
  ElementaryType(ElementaryType<S, Span>),
  /// Prefix unary operation (`!x`, `-x`, `delete x`, `++x`).
  Unary(UnaryExpression<S, Span, A>),
  /// Postfix unary operation (`x++`, `x--`).
  Postfix(PostfixExpression<S, Span, A>),
  /// Binary operation (`a + b`, `a ** b`).
  Binary(BinaryExpression<S, Span, A>),
  /// Assignment (`a = b`, `a += b`).
  Assign(AssignExpression<S, Span, A>),
  /// Conditional (`c ? a : b`).
  Conditional(ConditionalExpression<S, Span, A>),
  /// Function call (`f(a, b)` or `f({a: 1})`).
  Call(CallExpression<S, Span, A>),
  /// Function call options (`f{value: 1 ether}`).
  CallOptions(CallOptionsExpression<S, Span, A>),
  /// Member access (`a.b` or `f.address`).
  MemberAccess(MemberAccessExpression<S, Span, A>),
  /// Index access (`a[i]` or `uint[]`).
  IndexAccess(IndexAccessExpression<S, Span, A>),
  /// Index range slice (`a[i:j]`).
  IndexRangeAccess(IndexRangeAccessExpression<S, Span, A>),
  /// Contract or array creation (`new C`, `new uint[]`).
  New(NewExpression<S, Span, A>),
  /// Tuple or parenthesized expression (`(a)`, `(a, , b)`).
  Tuple(TupleExpression<S, Span, A>),
  /// Inline array expression (`[1, 2]`).
  InlineArray(InlineArrayExpression<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for Expression<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Identifier(i) => i.as_span(),
      Self::Literal(l) => l.as_span(),
      Self::ElementaryType(t) => t.as_span(),
      Self::Unary(u) => u.as_span(),
      Self::Postfix(p) => p.as_span(),
      Self::Binary(b) => b.as_span(),
      Self::Assign(a) => a.as_span(),
      Self::Conditional(c) => c.as_span(),
      Self::Call(c) => c.as_span(),
      Self::CallOptions(o) => o.as_span(),
      Self::MemberAccess(m) => m.as_span(),
      Self::IndexAccess(i) => i.as_span(),
      Self::IndexRangeAccess(r) => r.as_span(),
      Self::New(n) => n.as_span(),
      Self::Tuple(t) => t.as_span(),
      Self::InlineArray(a) => a.as_span(),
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
      Self::Identifier(i) => i.span(),
      Self::Literal(l) => l.span(),
      Self::ElementaryType(t) => t.span(),
      Self::Unary(u) => u.span,
      Self::Postfix(p) => p.span,
      Self::Binary(b) => b.span,
      Self::Assign(a) => a.span,
      Self::Conditional(c) => c.span,
      Self::Call(c) => c.span,
      Self::CallOptions(o) => o.span,
      Self::MemberAccess(m) => m.span,
      Self::IndexAccess(i) => i.span,
      Self::IndexRangeAccess(r) => r.span,
      Self::New(n) => n.span,
      Self::Tuple(t) => t.span,
      Self::InlineArray(a) => a.span,
    }
  }
}

// ── Statements ──────────────────────────────────────────────────────────────────────────────────

/// A single local variable declaration (`uint256 memory x`).
pub struct VariableDeclaration<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) ty: TypeName<S, Span, A>,
  pub(crate) location: Option<Spanned<DataLocation, Span>>,
  pub(crate) name: Identifier<S, Span>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for VariableDeclaration<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> VariableDeclaration<S, Span, A> {
  /// Creates a new variable declaration.
  #[inline(always)]
  pub const fn new(
    span: Span,
    ty: TypeName<S, Span, A>,
    location: Option<Spanned<DataLocation, Span>>,
    name: Identifier<S, Span>,
  ) -> Self {
    Self {
      span,
      ty,
      location,
      name,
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

  /// Returns the variable type.
  #[inline(always)]
  pub const fn ty(&self) -> &TypeName<S, Span, A> {
    &self.ty
  }

  /// Returns the optional data location specifier.
  #[inline(always)]
  pub const fn location(&self) -> Option<&Spanned<DataLocation, Span>> {
    self.location.as_ref()
  }

  /// Returns the declared variable name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }
}

/// Tuple of variable declarations (`(uint a, , string memory b)`).
pub struct VariableDeclarationTuple<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) declarations: Vec<Option<VariableDeclaration<S, Span, A>>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for VariableDeclarationTuple<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> VariableDeclarationTuple<S, Span, A> {
  /// Creates a new tuple of variable declarations.
  #[inline(always)]
  pub const fn new(
    span: Span,
    declarations: Vec<Option<VariableDeclaration<S, Span, A>>, A>,
  ) -> Self {
    Self { span, declarations }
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

  /// Returns the declared slots (`None` for omitted tuple components).
  #[inline(always)]
  pub fn declarations(&self) -> &[Option<VariableDeclaration<S, Span, A>>] {
    &self.declarations
  }
}

/// Target of a [`VariableDeclarationStatement`]: one variable or a destructuring tuple.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum VariableDeclarationTarget<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Single variable (`uint x = 1;`).
  Single(VariableDeclaration<S, Span, A>),
  /// Tuple declaration (`(uint a, , bool b) = f();`).
  Tuple(VariableDeclarationTuple<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for VariableDeclarationTarget<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Single(v) => v.as_span(),
      Self::Tuple(t) => t.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> VariableDeclarationTarget<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Single(v) => v.span,
      Self::Tuple(t) => t.span,
    }
  }
}

/// A local variable declaration statement (`uint x = 1;`, `(uint a, bool b) = f();`).
pub struct VariableDeclarationStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) target: VariableDeclarationTarget<S, Span, A>,
  pub(crate) initializer: Option<Expression<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for VariableDeclarationStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> VariableDeclarationStatement<S, Span, A> {
  /// Creates a new variable declaration statement.
  #[inline(always)]
  pub const fn new(
    span: Span,
    target: VariableDeclarationTarget<S, Span, A>,
    initializer: Option<Expression<S, Span, A>>,
  ) -> Self {
    Self {
      span,
      target,
      initializer,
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

  /// Returns the declaration target.
  #[inline(always)]
  pub const fn target(&self) -> &VariableDeclarationTarget<S, Span, A> {
    &self.target
  }

  /// Returns the optional initializer expression.
  #[inline(always)]
  pub const fn initializer(&self) -> Option<&Expression<S, Span, A>> {
    self.initializer.as_ref()
  }
}

/// A Solidity block (`{ stmt* }` or `unchecked { stmt* }`).
pub struct Block<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) unchecked: bool,
  pub(crate) statements: Vec<Statement<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for Block<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> Block<S, Span, A> {
  /// Creates a new block.
  #[inline(always)]
  pub const fn new(span: Span, unchecked: bool, statements: Vec<Statement<S, Span, A>, A>) -> Self {
    Self {
      span,
      unchecked,
      statements,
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

  /// Returns `true` for an `unchecked { ... }` block.
  #[inline(always)]
  pub const fn is_unchecked(&self) -> bool {
    self.unchecked
  }

  /// Returns the statements in this block.
  #[inline(always)]
  pub fn statements(&self) -> &[Statement<S, Span, A>] {
    &self.statements
  }
}

/// An `if (cond) then_branch [else else_branch]` statement.
pub struct IfStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) condition: Expression<S, Span, A>,
  pub(crate) then_branch: StmtBox<S, Span, A>,
  pub(crate) else_branch: Option<StmtBox<S, Span, A>>,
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
  pub fn new(
    span: Span,
    condition: Expression<S, Span, A>,
    then_branch: Box<Statement<S, Span, A>, A>,
    else_branch: Option<Box<Statement<S, Span, A>, A>>,
  ) -> Self {
    Self {
      span,
      condition,
      then_branch: StmtBox::new(then_branch),
      else_branch: else_branch.map(StmtBox::new),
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

  /// Returns the `then` branch statement.
  #[inline(always)]
  pub fn then_branch(&self) -> &Statement<S, Span, A> {
    self.then_branch.get()
  }

  /// Returns the optional `else` branch statement.
  #[inline(always)]
  pub fn else_branch(&self) -> Option<&Statement<S, Span, A>> {
    self.else_branch.as_ref().map(StmtBox::get)
  }
}

/// A `while (cond) body` statement.
pub struct WhileStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) condition: Expression<S, Span, A>,
  pub(crate) body: StmtBox<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for WhileStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> WhileStatement<S, Span, A> {
  /// Creates a new `while` statement.
  #[inline(always)]
  pub fn new(
    span: Span,
    condition: Expression<S, Span, A>,
    body: Box<Statement<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      condition,
      body: StmtBox::new(body),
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

  /// Returns the loop condition.
  #[inline(always)]
  pub const fn condition(&self) -> &Expression<S, Span, A> {
    &self.condition
  }

  /// Returns the loop body statement.
  #[inline(always)]
  pub fn body(&self) -> &Statement<S, Span, A> {
    self.body.get()
  }
}

/// A `do body while (cond);` statement.
pub struct DoWhileStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) body: StmtBox<S, Span, A>,
  pub(crate) condition: Expression<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for DoWhileStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> DoWhileStatement<S, Span, A> {
  /// Creates a new `do ... while` statement.
  #[inline(always)]
  pub fn new(
    span: Span,
    body: Box<Statement<S, Span, A>, A>,
    condition: Expression<S, Span, A>,
  ) -> Self {
    Self {
      span,
      body: StmtBox::new(body),
      condition,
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

  /// Returns the loop body statement.
  #[inline(always)]
  pub fn body(&self) -> &Statement<S, Span, A> {
    self.body.get()
  }

  /// Returns the loop condition expression.
  #[inline(always)]
  pub const fn condition(&self) -> &Expression<S, Span, A> {
    &self.condition
  }
}

/// Initializer clause of a `for` loop.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum ForInit<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Variable declaration initializer (`uint i = 0`).
  VariableDeclaration(VariableDeclarationStatement<S, Span, A>),
  /// Expression initializer (`i = 0`).
  Expression(Expression<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for ForInit<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::VariableDeclaration(v) => v.as_span(),
      Self::Expression(e) => e.as_span(),
    }
  }
}

/// A `for (init?; cond?; post?) body` loop.
pub struct ForStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) init: Option<ForInit<S, Span, A>>,
  pub(crate) condition: Option<Expression<S, Span, A>>,
  pub(crate) post: Option<Expression<S, Span, A>>,
  pub(crate) body: StmtBox<S, Span, A>,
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
  pub fn new(
    span: Span,
    init: Option<ForInit<S, Span, A>>,
    condition: Option<Expression<S, Span, A>>,
    post: Option<Expression<S, Span, A>>,
    body: Box<Statement<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      init,
      condition,
      post,
      body: StmtBox::new(body),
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

  /// Returns the optional initializer clause.
  #[inline(always)]
  pub const fn init(&self) -> Option<&ForInit<S, Span, A>> {
    self.init.as_ref()
  }

  /// Returns the optional condition expression.
  #[inline(always)]
  pub const fn condition(&self) -> Option<&Expression<S, Span, A>> {
    self.condition.as_ref()
  }

  /// Returns the optional loop step expression.
  #[inline(always)]
  pub const fn post(&self) -> Option<&Expression<S, Span, A>> {
    self.post.as_ref()
  }

  /// Returns the loop body statement.
  #[inline(always)]
  pub fn body(&self) -> &Statement<S, Span, A> {
    self.body.get()
  }
}

/// A `return expr?;` statement.
pub struct ReturnStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) value: Option<Expression<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ReturnStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ReturnStatement<S, Span, A> {
  /// Creates a new `return` statement.
  #[inline(always)]
  pub const fn new(span: Span, value: Option<Expression<S, Span, A>>) -> Self {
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

  /// Returns the optional return expression.
  #[inline(always)]
  pub const fn value(&self) -> Option<&Expression<S, Span, A>> {
    self.value.as_ref()
  }
}

/// An expression statement (`expr;`).
pub struct ExpressionStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) expression: Expression<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ExpressionStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ExpressionStatement<S, Span, A> {
  /// Creates a new expression statement.
  #[inline(always)]
  pub const fn new(span: Span, expression: Expression<S, Span, A>) -> Self {
    Self { span, expression }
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

  /// Returns the inner expression.
  #[inline(always)]
  pub const fn expression(&self) -> &Expression<S, Span, A> {
    &self.expression
  }
}

/// An `emit EventPath(args);` statement.
pub struct EmitStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) event: IdentifierPath<S, Span, A>,
  pub(crate) arguments: CallArguments<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for EmitStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> EmitStatement<S, Span, A> {
  /// Creates a new `emit` statement.
  #[inline(always)]
  pub const fn new(
    span: Span,
    event: IdentifierPath<S, Span, A>,
    arguments: CallArguments<S, Span, A>,
  ) -> Self {
    Self {
      span,
      event,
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

  /// Returns the event path.
  #[inline(always)]
  pub const fn event(&self) -> &IdentifierPath<S, Span, A> {
    &self.event
  }

  /// Returns the event call arguments.
  #[inline(always)]
  pub const fn arguments(&self) -> &CallArguments<S, Span, A> {
    &self.arguments
  }
}

/// A `revert ErrorPath(args);` custom error revert statement.
pub struct RevertStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) error: IdentifierPath<S, Span, A>,
  pub(crate) arguments: CallArguments<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for RevertStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> RevertStatement<S, Span, A> {
  /// Creates a new `revert` statement.
  #[inline(always)]
  pub const fn new(
    span: Span,
    error: IdentifierPath<S, Span, A>,
    arguments: CallArguments<S, Span, A>,
  ) -> Self {
    Self {
      span,
      error,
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

  /// Returns the custom error path.
  #[inline(always)]
  pub const fn error(&self) -> &IdentifierPath<S, Span, A> {
    &self.error
  }

  /// Returns the custom error arguments.
  #[inline(always)]
  pub const fn arguments(&self) -> &CallArguments<S, Span, A> {
    &self.arguments
  }
}

/// A `catch [ErrorName] [(params)] { ... }` clause in a `try` statement.
pub struct CatchClause<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) error_name: Option<Identifier<S, Span>>,
  pub(crate) parameters: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
  pub(crate) body: Block<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for CatchClause<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> CatchClause<S, Span, A> {
  /// Creates a new `catch` clause.
  #[inline(always)]
  pub const fn new(
    span: Span,
    error_name: Option<Identifier<S, Span>>,
    parameters: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
    body: Block<S, Span, A>,
  ) -> Self {
    Self {
      span,
      error_name,
      parameters,
      body,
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

  /// Returns the optional caught error identifier (`Error`, `Panic`, etc.).
  #[inline(always)]
  pub const fn error_name(&self) -> Option<&Identifier<S, Span>> {
    self.error_name.as_ref()
  }

  /// Returns the optional catch parameter list.
  #[inline(always)]
  pub fn parameters(&self) -> Option<&[ParameterDeclaration<S, Span, A>]> {
    self.parameters.as_deref()
  }

  /// Returns the catch block body.
  #[inline(always)]
  pub const fn body(&self) -> &Block<S, Span, A> {
    &self.body
  }
}

/// A `try expr [returns (...)] { ... } catch ...` statement.
pub struct TryStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) expression: Expression<S, Span, A>,
  pub(crate) returns: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
  pub(crate) body: Block<S, Span, A>,
  pub(crate) catches: Vec<CatchClause<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for TryStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> TryStatement<S, Span, A> {
  /// Creates a new `try` statement.
  #[inline(always)]
  pub const fn new(
    span: Span,
    expression: Expression<S, Span, A>,
    returns: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
    body: Block<S, Span, A>,
    catches: Vec<CatchClause<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      expression,
      returns,
      body,
      catches,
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

  /// Returns the external call or contract creation expression.
  #[inline(always)]
  pub const fn expression(&self) -> &Expression<S, Span, A> {
    &self.expression
  }

  /// Returns the optional `returns (...)` parameter list.
  #[inline(always)]
  pub fn returns(&self) -> Option<&[ParameterDeclaration<S, Span, A>]> {
    self.returns.as_deref()
  }

  /// Returns the success block body.
  #[inline(always)]
  pub const fn body(&self) -> &Block<S, Span, A> {
    &self.body
  }

  /// Returns the one or more `catch` clauses.
  #[inline(always)]
  pub fn catches(&self) -> &[CatchClause<S, Span, A>] {
    &self.catches
  }
}

/// An inline Yul `assembly ["evmasm"] [("memory-safe")] { ... }` statement embedding
/// [`paryul::ast::Block`] directly in the same Solidity AST over allocator `A`.
pub struct InlineAssemblyStatement<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) dialect: Option<Spanned<LitStr<S>, Span>>,
  pub(crate) flags: Vec<Spanned<LitStr<S>, Span>, A>,
  pub(crate) body: paryul::ast::Block<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for InlineAssemblyStatement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> InlineAssemblyStatement<S, Span, A> {
  /// Creates a new inline assembly statement.
  #[inline(always)]
  pub const fn new(
    span: Span,
    dialect: Option<Spanned<LitStr<S>, Span>>,
    flags: Vec<Spanned<LitStr<S>, Span>, A>,
    body: paryul::ast::Block<S, Span, A>,
  ) -> Self {
    Self {
      span,
      dialect,
      flags,
      body,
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

  /// Returns the optional dialect string literal (e.g. `"evmasm"`).
  #[inline(always)]
  pub const fn dialect(&self) -> Option<&Spanned<LitStr<S>, Span>> {
    self.dialect.as_ref()
  }

  /// Returns the assembly flag string literals (e.g. `"memory-safe"`).
  #[inline(always)]
  pub fn flags(&self) -> &[Spanned<LitStr<S>, Span>] {
    &self.flags
  }

  /// Returns the embedded Yul block.
  #[inline(always)]
  pub const fn body(&self) -> &paryul::ast::Block<S, Span, A> {
    &self.body
  }
}

/// A Solidity statement.
///
/// Larger compound forms (`If`, `While`, `DoWhile`, `For`, `Try`) are boxed in `A` so
/// `Statement` stays compact in statement vectors and arena allocations.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum Statement<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Block `{ ... }` or `unchecked { ... }`.
  Block(Block<S, Span, A>),
  /// `if (cond) ... [else ...]` statement.
  If(Box<IfStatement<S, Span, A>, A>),
  /// `while (cond) ...` loop.
  While(Box<WhileStatement<S, Span, A>, A>),
  /// `do ... while (cond);` loop.
  DoWhile(Box<DoWhileStatement<S, Span, A>, A>),
  /// `for (...; ...; ...) ...` loop.
  For(Box<ForStatement<S, Span, A>, A>),
  /// `try ... catch ...` statement.
  Try(Box<TryStatement<S, Span, A>, A>),
  /// Inline Yul `assembly` statement.
  InlineAssembly(InlineAssemblyStatement<S, Span, A>),
  /// Local variable declaration statement.
  VariableDeclaration(VariableDeclarationStatement<S, Span, A>),
  /// Expression statement (`expr;`).
  Expression(ExpressionStatement<S, Span, A>),
  /// `return [expr];` statement.
  Return(ReturnStatement<S, Span, A>),
  /// `emit Event(...);` statement.
  Emit(EmitStatement<S, Span, A>),
  /// `revert CustomError(...);` statement.
  Revert(RevertStatement<S, Span, A>),
  /// `break;` statement.
  Break(BreakStatement<Span>),
  /// `continue;` statement.
  Continue(ContinueStatement<Span>),
  /// Legacy `throw;` statement.
  Throw(ThrowStatement<Span>),
  /// Modifier placeholder statement (`_;`).
  Placeholder(PlaceholderStatement<Span>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for Statement<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Block(b) => b.as_span(),
      Self::If(s) => s.as_span(),
      Self::While(s) => s.as_span(),
      Self::DoWhile(s) => s.as_span(),
      Self::For(s) => s.as_span(),
      Self::Try(s) => s.as_span(),
      Self::InlineAssembly(a) => a.as_span(),
      Self::VariableDeclaration(v) => v.as_span(),
      Self::Expression(e) => e.as_span(),
      Self::Return(r) => r.as_span(),
      Self::Emit(e) => e.as_span(),
      Self::Revert(r) => r.as_span(),
      Self::Break(b) => b.as_span(),
      Self::Continue(c) => c.as_span(),
      Self::Throw(t) => t.as_span(),
      Self::Placeholder(p) => p.as_span(),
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
      Self::Block(b) => b.span,
      Self::If(s) => s.span,
      Self::While(s) => s.span,
      Self::DoWhile(s) => s.span,
      Self::For(s) => s.span,
      Self::Try(s) => s.span,
      Self::InlineAssembly(a) => a.span,
      Self::VariableDeclaration(v) => v.span,
      Self::Expression(e) => e.span,
      Self::Return(r) => r.span,
      Self::Emit(e) => e.span,
      Self::Revert(r) => r.span,
      Self::Break(b) => b.span(),
      Self::Continue(c) => c.span(),
      Self::Throw(t) => t.span(),
      Self::Placeholder(p) => p.span(),
    }
  }
}
