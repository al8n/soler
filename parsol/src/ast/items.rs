//! Allocating top-level and contract-body Solidity AST nodes parameterized over
//! `A: Allocator = Global`.

use core::alloc::Allocator;
use std::{alloc::Global, vec::Vec};

use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
use lexsol::sol::LitStr;
use tokora::{
  SimpleSpan,
  span::{AsSpan, Spanned},
};

use super::leaves::{
  ContractKind, DataLocation, FunctionKind, Identifier, ImportAlias, ImportPath, ImportWildcard,
  PragmaDirective, StateMutability, UserDefinedOperator, UserDefinedValueTypeDefinition,
  VariableMutability, Visibility,
};
use super::nodes::{
  Block, CallArguments, Expression, IdentifierPath, ParameterDeclaration, TypeName,
};

// ── Imports ─────────────────────────────────────────────────────────────────────────────────────

/// A symbol-list import (`import { A, B as C } from "a.sol";`).
pub struct ImportAliases<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) aliases: Vec<ImportAlias<S, Span>, A>,
  pub(crate) path: Spanned<LitStr<S>, Span>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ImportAliases<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ImportAliases<S, Span, A> {
  /// Creates a new symbol-list import payload.
  #[inline(always)]
  pub const fn new(
    span: Span,
    aliases: Vec<ImportAlias<S, Span>, A>,
    path: Spanned<LitStr<S>, Span>,
  ) -> Self {
    Self {
      span,
      aliases,
      path,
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

  /// Returns the imported symbol aliases.
  #[inline(always)]
  pub fn aliases(&self) -> &[ImportAlias<S, Span>] {
    &self.aliases
  }

  /// Returns the imported path string literal.
  #[inline(always)]
  pub const fn path(&self) -> &Spanned<LitStr<S>, Span> {
    &self.path
  }
}

/// Form of a Solidity `import` directive.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum ImportKind<S, Span = SimpleSpan, A: Allocator = Global> {
  /// `import "a.sol";` or `import "a.sol" as A;`
  Path(ImportPath<S, Span>),
  /// `import * as A from "a.sol";`
  Wildcard(ImportWildcard<S, Span>),
  /// `import { A, B as C } from "a.sol";`
  Aliases(ImportAliases<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for ImportKind<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Path(p) => p.as_span(),
      Self::Wildcard(w) => w.as_span(),
      Self::Aliases(a) => a.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> ImportKind<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Path(p) => p.span(),
      Self::Wildcard(w) => w.span(),
      Self::Aliases(a) => a.span,
    }
  }
}

/// A Solidity `import ... ;` directive.
pub struct ImportDirective<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) kind: ImportKind<S, Span, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ImportDirective<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ImportDirective<S, Span, A> {
  /// Creates a new import directive.
  #[inline(always)]
  pub const fn new(span: Span, kind: ImportKind<S, Span, A>) -> Self {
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

  /// Returns the import form.
  #[inline(always)]
  pub const fn kind(&self) -> &ImportKind<S, Span, A> {
    &self.kind
  }
}

// ── `using` directives ──────────────────────────────────────────────────────────────────────────

/// A function entry inside `using { f, A.g as + } for T;`.
pub struct UsingFunction<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) path: IdentifierPath<S, Span, A>,
  pub(crate) operator: Option<Spanned<UserDefinedOperator, Span>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for UsingFunction<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> UsingFunction<S, Span, A> {
  /// Creates a new `using` function entry.
  #[inline(always)]
  pub const fn new(
    span: Span,
    path: IdentifierPath<S, Span, A>,
    operator: Option<Spanned<UserDefinedOperator, Span>>,
  ) -> Self {
    Self {
      span,
      path,
      operator,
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

  /// Returns the bound function identifier path.
  #[inline(always)]
  pub const fn path(&self) -> &IdentifierPath<S, Span, A> {
    &self.path
  }

  /// Returns the optional user-defined operator bound with `as <op>`.
  #[inline(always)]
  pub const fn operator(&self) -> Option<&Spanned<UserDefinedOperator, Span>> {
    self.operator.as_ref()
  }
}

/// Subject of a `using` directive: either a library path or a braced function/operator list.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum UsingKind<S, Span = SimpleSpan, A: Allocator = Global> {
  /// `using Lib for ...;`
  Library(IdentifierPath<S, Span, A>),
  /// `using { f, g as + } for ...;`
  Functions(Vec<UsingFunction<S, Span, A>, A>),
}

/// Target of a `using` directive after `for`: either `*` or a type name.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum UsingTarget<S, Span = SimpleSpan, A: Allocator = Global> {
  /// Wildcard `*`.
  Wildcard(Span),
  /// Concrete type name.
  Type(TypeName<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for UsingTarget<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Wildcard(sp) => sp,
      Self::Type(ty) => ty.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> UsingTarget<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Wildcard(sp) => *sp,
      Self::Type(ty) => ty.span(),
    }
  }
}

/// A `using <Lib | { f, g as + }> for <Type | *> [global];` directive.
pub struct UsingDirective<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) kind: UsingKind<S, Span, A>,
  pub(crate) target: UsingTarget<S, Span, A>,
  pub(crate) global: Option<Span>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for UsingDirective<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> UsingDirective<S, Span, A> {
  /// Creates a new `using` directive.
  #[inline(always)]
  pub const fn new(
    span: Span,
    kind: UsingKind<S, Span, A>,
    target: UsingTarget<S, Span, A>,
    global: Option<Span>,
  ) -> Self {
    Self {
      span,
      kind,
      target,
      global,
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

  /// Returns the library path or function list.
  #[inline(always)]
  pub const fn kind(&self) -> &UsingKind<S, Span, A> {
    &self.kind
  }

  /// Returns the target type or wildcard `*`.
  #[inline(always)]
  pub const fn target(&self) -> &UsingTarget<S, Span, A> {
    &self.target
  }

  /// Returns the span of the trailing `global` keyword if present.
  #[inline(always)]
  pub const fn global(&self) -> Option<&Span> {
    self.global.as_ref()
  }

  /// Returns `true` if this directive has the `global` modifier.
  #[inline(always)]
  pub const fn is_global(&self) -> bool {
    self.global.is_some()
  }
}

// ── Structs, enums, events, errors ──────────────────────────────────────────────────────────────

/// A single member field inside a `struct` definition (`uint256 amount;`).
pub struct StructMember<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) ty: TypeName<S, Span, A>,
  pub(crate) name: Identifier<S, Span>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for StructMember<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> StructMember<S, Span, A> {
  /// Creates a new struct member.
  #[inline(always)]
  pub const fn new(span: Span, ty: TypeName<S, Span, A>, name: Identifier<S, Span>) -> Self {
    Self { span, ty, name }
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

  /// Returns the member's type.
  #[inline(always)]
  pub const fn ty(&self) -> &TypeName<S, Span, A> {
    &self.ty
  }

  /// Returns the member's name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }
}

/// A `struct Name { ... }` definition.
pub struct StructDefinition<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: Identifier<S, Span>,
  pub(crate) members: Vec<StructMember<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for StructDefinition<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> StructDefinition<S, Span, A> {
  /// Creates a new struct definition.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: Identifier<S, Span>,
    members: Vec<StructMember<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      name,
      members,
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

  /// Returns the struct name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the struct members.
  #[inline(always)]
  pub fn members(&self) -> &[StructMember<S, Span, A>] {
    &self.members
  }
}

/// An `enum Name { A, B, ... }` definition.
pub struct EnumDefinition<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: Identifier<S, Span>,
  pub(crate) variants: Vec<Identifier<S, Span>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for EnumDefinition<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> EnumDefinition<S, Span, A> {
  /// Creates a new enum definition.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: Identifier<S, Span>,
    variants: Vec<Identifier<S, Span>, A>,
  ) -> Self {
    Self {
      span,
      name,
      variants,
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

  /// Returns the enum name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the enum variant names.
  #[inline(always)]
  pub fn variants(&self) -> &[Identifier<S, Span>] {
    &self.variants
  }
}

/// A single parameter inside an `event` definition (`address indexed from`).
pub struct EventParameter<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) ty: TypeName<S, Span, A>,
  pub(crate) indexed: Option<Span>,
  pub(crate) name: Option<Identifier<S, Span>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for EventParameter<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> EventParameter<S, Span, A> {
  /// Creates a new event parameter.
  #[inline(always)]
  pub const fn new(
    span: Span,
    ty: TypeName<S, Span, A>,
    indexed: Option<Span>,
    name: Option<Identifier<S, Span>>,
  ) -> Self {
    Self {
      span,
      ty,
      indexed,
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

  /// Returns the span of the `indexed` keyword if present.
  #[inline(always)]
  pub const fn indexed(&self) -> Option<&Span> {
    self.indexed.as_ref()
  }

  /// Returns `true` if this parameter is `indexed`.
  #[inline(always)]
  pub const fn is_indexed(&self) -> bool {
    self.indexed.is_some()
  }

  /// Returns the optional parameter name.
  #[inline(always)]
  pub const fn name(&self) -> Option<&Identifier<S, Span>> {
    self.name.as_ref()
  }
}

/// An `event Name(...) [anonymous];` definition.
pub struct EventDefinition<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: Identifier<S, Span>,
  pub(crate) parameters: Vec<EventParameter<S, Span, A>, A>,
  pub(crate) anonymous: Option<Span>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for EventDefinition<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> EventDefinition<S, Span, A> {
  /// Creates a new event definition.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: Identifier<S, Span>,
    parameters: Vec<EventParameter<S, Span, A>, A>,
    anonymous: Option<Span>,
  ) -> Self {
    Self {
      span,
      name,
      parameters,
      anonymous,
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

  /// Returns the event name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the event parameters.
  #[inline(always)]
  pub fn parameters(&self) -> &[EventParameter<S, Span, A>] {
    &self.parameters
  }

  /// Returns the span of the `anonymous` keyword if present.
  #[inline(always)]
  pub const fn anonymous(&self) -> Option<&Span> {
    self.anonymous.as_ref()
  }

  /// Returns `true` if this event is `anonymous`.
  #[inline(always)]
  pub const fn is_anonymous(&self) -> bool {
    self.anonymous.is_some()
  }
}

/// A single parameter inside a custom `error` definition (`uint256 balance`).
pub struct ErrorParameter<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) ty: TypeName<S, Span, A>,
  pub(crate) name: Option<Identifier<S, Span>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ErrorParameter<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ErrorParameter<S, Span, A> {
  /// Creates a new error parameter.
  #[inline(always)]
  pub const fn new(
    span: Span,
    ty: TypeName<S, Span, A>,
    name: Option<Identifier<S, Span>>,
  ) -> Self {
    Self { span, ty, name }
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

  /// Returns the optional parameter name.
  #[inline(always)]
  pub const fn name(&self) -> Option<&Identifier<S, Span>> {
    self.name.as_ref()
  }
}

/// A custom `error Name(...);` definition.
pub struct ErrorDefinition<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: Identifier<S, Span>,
  pub(crate) parameters: Vec<ErrorParameter<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ErrorDefinition<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ErrorDefinition<S, Span, A> {
  /// Creates a new custom error definition.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: Identifier<S, Span>,
    parameters: Vec<ErrorParameter<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      name,
      parameters,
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

  /// Returns the custom error name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the custom error parameters.
  #[inline(always)]
  pub fn parameters(&self) -> &[ErrorParameter<S, Span, A>] {
    &self.parameters
  }
}

// ── Overrides, modifiers, state variables, functions ────────────────────────────────────────────

/// An `override` or `override(Base1, Base2)` specifier.
pub struct OverrideSpecifier<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) overrides: Vec<IdentifierPath<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for OverrideSpecifier<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> OverrideSpecifier<S, Span, A> {
  /// Creates a new `override` specifier.
  #[inline(always)]
  pub const fn new(span: Span, overrides: Vec<IdentifierPath<S, Span, A>, A>) -> Self {
    Self { span, overrides }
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

  /// Returns the overridden contract paths (empty for bare `override`).
  #[inline(always)]
  pub fn overrides(&self) -> &[IdentifierPath<S, Span, A>] {
    &self.overrides
  }
}

/// A modifier or base-constructor invocation in a function/constructor header (`onlyOwner`, `Base(1)`).
pub struct ModifierInvocation<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) path: IdentifierPath<S, Span, A>,
  pub(crate) arguments: Option<CallArguments<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ModifierInvocation<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ModifierInvocation<S, Span, A> {
  /// Creates a new modifier invocation.
  #[inline(always)]
  pub const fn new(
    span: Span,
    path: IdentifierPath<S, Span, A>,
    arguments: Option<CallArguments<S, Span, A>>,
  ) -> Self {
    Self {
      span,
      path,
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

  /// Returns the modifier or base contract path.
  #[inline(always)]
  pub const fn path(&self) -> &IdentifierPath<S, Span, A> {
    &self.path
  }

  /// Returns the optional argument list.
  #[inline(always)]
  pub const fn arguments(&self) -> Option<&CallArguments<S, Span, A>> {
    self.arguments.as_ref()
  }
}

/// A contract state variable declaration or file-level constant declaration
/// (`uint256 public immutable override(A) x = 1;`, `uint256 transient slot;`).
pub struct StateVariableDeclaration<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) ty: TypeName<S, Span, A>,
  pub(crate) visibility: Option<Spanned<Visibility, Span>>,
  pub(crate) mutability: Option<Spanned<VariableMutability, Span>>,
  pub(crate) location: Option<Spanned<DataLocation, Span>>,
  pub(crate) override_spec: Option<OverrideSpecifier<S, Span, A>>,
  pub(crate) name: Identifier<S, Span>,
  pub(crate) initializer: Option<Expression<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for StateVariableDeclaration<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> StateVariableDeclaration<S, Span, A> {
  /// Creates a new state/file-level variable declaration.
  #[inline(always)]
  #[allow(clippy::too_many_arguments)] // AST node constructor mirroring Solidity state variable syntax.
  pub const fn new(
    span: Span,
    ty: TypeName<S, Span, A>,
    visibility: Option<Spanned<Visibility, Span>>,
    mutability: Option<Spanned<VariableMutability, Span>>,
    location: Option<Spanned<DataLocation, Span>>,
    override_spec: Option<OverrideSpecifier<S, Span, A>>,
    name: Identifier<S, Span>,
    initializer: Option<Expression<S, Span, A>>,
  ) -> Self {
    Self {
      span,
      ty,
      visibility,
      mutability,
      location,
      override_spec,
      name,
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

  /// Returns the variable type.
  #[inline(always)]
  pub const fn ty(&self) -> &TypeName<S, Span, A> {
    &self.ty
  }

  /// Returns the optional visibility specifier (`public`, `private`, `internal`).
  #[inline(always)]
  pub const fn visibility(&self) -> Option<&Spanned<Visibility, Span>> {
    self.visibility.as_ref()
  }

  /// Returns the optional mutability specifier (`constant` or `immutable`).
  #[inline(always)]
  pub const fn mutability(&self) -> Option<&Spanned<VariableMutability, Span>> {
    self.mutability.as_ref()
  }

  /// Returns the optional storage location specifier (`transient`).
  #[inline(always)]
  pub const fn location(&self) -> Option<&Spanned<DataLocation, Span>> {
    self.location.as_ref()
  }

  /// Returns the optional `override` specifier.
  #[inline(always)]
  pub const fn override_spec(&self) -> Option<&OverrideSpecifier<S, Span, A>> {
    self.override_spec.as_ref()
  }

  /// Returns the variable name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the optional initializer expression.
  #[inline(always)]
  pub const fn initializer(&self) -> Option<&Expression<S, Span, A>> {
    self.initializer.as_ref()
  }
}

/// A `modifier` definition (`modifier onlyOwner() virtual override { _; }`).
pub struct ModifierDefinition<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) name: Identifier<S, Span>,
  pub(crate) parameters: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
  pub(crate) virtual_kw: Option<Span>,
  pub(crate) override_spec: Option<OverrideSpecifier<S, Span, A>>,
  pub(crate) body: Option<Block<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ModifierDefinition<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ModifierDefinition<S, Span, A> {
  /// Creates a new modifier definition.
  #[inline(always)]
  pub const fn new(
    span: Span,
    name: Identifier<S, Span>,
    parameters: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
    virtual_kw: Option<Span>,
    override_spec: Option<OverrideSpecifier<S, Span, A>>,
    body: Option<Block<S, Span, A>>,
  ) -> Self {
    Self {
      span,
      name,
      parameters,
      virtual_kw,
      override_spec,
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

  /// Returns the modifier name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the optional parameter list (`None` for `modifier m { _; }`).
  #[inline(always)]
  pub fn parameters(&self) -> Option<&[ParameterDeclaration<S, Span, A>]> {
    self.parameters.as_deref()
  }

  /// Returns the span of the `virtual` keyword if present.
  #[inline(always)]
  pub const fn virtual_kw(&self) -> Option<&Span> {
    self.virtual_kw.as_ref()
  }

  /// Returns `true` if marked `virtual`.
  #[inline(always)]
  pub const fn is_virtual(&self) -> bool {
    self.virtual_kw.is_some()
  }

  /// Returns the optional `override` specifier.
  #[inline(always)]
  pub const fn override_spec(&self) -> Option<&OverrideSpecifier<S, Span, A>> {
    self.override_spec.as_ref()
  }

  /// Returns the optional modifier body block (`None` for `;`).
  #[inline(always)]
  pub const fn body(&self) -> Option<&Block<S, Span, A>> {
    self.body.as_ref()
  }
}

/// A `function`, `constructor`, `fallback`, or `receive` definition.
pub struct FunctionDefinition<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) kind: FunctionKind,
  pub(crate) name: Option<Identifier<S, Span>>,
  pub(crate) parameters: Vec<ParameterDeclaration<S, Span, A>, A>,
  pub(crate) visibility: Option<Spanned<Visibility, Span>>,
  pub(crate) mutability: Option<Spanned<StateMutability, Span>>,
  pub(crate) virtual_kw: Option<Span>,
  pub(crate) override_spec: Option<OverrideSpecifier<S, Span, A>>,
  pub(crate) modifiers: Vec<ModifierInvocation<S, Span, A>, A>,
  pub(crate) returns: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
  pub(crate) body: Option<Block<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for FunctionDefinition<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> FunctionDefinition<S, Span, A> {
  /// Creates a new function, constructor, fallback, or receive definition.
  #[inline(always)]
  #[allow(clippy::too_many_arguments)] // AST node constructor mirroring Solidity function syntax.
  pub const fn new(
    span: Span,
    kind: FunctionKind,
    name: Option<Identifier<S, Span>>,
    parameters: Vec<ParameterDeclaration<S, Span, A>, A>,
    visibility: Option<Spanned<Visibility, Span>>,
    mutability: Option<Spanned<StateMutability, Span>>,
    virtual_kw: Option<Span>,
    override_spec: Option<OverrideSpecifier<S, Span, A>>,
    modifiers: Vec<ModifierInvocation<S, Span, A>, A>,
    returns: Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
    body: Option<Block<S, Span, A>>,
  ) -> Self {
    Self {
      span,
      kind,
      name,
      parameters,
      visibility,
      mutability,
      virtual_kw,
      override_spec,
      modifiers,
      returns,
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

  /// Returns whether this is a `function`, `constructor`, `fallback`, or `receive`.
  #[inline(always)]
  pub const fn kind(&self) -> FunctionKind {
    self.kind
  }

  /// Returns the optional function name (`None` for `constructor`, `fallback`, `receive`, or
  /// unnamed legacy `function()`).
  #[inline(always)]
  pub const fn name(&self) -> Option<&Identifier<S, Span>> {
    self.name.as_ref()
  }

  /// Returns the parameter declarations.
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

  /// Returns the span of the `virtual` keyword if present.
  #[inline(always)]
  pub const fn virtual_kw(&self) -> Option<&Span> {
    self.virtual_kw.as_ref()
  }

  /// Returns `true` if marked `virtual`.
  #[inline(always)]
  pub const fn is_virtual(&self) -> bool {
    self.virtual_kw.is_some()
  }

  /// Returns the optional `override` specifier.
  #[inline(always)]
  pub const fn override_spec(&self) -> Option<&OverrideSpecifier<S, Span, A>> {
    self.override_spec.as_ref()
  }

  /// Returns the modifier and base-constructor invocations.
  #[inline(always)]
  pub fn modifiers(&self) -> &[ModifierInvocation<S, Span, A>] {
    &self.modifiers
  }

  /// Returns the optional `returns (...)` parameter list.
  #[inline(always)]
  pub fn returns(&self) -> Option<&[ParameterDeclaration<S, Span, A>]> {
    self.returns.as_deref()
  }

  /// Returns the optional function body block (`None` for `;`).
  #[inline(always)]
  pub const fn body(&self) -> Option<&Block<S, Span, A>> {
    self.body.as_ref()
  }
}

// ── Contracts & source units ────────────────────────────────────────────────────────────────────

/// A single base-contract specifier in `contract C is Base(1), Other { ... }`.
pub struct InheritanceSpecifier<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) base: IdentifierPath<S, Span, A>,
  pub(crate) arguments: Option<CallArguments<S, Span, A>>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for InheritanceSpecifier<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> InheritanceSpecifier<S, Span, A> {
  /// Creates a new inheritance specifier.
  #[inline(always)]
  pub const fn new(
    span: Span,
    base: IdentifierPath<S, Span, A>,
    arguments: Option<CallArguments<S, Span, A>>,
  ) -> Self {
    Self {
      span,
      base,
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

  /// Returns the base contract path.
  #[inline(always)]
  pub const fn base(&self) -> &IdentifierPath<S, Span, A> {
    &self.base
  }

  /// Returns the optional constructor arguments.
  #[inline(always)]
  pub const fn arguments(&self) -> Option<&CallArguments<S, Span, A>> {
    self.arguments.as_ref()
  }
}

/// An item declared inside a `contract`, `interface`, or `library` body.
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum ContractItem<S, Span = SimpleSpan, A: Allocator = Global> {
  /// `using ... for ...;` directive.
  Using(UsingDirective<S, Span, A>),
  /// `struct` definition.
  Struct(StructDefinition<S, Span, A>),
  /// `enum` definition.
  Enum(EnumDefinition<S, Span, A>),
  /// `type X is Y;` user-defined value type.
  UserDefinedValueType(UserDefinedValueTypeDefinition<S, Span>),
  /// `event` definition.
  Event(EventDefinition<S, Span, A>),
  /// Custom `error` definition.
  Error(ErrorDefinition<S, Span, A>),
  /// `modifier` definition.
  Modifier(ModifierDefinition<S, Span, A>),
  /// `function`, `constructor`, `fallback`, or `receive` definition.
  Function(FunctionDefinition<S, Span, A>),
  /// State variable declaration.
  StateVariable(StateVariableDeclaration<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for ContractItem<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Using(u) => u.as_span(),
      Self::Struct(s) => s.as_span(),
      Self::Enum(e) => e.as_span(),
      Self::UserDefinedValueType(t) => t.as_span(),
      Self::Event(e) => e.as_span(),
      Self::Error(e) => e.as_span(),
      Self::Modifier(m) => m.as_span(),
      Self::Function(f) => f.as_span(),
      Self::StateVariable(v) => v.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> ContractItem<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Using(u) => u.span,
      Self::Struct(s) => s.span,
      Self::Enum(e) => e.span,
      Self::UserDefinedValueType(t) => t.span(),
      Self::Event(e) => e.span,
      Self::Error(e) => e.span,
      Self::Modifier(m) => m.span,
      Self::Function(f) => f.span,
      Self::StateVariable(v) => v.span,
    }
  }
}

/// A `[abstract] contract`, `interface`, or `library` definition.
pub struct ContractDefinition<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) abstract_kw: Option<Span>,
  pub(crate) kind: ContractKind,
  pub(crate) name: Identifier<S, Span>,
  pub(crate) bases: Vec<InheritanceSpecifier<S, Span, A>, A>,
  pub(crate) storage_layout: Option<Expression<S, Span, A>>,
  pub(crate) items: Vec<ContractItem<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for ContractDefinition<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> ContractDefinition<S, Span, A> {
  /// Creates a new contract, interface, or library definition.
  #[inline(always)]
  pub const fn new(
    span: Span,
    abstract_kw: Option<Span>,
    kind: ContractKind,
    name: Identifier<S, Span>,
    bases: Vec<InheritanceSpecifier<S, Span, A>, A>,
    storage_layout: Option<Expression<S, Span, A>>,
    items: Vec<ContractItem<S, Span, A>, A>,
  ) -> Self {
    Self {
      span,
      abstract_kw,
      kind,
      name,
      bases,
      storage_layout,
      items,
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

  /// Returns the span of the `abstract` keyword if present.
  #[inline(always)]
  pub const fn abstract_kw(&self) -> Option<&Span> {
    self.abstract_kw.as_ref()
  }

  /// Returns `true` if declared `abstract contract`.
  #[inline(always)]
  pub const fn is_abstract(&self) -> bool {
    self.abstract_kw.is_some()
  }

  /// Returns the contract kind (`contract`, `interface`, or `library`).
  #[inline(always)]
  pub const fn kind(&self) -> ContractKind {
    self.kind
  }

  /// Returns the contract name.
  #[inline(always)]
  pub const fn name(&self) -> &Identifier<S, Span> {
    &self.name
  }

  /// Returns the base-contract inheritance specifiers.
  #[inline(always)]
  pub fn bases(&self) -> &[InheritanceSpecifier<S, Span, A>] {
    &self.bases
  }

  /// Returns the optional custom storage layout base expression (`layout at <expr>`).
  #[inline(always)]
  pub const fn storage_layout(&self) -> Option<&Expression<S, Span, A>> {
    self.storage_layout.as_ref()
  }

  /// Returns the items declared inside the contract body.
  #[inline(always)]
  pub fn items(&self) -> &[ContractItem<S, Span, A>] {
    &self.items
  }
}

/// A top-level item inside a Solidity [`SourceUnit`].
#[derive(From, IsVariant, Unwrap, TryUnwrap)]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
#[non_exhaustive]
pub enum SourceUnitItem<S, Span = SimpleSpan, A: Allocator = Global> {
  /// `pragma ...;` directive.
  Pragma(PragmaDirective<S, Span>),
  /// `import ...;` directive.
  Import(ImportDirective<S, Span, A>),
  /// File-level `using ... for ...;` directive.
  Using(UsingDirective<S, Span, A>),
  /// `[abstract] contract`, `interface`, or `library` definition.
  Contract(ContractDefinition<S, Span, A>),
  /// File-level free `function` definition.
  Function(FunctionDefinition<S, Span, A>),
  /// File-level `struct` definition.
  Struct(StructDefinition<S, Span, A>),
  /// File-level `enum` definition.
  Enum(EnumDefinition<S, Span, A>),
  /// File-level `type X is Y;` definition.
  UserDefinedValueType(UserDefinedValueTypeDefinition<S, Span>),
  /// File-level `event` definition.
  Event(EventDefinition<S, Span, A>),
  /// File-level custom `error` definition.
  Error(ErrorDefinition<S, Span, A>),
  /// File-level constant variable declaration.
  ConstantVariable(StateVariableDeclaration<S, Span, A>),
}

impl<S, Span, A: Allocator> AsSpan<Span> for SourceUnitItem<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    match self {
      Self::Pragma(p) => p.as_span(),
      Self::Import(i) => i.as_span(),
      Self::Using(u) => u.as_span(),
      Self::Contract(c) => c.as_span(),
      Self::Function(f) => f.as_span(),
      Self::Struct(s) => s.as_span(),
      Self::Enum(e) => e.as_span(),
      Self::UserDefinedValueType(t) => t.as_span(),
      Self::Event(e) => e.as_span(),
      Self::Error(e) => e.as_span(),
      Self::ConstantVariable(v) => v.as_span(),
    }
  }
}

impl<S, Span, A: Allocator> SourceUnitItem<S, Span, A> {
  /// Returns a copy of the span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    match self {
      Self::Pragma(p) => p.span(),
      Self::Import(i) => i.span,
      Self::Using(u) => u.span,
      Self::Contract(c) => c.span,
      Self::Function(f) => f.span,
      Self::Struct(s) => s.span,
      Self::Enum(e) => e.span,
      Self::UserDefinedValueType(t) => t.span(),
      Self::Event(e) => e.span,
      Self::Error(e) => e.span,
      Self::ConstantVariable(v) => v.span,
    }
  }
}

/// A parsed Solidity source unit (one `.sol` file).
pub struct SourceUnit<S, Span = SimpleSpan, A: Allocator = Global> {
  pub(crate) span: Span,
  pub(crate) items: Vec<SourceUnitItem<S, Span, A>, A>,
}

impl<S, Span, A: Allocator> AsSpan<Span> for SourceUnit<S, Span, A> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span, A: Allocator> SourceUnit<S, Span, A> {
  /// Creates a new source unit.
  #[inline(always)]
  pub const fn new(span: Span, items: Vec<SourceUnitItem<S, Span, A>, A>) -> Self {
    Self { span, items }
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

  /// Returns the top-level items in this source unit.
  #[inline(always)]
  pub fn items(&self) -> &[SourceUnitItem<S, Span, A>] {
    &self.items
  }
}
