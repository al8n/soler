//! Cross-allocator `PartialEq`, `Eq`, `Display`, and `Debug` implementations for top-level and
//! contract-body Solidity AST items.
//!
//! All nested [`Block`](super::Block), [`Expression`](super::Expression), and
//! [`TypeName`](super::TypeName) children delegate to the iterative implementations in `ops.rs`.

use core::{alloc::Allocator, fmt};

use super::items::{
  ContractDefinition, ContractItem, EnumDefinition, ErrorDefinition, ErrorParameter,
  EventDefinition, EventParameter, FunctionDefinition, ImportAliases, ImportDirective, ImportKind,
  InheritanceSpecifier, ModifierDefinition, ModifierInvocation, OverrideSpecifier, SourceUnit,
  SourceUnitItem, StateVariableDeclaration, StructDefinition, StructMember, UsingDirective,
  UsingFunction, UsingKind, UsingTarget,
};
use super::leaves::FunctionKind;

#[inline]
fn eq_slice<T, U>(a: &[T], b: &[U]) -> bool
where
  T: PartialEq<U>,
{
  a.len() == b.len() && a.iter().zip(b.iter()).all(|(x, y)| x == y)
}

#[inline]
fn eq_opt<T, U>(a: Option<&T>, b: Option<&U>) -> bool
where
  T: PartialEq<U>,
{
  match (a, b) {
    (Some(x), Some(y)) => x == y,
    (None, None) => true,
    _ => false,
  }
}

#[inline]
fn eq_opt_slice<T, U>(a: Option<&[T]>, b: Option<&[U]>) -> bool
where
  T: PartialEq<U>,
{
  match (a, b) {
    (Some(x), Some(y)) => eq_slice(x, y),
    (None, None) => true,
    _ => false,
  }
}

// ── Imports ─────────────────────────────────────────────────────────────────────────────────────

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<ImportAliases<S, Span, B>>
  for ImportAliases<S, Span, A>
{
  fn eq(&self, other: &ImportAliases<S, Span, B>) -> bool {
    self.span == other.span && self.path == other.path && eq_slice(&self.aliases, &other.aliases)
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ImportAliases<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ImportAliases<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ImportAliases")
      .field("span", &self.span)
      .field("aliases", &self.aliases.as_slice())
      .field("path", &self.path)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ImportAliases<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("{")?;
    for (i, a) in self.aliases.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(a, f)?;
    }
    write!(f, "}} from {}", self.path.data().source_ref())
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<ImportKind<S, Span, B>>
  for ImportKind<S, Span, A>
{
  fn eq(&self, other: &ImportKind<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Path(a), ImportKind::Path(b)) => a == b,
      (Self::Wildcard(a), ImportKind::Wildcard(b)) => a == b,
      (Self::Aliases(a), ImportKind::Aliases(b)) => a == b,
      _ => false,
    }
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ImportKind<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ImportKind<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Path(p) => f.debug_tuple("Path").field(p).finish(),
      Self::Wildcard(w) => f.debug_tuple("Wildcard").field(w).finish(),
      Self::Aliases(a) => f.debug_tuple("Aliases").field(a).finish(),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ImportKind<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Path(p) => fmt::Display::fmt(p, f),
      Self::Wildcard(w) => fmt::Display::fmt(w, f),
      Self::Aliases(a) => fmt::Display::fmt(a, f),
    }
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<ImportDirective<S, Span, B>> for ImportDirective<S, Span, A>
{
  fn eq(&self, other: &ImportDirective<S, Span, B>) -> bool {
    self.span == other.span && self.kind == other.kind
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ImportDirective<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ImportDirective<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ImportDirective")
      .field("span", &self.span)
      .field("kind", &self.kind)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ImportDirective<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "import {};", self.kind)
  }
}

// ── `using` directives ──────────────────────────────────────────────────────────────────────────

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<UsingFunction<S, Span, B>>
  for UsingFunction<S, Span, A>
{
  fn eq(&self, other: &UsingFunction<S, Span, B>) -> bool {
    self.span == other.span && self.path == other.path && self.operator == other.operator
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for UsingFunction<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for UsingFunction<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("UsingFunction")
      .field("span", &self.span)
      .field("path", &self.path)
      .field("operator", &self.operator)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for UsingFunction<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.path, f)?;
    if let Some(op) = &self.operator {
      write!(f, " as {}", op.data())?;
    }
    Ok(())
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<UsingKind<S, Span, B>>
  for UsingKind<S, Span, A>
{
  fn eq(&self, other: &UsingKind<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Library(a), UsingKind::Library(b)) => a == b,
      (Self::Functions(a), UsingKind::Functions(b)) => eq_slice(a, b),
      _ => false,
    }
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for UsingKind<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for UsingKind<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Library(p) => f.debug_tuple("Library").field(p).finish(),
      Self::Functions(fns) => f.debug_tuple("Functions").field(&fns.as_slice()).finish(),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for UsingKind<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Library(p) => fmt::Display::fmt(p, f),
      Self::Functions(fns) => {
        f.write_str("{")?;
        for (i, func) in fns.iter().enumerate() {
          if i > 0 {
            f.write_str(", ")?;
          }
          fmt::Display::fmt(func, f)?;
        }
        f.write_str("}")
      }
    }
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<UsingTarget<S, Span, B>>
  for UsingTarget<S, Span, A>
{
  fn eq(&self, other: &UsingTarget<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Wildcard(a), UsingTarget::Wildcard(b)) => a == b,
      (Self::Type(a), UsingTarget::Type(b)) => a == b,
      _ => false,
    }
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for UsingTarget<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for UsingTarget<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Wildcard(sp) => f.debug_tuple("Wildcard").field(sp).finish(),
      Self::Type(ty) => f.debug_tuple("Type").field(ty).finish(),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for UsingTarget<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Wildcard(_) => f.write_str("*"),
      Self::Type(ty) => fmt::Display::fmt(ty, f),
    }
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<UsingDirective<S, Span, B>> for UsingDirective<S, Span, A>
{
  fn eq(&self, other: &UsingDirective<S, Span, B>) -> bool {
    self.span == other.span
      && self.kind == other.kind
      && self.target == other.target
      && self.global == other.global
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for UsingDirective<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for UsingDirective<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("UsingDirective")
      .field("span", &self.span)
      .field("kind", &self.kind)
      .field("target", &self.target)
      .field("global", &self.global)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for UsingDirective<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "using {} for {}", self.kind, self.target)?;
    if self.global.is_some() {
      f.write_str(" global")?;
    }
    f.write_str(";")
  }
}

// ── Structs, enums, events, errors ──────────────────────────────────────────────────────────────

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<StructMember<S, Span, B>>
  for StructMember<S, Span, A>
{
  fn eq(&self, other: &StructMember<S, Span, B>) -> bool {
    self.span == other.span && self.ty == other.ty && self.name == other.name
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for StructMember<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for StructMember<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("StructMember")
      .field("span", &self.span)
      .field("ty", &self.ty)
      .field("name", &self.name)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for StructMember<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "{} {};", self.ty, self.name)
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<StructDefinition<S, Span, B>> for StructDefinition<S, Span, A>
{
  fn eq(&self, other: &StructDefinition<S, Span, B>) -> bool {
    self.span == other.span && self.name == other.name && eq_slice(&self.members, &other.members)
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for StructDefinition<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for StructDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("StructDefinition")
      .field("span", &self.span)
      .field("name", &self.name)
      .field("members", &self.members.as_slice())
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for StructDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "struct {} {{", self.name)?;
    for (i, m) in self.members.iter().enumerate() {
      if i > 0 {
        f.write_str(" ")?;
      }
      fmt::Display::fmt(m, f)?;
    }
    f.write_str("}")
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<EnumDefinition<S, Span, B>> for EnumDefinition<S, Span, A>
{
  fn eq(&self, other: &EnumDefinition<S, Span, B>) -> bool {
    self.span == other.span && self.name == other.name && eq_slice(&self.variants, &other.variants)
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for EnumDefinition<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for EnumDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("EnumDefinition")
      .field("span", &self.span)
      .field("name", &self.name)
      .field("variants", &self.variants.as_slice())
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for EnumDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "enum {} {{", self.name)?;
    for (i, v) in self.variants.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(v, f)?;
    }
    f.write_str("}")
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<EventParameter<S, Span, B>> for EventParameter<S, Span, A>
{
  fn eq(&self, other: &EventParameter<S, Span, B>) -> bool {
    self.span == other.span
      && self.ty == other.ty
      && self.indexed == other.indexed
      && self.name == other.name
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for EventParameter<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for EventParameter<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("EventParameter")
      .field("span", &self.span)
      .field("ty", &self.ty)
      .field("indexed", &self.indexed)
      .field("name", &self.name)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for EventParameter<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.ty, f)?;
    if self.indexed.is_some() {
      f.write_str(" indexed")?;
    }
    if let Some(name) = &self.name {
      write!(f, " {name}")?;
    }
    Ok(())
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<EventDefinition<S, Span, B>> for EventDefinition<S, Span, A>
{
  fn eq(&self, other: &EventDefinition<S, Span, B>) -> bool {
    self.span == other.span
      && self.name == other.name
      && eq_slice(&self.parameters, &other.parameters)
      && self.anonymous == other.anonymous
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for EventDefinition<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for EventDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("EventDefinition")
      .field("span", &self.span)
      .field("name", &self.name)
      .field("parameters", &self.parameters.as_slice())
      .field("anonymous", &self.anonymous)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for EventDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "event {}(", self.name)?;
    for (i, p) in self.parameters.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(p, f)?;
    }
    f.write_str(")")?;
    if self.anonymous.is_some() {
      f.write_str(" anonymous")?;
    }
    f.write_str(";")
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<ErrorParameter<S, Span, B>> for ErrorParameter<S, Span, A>
{
  fn eq(&self, other: &ErrorParameter<S, Span, B>) -> bool {
    self.span == other.span && self.ty == other.ty && self.name == other.name
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ErrorParameter<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ErrorParameter<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ErrorParameter")
      .field("span", &self.span)
      .field("ty", &self.ty)
      .field("name", &self.name)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ErrorParameter<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.ty, f)?;
    if let Some(name) = &self.name {
      write!(f, " {name}")?;
    }
    Ok(())
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<ErrorDefinition<S, Span, B>> for ErrorDefinition<S, Span, A>
{
  fn eq(&self, other: &ErrorDefinition<S, Span, B>) -> bool {
    self.span == other.span
      && self.name == other.name
      && eq_slice(&self.parameters, &other.parameters)
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ErrorDefinition<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ErrorDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ErrorDefinition")
      .field("span", &self.span)
      .field("name", &self.name)
      .field("parameters", &self.parameters.as_slice())
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ErrorDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "error {}(", self.name)?;
    for (i, p) in self.parameters.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(p, f)?;
    }
    f.write_str(");")
  }
}

// ── Overrides, modifiers, state variables, functions ────────────────────────────────────────────

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<OverrideSpecifier<S, Span, B>> for OverrideSpecifier<S, Span, A>
{
  fn eq(&self, other: &OverrideSpecifier<S, Span, B>) -> bool {
    self.span == other.span && eq_slice(&self.overrides, &other.overrides)
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for OverrideSpecifier<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for OverrideSpecifier<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("OverrideSpecifier")
      .field("span", &self.span)
      .field("overrides", &self.overrides.as_slice())
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for OverrideSpecifier<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("override")?;
    if !self.overrides.is_empty() {
      f.write_str("(")?;
      for (i, p) in self.overrides.iter().enumerate() {
        if i > 0 {
          f.write_str(", ")?;
        }
        fmt::Display::fmt(p, f)?;
      }
      f.write_str(")")?;
    }
    Ok(())
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<ModifierInvocation<S, Span, B>> for ModifierInvocation<S, Span, A>
{
  fn eq(&self, other: &ModifierInvocation<S, Span, B>) -> bool {
    self.span == other.span
      && self.path == other.path
      && eq_opt(self.arguments.as_ref(), other.arguments.as_ref())
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ModifierInvocation<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ModifierInvocation<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ModifierInvocation")
      .field("span", &self.span)
      .field("path", &self.path)
      .field("arguments", &self.arguments)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ModifierInvocation<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.path, f)?;
    if let Some(args) = &self.arguments {
      fmt::Display::fmt(args, f)?;
    }
    Ok(())
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<StateVariableDeclaration<S, Span, B>> for StateVariableDeclaration<S, Span, A>
{
  fn eq(&self, other: &StateVariableDeclaration<S, Span, B>) -> bool {
    self.span == other.span
      && self.ty == other.ty
      && self.visibility == other.visibility
      && self.mutability == other.mutability
      && self.location == other.location
      && eq_opt(self.override_spec.as_ref(), other.override_spec.as_ref())
      && self.name == other.name
      && eq_opt(self.initializer.as_ref(), other.initializer.as_ref())
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for StateVariableDeclaration<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for StateVariableDeclaration<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("StateVariableDeclaration")
      .field("span", &self.span)
      .field("ty", &self.ty)
      .field("visibility", &self.visibility)
      .field("mutability", &self.mutability)
      .field("location", &self.location)
      .field("override_spec", &self.override_spec)
      .field("name", &self.name)
      .field("initializer", &self.initializer)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for StateVariableDeclaration<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.ty, f)?;
    if let Some(vis) = &self.visibility {
      write!(f, " {}", vis.data())?;
    }
    if let Some(mutab) = &self.mutability {
      write!(f, " {}", mutab.data())?;
    }
    if let Some(loc) = &self.location {
      write!(f, " {}", loc.data())?;
    }
    if let Some(ov) = &self.override_spec {
      write!(f, " {ov}")?;
    }
    write!(f, " {}", self.name)?;
    if let Some(init) = &self.initializer {
      write!(f, " = {init}")?;
    }
    f.write_str(";")
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<ModifierDefinition<S, Span, B>> for ModifierDefinition<S, Span, A>
{
  fn eq(&self, other: &ModifierDefinition<S, Span, B>) -> bool {
    self.span == other.span
      && self.name == other.name
      && eq_opt_slice(self.parameters.as_deref(), other.parameters.as_deref())
      && self.virtual_kw == other.virtual_kw
      && eq_opt(self.override_spec.as_ref(), other.override_spec.as_ref())
      && eq_opt(self.body.as_ref(), other.body.as_ref())
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ModifierDefinition<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ModifierDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ModifierDefinition")
      .field("span", &self.span)
      .field("name", &self.name)
      .field("parameters", &self.parameters.as_deref())
      .field("virtual_kw", &self.virtual_kw)
      .field("override_spec", &self.override_spec)
      .field("body", &self.body)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ModifierDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "modifier {}", self.name)?;
    if let Some(params) = &self.parameters {
      f.write_str("(")?;
      for (i, p) in params.iter().enumerate() {
        if i > 0 {
          f.write_str(", ")?;
        }
        fmt::Display::fmt(p, f)?;
      }
      f.write_str(")")?;
    }
    if self.virtual_kw.is_some() {
      f.write_str(" virtual")?;
    }
    if let Some(ov) = &self.override_spec {
      write!(f, " {ov}")?;
    }
    match &self.body {
      Some(body) => write!(f, " {body}"),
      None => f.write_str(";"),
    }
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<FunctionDefinition<S, Span, B>> for FunctionDefinition<S, Span, A>
{
  fn eq(&self, other: &FunctionDefinition<S, Span, B>) -> bool {
    self.span == other.span
      && self.kind == other.kind
      && self.name == other.name
      && eq_slice(&self.parameters, &other.parameters)
      && self.visibility == other.visibility
      && self.mutability == other.mutability
      && self.virtual_kw == other.virtual_kw
      && eq_opt(self.override_spec.as_ref(), other.override_spec.as_ref())
      && eq_slice(&self.modifiers, &other.modifiers)
      && eq_opt_slice(self.returns.as_deref(), other.returns.as_deref())
      && eq_opt(self.body.as_ref(), other.body.as_ref())
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for FunctionDefinition<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for FunctionDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("FunctionDefinition")
      .field("span", &self.span)
      .field("kind", &self.kind)
      .field("name", &self.name)
      .field("parameters", &self.parameters.as_slice())
      .field("visibility", &self.visibility)
      .field("mutability", &self.mutability)
      .field("virtual_kw", &self.virtual_kw)
      .field("override_spec", &self.override_spec)
      .field("modifiers", &self.modifiers.as_slice())
      .field("returns", &self.returns.as_deref())
      .field("body", &self.body)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for FunctionDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.kind, f)?;
    if self.kind == FunctionKind::Function
      && let Some(name) = &self.name
    {
      write!(f, " {name}")?;
    }
    f.write_str("(")?;
    for (i, p) in self.parameters.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(p, f)?;
    }
    f.write_str(")")?;
    if let Some(vis) = &self.visibility {
      write!(f, " {}", vis.data())?;
    }
    if let Some(mutab) = &self.mutability {
      write!(f, " {}", mutab.data())?;
    }
    if self.virtual_kw.is_some() {
      f.write_str(" virtual")?;
    }
    if let Some(ov) = &self.override_spec {
      write!(f, " {ov}")?;
    }
    for m in &self.modifiers {
      write!(f, " {m}")?;
    }
    if let Some(rets) = &self.returns {
      f.write_str(" returns (")?;
      for (i, p) in rets.iter().enumerate() {
        if i > 0 {
          f.write_str(", ")?;
        }
        fmt::Display::fmt(p, f)?;
      }
      f.write_str(")")?;
    }
    match &self.body {
      Some(body) => write!(f, " {body}"),
      None => f.write_str(";"),
    }
  }
}

// ── Contracts & source units ────────────────────────────────────────────────────────────────────

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<InheritanceSpecifier<S, Span, B>> for InheritanceSpecifier<S, Span, A>
{
  fn eq(&self, other: &InheritanceSpecifier<S, Span, B>) -> bool {
    self.span == other.span
      && self.base == other.base
      && eq_opt(self.arguments.as_ref(), other.arguments.as_ref())
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for InheritanceSpecifier<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for InheritanceSpecifier<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("InheritanceSpecifier")
      .field("span", &self.span)
      .field("base", &self.base)
      .field("arguments", &self.arguments)
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for InheritanceSpecifier<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.base, f)?;
    if let Some(args) = &self.arguments {
      fmt::Display::fmt(args, f)?;
    }
    Ok(())
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<ContractItem<S, Span, B>>
  for ContractItem<S, Span, A>
{
  fn eq(&self, other: &ContractItem<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Using(a), ContractItem::Using(b)) => a == b,
      (Self::Struct(a), ContractItem::Struct(b)) => a == b,
      (Self::Enum(a), ContractItem::Enum(b)) => a == b,
      (Self::UserDefinedValueType(a), ContractItem::UserDefinedValueType(b)) => a == b,
      (Self::Event(a), ContractItem::Event(b)) => a == b,
      (Self::Error(a), ContractItem::Error(b)) => a == b,
      (Self::Modifier(a), ContractItem::Modifier(b)) => a == b,
      (Self::Function(a), ContractItem::Function(b)) => a == b,
      (Self::StateVariable(a), ContractItem::StateVariable(b)) => a == b,
      _ => false,
    }
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ContractItem<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ContractItem<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Using(u) => f.debug_tuple("Using").field(u).finish(),
      Self::Struct(s) => f.debug_tuple("Struct").field(s).finish(),
      Self::Enum(e) => f.debug_tuple("Enum").field(e).finish(),
      Self::UserDefinedValueType(t) => f.debug_tuple("UserDefinedValueType").field(t).finish(),
      Self::Event(e) => f.debug_tuple("Event").field(e).finish(),
      Self::Error(e) => f.debug_tuple("Error").field(e).finish(),
      Self::Modifier(m) => f.debug_tuple("Modifier").field(m).finish(),
      Self::Function(func) => f.debug_tuple("Function").field(func).finish(),
      Self::StateVariable(v) => f.debug_tuple("StateVariable").field(v).finish(),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ContractItem<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Using(u) => fmt::Display::fmt(u, f),
      Self::Struct(s) => fmt::Display::fmt(s, f),
      Self::Enum(e) => fmt::Display::fmt(e, f),
      Self::UserDefinedValueType(t) => fmt::Display::fmt(t, f),
      Self::Event(e) => fmt::Display::fmt(e, f),
      Self::Error(e) => fmt::Display::fmt(e, f),
      Self::Modifier(m) => fmt::Display::fmt(m, f),
      Self::Function(func) => fmt::Display::fmt(func, f),
      Self::StateVariable(v) => fmt::Display::fmt(v, f),
    }
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<ContractDefinition<S, Span, B>> for ContractDefinition<S, Span, A>
{
  fn eq(&self, other: &ContractDefinition<S, Span, B>) -> bool {
    self.span == other.span
      && self.abstract_kw == other.abstract_kw
      && self.kind == other.kind
      && self.name == other.name
      && eq_slice(&self.bases, &other.bases)
      && eq_opt(self.storage_layout.as_ref(), other.storage_layout.as_ref())
      && eq_slice(&self.items, &other.items)
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ContractDefinition<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ContractDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("ContractDefinition")
      .field("span", &self.span)
      .field("abstract_kw", &self.abstract_kw)
      .field("kind", &self.kind)
      .field("name", &self.name)
      .field("bases", &self.bases.as_slice())
      .field("storage_layout", &self.storage_layout)
      .field("items", &self.items.as_slice())
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ContractDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    if self.abstract_kw.is_some() {
      f.write_str("abstract ")?;
    }
    write!(f, "{} {}", self.kind, self.name)?;
    if !self.bases.is_empty() {
      f.write_str(" is ")?;
      for (i, base) in self.bases.iter().enumerate() {
        if i > 0 {
          f.write_str(", ")?;
        }
        fmt::Display::fmt(base, f)?;
      }
    }
    if let Some(layout) = &self.storage_layout {
      write!(f, " layout at {layout}")?;
    }
    f.write_str(" {")?;
    for (i, item) in self.items.iter().enumerate() {
      if i > 0 {
        f.write_str(" ")?;
      }
      fmt::Display::fmt(item, f)?;
    }
    f.write_str("}")
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<SourceUnitItem<S, Span, B>> for SourceUnitItem<S, Span, A>
{
  fn eq(&self, other: &SourceUnitItem<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Pragma(a), SourceUnitItem::Pragma(b)) => a == b,
      (Self::Import(a), SourceUnitItem::Import(b)) => a == b,
      (Self::Using(a), SourceUnitItem::Using(b)) => a == b,
      (Self::Contract(a), SourceUnitItem::Contract(b)) => a == b,
      (Self::Function(a), SourceUnitItem::Function(b)) => a == b,
      (Self::Struct(a), SourceUnitItem::Struct(b)) => a == b,
      (Self::Enum(a), SourceUnitItem::Enum(b)) => a == b,
      (Self::UserDefinedValueType(a), SourceUnitItem::UserDefinedValueType(b)) => a == b,
      (Self::Event(a), SourceUnitItem::Event(b)) => a == b,
      (Self::Error(a), SourceUnitItem::Error(b)) => a == b,
      (Self::ConstantVariable(a), SourceUnitItem::ConstantVariable(b)) => a == b,
      _ => false,
    }
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for SourceUnitItem<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for SourceUnitItem<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Pragma(p) => f.debug_tuple("Pragma").field(p).finish(),
      Self::Import(i) => f.debug_tuple("Import").field(i).finish(),
      Self::Using(u) => f.debug_tuple("Using").field(u).finish(),
      Self::Contract(c) => f.debug_tuple("Contract").field(c).finish(),
      Self::Function(func) => f.debug_tuple("Function").field(func).finish(),
      Self::Struct(s) => f.debug_tuple("Struct").field(s).finish(),
      Self::Enum(e) => f.debug_tuple("Enum").field(e).finish(),
      Self::UserDefinedValueType(t) => f.debug_tuple("UserDefinedValueType").field(t).finish(),
      Self::Event(e) => f.debug_tuple("Event").field(e).finish(),
      Self::Error(e) => f.debug_tuple("Error").field(e).finish(),
      Self::ConstantVariable(v) => f.debug_tuple("ConstantVariable").field(v).finish(),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for SourceUnitItem<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Pragma(p) => fmt::Display::fmt(p, f),
      Self::Import(i) => fmt::Display::fmt(i, f),
      Self::Using(u) => fmt::Display::fmt(u, f),
      Self::Contract(c) => fmt::Display::fmt(c, f),
      Self::Function(func) => fmt::Display::fmt(func, f),
      Self::Struct(s) => fmt::Display::fmt(s, f),
      Self::Enum(e) => fmt::Display::fmt(e, f),
      Self::UserDefinedValueType(t) => fmt::Display::fmt(t, f),
      Self::Event(e) => fmt::Display::fmt(e, f),
      Self::Error(e) => fmt::Display::fmt(e, f),
      Self::ConstantVariable(v) => fmt::Display::fmt(v, f),
    }
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<SourceUnit<S, Span, B>>
  for SourceUnit<S, Span, A>
{
  fn eq(&self, other: &SourceUnit<S, Span, B>) -> bool {
    self.span == other.span && eq_slice(&self.items, &other.items)
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for SourceUnit<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for SourceUnit<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("SourceUnit")
      .field("span", &self.span)
      .field("items", &self.items.as_slice())
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for SourceUnit<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    for (i, item) in self.items.iter().enumerate() {
      if i > 0 {
        f.write_str("\n")?;
      }
      fmt::Display::fmt(item, f)?;
    }
    Ok(())
  }
}
