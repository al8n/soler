//! Iterative (non-recursive) `Drop`, `PartialEq`, `Eq`, `Debug`, and `Display` for Yul AST trees.
//!
//! - **`Drop`** on [`Block`] and [`FunctionCall`] uses zero-allocation, O(1)-stack in-place
//!   rotation over the tree's own `Vec` buffers: it never allocates from either the global heap or
//!   the tree's allocator `A`, so unwinding a partial AST on `Halt::Memory` cannot fail or touch
//!   the global heap.
//! - **`PartialEq`, `Debug`, and `Display`** use an explicit stack backed by a 32-slot inline array
//!   before spilling to `Vec`, avoiding unbounded native recursion at arbitrary nesting depth.

use core::{
  alloc::Allocator,
  fmt,
  hash::{Hash, Hasher},
};
use std::vec::Vec;

use super::nodes::{
  Assignment, Block, Case, DefaultCase, Expression, ForStatement, FunctionCall, FunctionDefinition,
  FunctionDefinitionArguments, FunctionDefinitionReturnParameters, IfStatement,
  MultipleTargetsAssignment, MultipleVariablesDeclaration, Path, SingleTargetAssignment,
  SingleVariableDeclaration, Statement, SwitchCase, SwitchStatement, VariableDeclaration,
};

// ── Inline-first explicit stack (zero heap allocation up to depth 32, zero `unsafe`) ────────────

struct SmallStack<T, const N: usize = 32> {
  inline: [Option<T>; N],
  len: usize,
  spill: Vec<T>,
}

impl<T, const N: usize> SmallStack<T, N> {
  #[inline]
  fn new() -> Self {
    Self {
      inline: [const { None }; N],
      len: 0,
      spill: Vec::new(),
    }
  }

  #[inline]
  fn push(&mut self, item: T) {
    if self.spill.is_empty() && self.len < N {
      self.inline[self.len] = Some(item);
      self.len += 1;
    } else {
      self.spill.push(item);
    }
  }

  #[inline]
  fn pop(&mut self) -> Option<T> {
    if let Some(item) = self.spill.pop() {
      return Some(item);
    }
    if self.len > 0 {
      self.len -= 1;
      return self.inline[self.len].take();
    }
    None
  }
}

// ── Zero-allocation, O(1)-stack iterative `Drop` ────────────────────────────────────────────────

impl<S, Span, A: Allocator> Drop for FunctionCall<S, Span, A> {
  fn drop(&mut self) {
    let work = &mut self.arguments;
    while let Some(mut cur) = work.pop() {
      loop {
        match &mut cur {
          Expression::FunctionCall(call) if !call.arguments.is_empty() => {
            let grandchild = call.arguments.pop().unwrap();
            if call.arguments.is_empty() {
              drop(cur);
              cur = grandchild;
            } else if work.is_empty() {
              core::mem::swap(work, &mut call.arguments);
              drop(cur);
              cur = grandchild;
            } else {
              // `call.arguments` just popped `grandchild`, so `len < capacity` (guaranteed free
              // slot, zero allocation).
              core::mem::swap(work, &mut call.arguments);
              work.push(cur);
              let last = work.len() - 1;
              work.swap(0, last);
              cur = grandchild;
            }
          }
          _ => {
            drop(cur);
            break;
          }
        }
      }
    }
  }
}

fn next_non_empty_block<S, Span, A: Allocator>(
  stmt: &mut Statement<S, Span, A>,
) -> Option<&mut Vec<Statement<S, Span, A>, A>> {
  match stmt {
    Statement::Block(b) if !b.statements.is_empty() => Some(&mut b.statements),
    Statement::If(s) if !s.block.statements.is_empty() => Some(&mut s.block.statements),
    Statement::For(s) => {
      if !s.init.statements.is_empty() {
        Some(&mut s.init.statements)
      } else if !s.post.statements.is_empty() {
        Some(&mut s.post.statements)
      } else if !s.block.statements.is_empty() {
        Some(&mut s.block.statements)
      } else {
        None
      }
    }
    Statement::Switch(s) => {
      if let Some(def) = &mut s.default
        && !def.block.statements.is_empty()
      {
        return Some(&mut def.block.statements);
      }
      while s
        .cases
        .last()
        .is_some_and(|last| last.block.statements.is_empty())
      {
        s.cases.pop();
      }
      s.cases.last_mut().map(|last| &mut last.block.statements)
    }
    Statement::FunctionDefinition(s) if !s.block.statements.is_empty() => {
      Some(&mut s.block.statements)
    }
    _ => None,
  }
}

impl<S, Span, A: Allocator> Drop for Block<S, Span, A> {
  fn drop(&mut self) {
    let work = &mut self.statements;
    while let Some(mut cur) = work.pop() {
      loop {
        let single_block = matches!(
          cur,
          Statement::Block(_) | Statement::If(_) | Statement::FunctionDefinition(_)
        );
        let Some(child_vec) = next_non_empty_block(&mut cur) else {
          // All nested `Block`s inside `cur` are empty; any nested `Expression`s drop iteratively
          // via `FunctionCall::drop`.
          drop(cur);
          break;
        };
        let grandchild = child_vec.pop().unwrap();
        if single_block {
          if child_vec.is_empty() {
            drop(cur);
            cur = grandchild;
            continue;
          }
          if work.is_empty() {
            core::mem::swap(work, child_vec);
            drop(cur);
            cur = grandchild;
            continue;
          }
        }
        // `child_vec` just popped `grandchild`, so `len < capacity` (guaranteed free slot, zero
        // allocation).
        core::mem::swap(work, child_vec);
        work.push(cur);
        let last = work.len() - 1;
        work.swap(0, last);
        cur = grandchild;
      }
    }
  }
}

// ── Allocator-independent `PartialEq` / `Eq` / `Hash` / `Debug` for flat containers ────────────

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Path<S, Span, B>>
  for Path<S, Span, A>
{
  #[inline]
  fn eq(&self, other: &Path<S, Span, B>) -> bool {
    self.span == other.span && self.segments.as_slice() == other.segments.as_slice()
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Path<S, Span, A> {}

impl<S: Hash, Span: Hash, A: Allocator> Hash for Path<S, Span, A> {
  #[inline]
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.span.hash(state);
    self.segments.as_slice().hash(state);
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Path<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Path")
      .field("span", &self.span)
      .field("segments", &self.segments.as_slice())
      .finish()
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<FunctionDefinitionArguments<S, Span, B>> for FunctionDefinitionArguments<S, Span, A>
{
  #[inline]
  fn eq(&self, other: &FunctionDefinitionArguments<S, Span, B>) -> bool {
    self.span == other.span && self.arguments.as_slice() == other.arguments.as_slice()
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for FunctionDefinitionArguments<S, Span, A> {}

impl<S: Hash, Span: Hash, A: Allocator> Hash for FunctionDefinitionArguments<S, Span, A> {
  #[inline]
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.span.hash(state);
    self.arguments.as_slice().hash(state);
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for FunctionDefinitionArguments<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("FunctionDefinitionArguments")
      .field("span", &self.span)
      .field("arguments", &self.arguments.as_slice())
      .finish()
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<FunctionDefinitionReturnParameters<S, Span, B>>
  for FunctionDefinitionReturnParameters<S, Span, A>
{
  #[inline]
  fn eq(&self, other: &FunctionDefinitionReturnParameters<S, Span, B>) -> bool {
    self.span == other.span
      && self.return_parameters.as_slice() == other.return_parameters.as_slice()
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for FunctionDefinitionReturnParameters<S, Span, A> {}

impl<S: Hash, Span: Hash, A: Allocator> Hash for FunctionDefinitionReturnParameters<S, Span, A> {
  #[inline]
  fn hash<H: Hasher>(&self, state: &mut H) {
    self.span.hash(state);
    self.return_parameters.as_slice().hash(state);
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for FunctionDefinitionReturnParameters<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("FunctionDefinitionReturnParameters")
      .field("span", &self.span)
      .field("return_parameters", &self.return_parameters.as_slice())
      .finish()
  }
}

// ── Iterative `PartialEq` / `Eq` (cross-allocator) ──────────────────────────────────────────────

fn eq_exprs<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &Expression<S, Span, A>,
  b: &Expression<S, Span, B>,
) -> bool {
  let mut stack = SmallStack::<(&[Expression<S, Span, A>], &[Expression<S, Span, B>])>::new();
  stack.push((core::slice::from_ref(a), core::slice::from_ref(b)));
  while let Some((xs, ys)) = stack.pop() {
    if xs.len() != ys.len() {
      return false;
    }
    for (x, y) in xs.iter().zip(ys.iter()) {
      match (x, y) {
        (Expression::Path(p1), Expression::Path(p2)) => {
          if p1 != p2 {
            return false;
          }
        }
        (Expression::Literal(l1), Expression::Literal(l2)) => {
          if l1 != l2 {
            return false;
          }
        }
        (Expression::FunctionCall(c1), Expression::FunctionCall(c2)) => {
          if c1.span != c2.span || c1.name != c2.name || c1.arguments.len() != c2.arguments.len() {
            return false;
          }
          if !c1.arguments.is_empty() {
            stack.push((&c1.arguments, &c2.arguments));
          }
        }
        _ => return false,
      }
    }
  }
  true
}

fn eq_calls<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &FunctionCall<S, Span, A>,
  b: &FunctionCall<S, Span, B>,
) -> bool {
  if a.span != b.span || a.name != b.name || a.arguments.len() != b.arguments.len() {
    return false;
  }
  let mut stack = SmallStack::<(&[Expression<S, Span, A>], &[Expression<S, Span, B>])>::new();
  if !a.arguments.is_empty() {
    stack.push((&a.arguments, &b.arguments));
  }
  while let Some((xs, ys)) = stack.pop() {
    if xs.len() != ys.len() {
      return false;
    }
    for (x, y) in xs.iter().zip(ys.iter()) {
      match (x, y) {
        (Expression::Path(p1), Expression::Path(p2)) => {
          if p1 != p2 {
            return false;
          }
        }
        (Expression::Literal(l1), Expression::Literal(l2)) => {
          if l1 != l2 {
            return false;
          }
        }
        (Expression::FunctionCall(c1), Expression::FunctionCall(c2)) => {
          if c1.span != c2.span || c1.name != c2.name || c1.arguments.len() != c2.arguments.len() {
            return false;
          }
          if !c1.arguments.is_empty() {
            stack.push((&c1.arguments, &c2.arguments));
          }
        }
        _ => return false,
      }
    }
  }
  true
}

fn eq_opt_expr<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &Option<Expression<S, Span, A>>,
  b: &Option<Expression<S, Span, B>>,
) -> bool {
  match (a, b) {
    (None, None) => true,
    (Some(x), Some(y)) => eq_exprs(x, y),
    _ => false,
  }
}

fn eq_opt_call<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &Option<FunctionCall<S, Span, A>>,
  b: &Option<FunctionCall<S, Span, B>>,
) -> bool {
  match (a, b) {
    (None, None) => true,
    (Some(x), Some(y)) => eq_calls(x, y),
    _ => false,
  }
}

fn eq_blocks<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &Block<S, Span, A>,
  b: &Block<S, Span, B>,
) -> bool {
  if a.span != b.span || a.statements.len() != b.statements.len() {
    return false;
  }
  eq_stmt_slices(&a.statements, &b.statements)
}

fn eq_stmt_slices<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  first_a: &[Statement<S, Span, A>],
  first_b: &[Statement<S, Span, B>],
) -> bool {
  let mut stack = SmallStack::<(&[Statement<S, Span, A>], &[Statement<S, Span, B>])>::new();
  if !first_a.is_empty() || !first_b.is_empty() {
    stack.push((first_a, first_b));
  }
  while let Some((xs, ys)) = stack.pop() {
    if xs.len() != ys.len() {
      return false;
    }
    for (x, y) in xs.iter().zip(ys.iter()) {
      match (x, y) {
        (Statement::Leave(l1), Statement::Leave(l2)) => {
          if l1 != l2 {
            return false;
          }
        }
        (Statement::Break(b1), Statement::Break(b2)) => {
          if b1 != b2 {
            return false;
          }
        }
        (Statement::Continue(c1), Statement::Continue(c2)) => {
          if c1 != c2 {
            return false;
          }
        }
        (Statement::Block(b1), Statement::Block(b2)) => {
          if b1.span != b2.span || b1.statements.len() != b2.statements.len() {
            return false;
          }
          if !b1.statements.is_empty() {
            stack.push((&b1.statements, &b2.statements));
          }
        }
        (Statement::VariableDeclaration(v1), Statement::VariableDeclaration(v2)) => {
          if v1 != v2 {
            return false;
          }
        }
        (Statement::Assignment(a1), Statement::Assignment(a2)) => {
          if a1 != a2 {
            return false;
          }
        }
        (Statement::FunctionCall(c1), Statement::FunctionCall(c2)) => {
          if !eq_calls(c1, c2) {
            return false;
          }
        }
        (Statement::If(i1), Statement::If(i2)) => {
          if i1.span != i2.span
            || !eq_exprs(&i1.condition, &i2.condition)
            || i1.block.span != i2.block.span
            || i1.block.statements.len() != i2.block.statements.len()
          {
            return false;
          }
          if !i1.block.statements.is_empty() {
            stack.push((&i1.block.statements, &i2.block.statements));
          }
        }
        (Statement::For(f1), Statement::For(f2)) => {
          if f1.span != f2.span
            || !eq_exprs(&f1.condition, &f2.condition)
            || f1.init.span != f2.init.span
            || f1.init.statements.len() != f2.init.statements.len()
            || f1.post.span != f2.post.span
            || f1.post.statements.len() != f2.post.statements.len()
            || f1.block.span != f2.block.span
            || f1.block.statements.len() != f2.block.statements.len()
          {
            return false;
          }
          if !f1.block.statements.is_empty() {
            stack.push((&f1.block.statements, &f2.block.statements));
          }
          if !f1.post.statements.is_empty() {
            stack.push((&f1.post.statements, &f2.post.statements));
          }
          if !f1.init.statements.is_empty() {
            stack.push((&f1.init.statements, &f2.init.statements));
          }
        }
        (Statement::Switch(s1), Statement::Switch(s2)) => {
          if s1.span != s2.span
            || !eq_exprs(&s1.expression, &s2.expression)
            || s1.cases.len() != s2.cases.len()
          {
            return false;
          }
          match (&s1.default, &s2.default) {
            (None, None) => {}
            (Some(d1), Some(d2)) => {
              if d1.span != d2.span
                || d1.block.span != d2.block.span
                || d1.block.statements.len() != d2.block.statements.len()
              {
                return false;
              }
              if !d1.block.statements.is_empty() {
                stack.push((&d1.block.statements, &d2.block.statements));
              }
            }
            _ => return false,
          }
          for (c1, c2) in s1.cases.iter().zip(s2.cases.iter()) {
            if c1.span != c2.span
              || c1.literal != c2.literal
              || c1.block.span != c2.block.span
              || c1.block.statements.len() != c2.block.statements.len()
            {
              return false;
            }
            if !c1.block.statements.is_empty() {
              stack.push((&c1.block.statements, &c2.block.statements));
            }
          }
        }
        (Statement::FunctionDefinition(f1), Statement::FunctionDefinition(f2)) => {
          if f1.span != f2.span
            || f1.name != f2.name
            || f1.arguments != f2.arguments
            || !match (&f1.return_parameters, &f2.return_parameters) {
              (None, None) => true,
              (Some(r1), Some(r2)) => r1 == r2,
              _ => false,
            }
            || f1.block.span != f2.block.span
            || f1.block.statements.len() != f2.block.statements.len()
          {
            return false;
          }
          if !f1.block.statements.is_empty() {
            stack.push((&f1.block.statements, &f2.block.statements));
          }
        }
        _ => return false,
      }
    }
  }
  true
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<FunctionCall<S, Span, B>>
  for FunctionCall<S, Span, A>
{
  fn eq(&self, other: &FunctionCall<S, Span, B>) -> bool {
    eq_calls(self, other)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for FunctionCall<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Expression<S, Span, B>>
  for Expression<S, Span, A>
{
  fn eq(&self, other: &Expression<S, Span, B>) -> bool {
    eq_exprs(self, other)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Expression<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<SingleVariableDeclaration<S, Span, B>> for SingleVariableDeclaration<S, Span, A>
{
  fn eq(&self, other: &SingleVariableDeclaration<S, Span, B>) -> bool {
    self.span == other.span && self.name == other.name && eq_opt_expr(&self.value, &other.value)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for SingleVariableDeclaration<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<MultipleVariablesDeclaration<S, Span, B>> for MultipleVariablesDeclaration<S, Span, A>
{
  fn eq(&self, other: &MultipleVariablesDeclaration<S, Span, B>) -> bool {
    self.span == other.span
      && self.names.as_slice() == other.names.as_slice()
      && eq_opt_call(&self.value, &other.value)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for MultipleVariablesDeclaration<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<VariableDeclaration<S, Span, B>> for VariableDeclaration<S, Span, A>
{
  fn eq(&self, other: &VariableDeclaration<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Single(a), VariableDeclaration::Single(b)) => a == b,
      (Self::Multiple(a), VariableDeclaration::Multiple(b)) => a == b,
      _ => false,
    }
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for VariableDeclaration<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<SingleTargetAssignment<S, Span, B>> for SingleTargetAssignment<S, Span, A>
{
  fn eq(&self, other: &SingleTargetAssignment<S, Span, B>) -> bool {
    self.span == other.span && self.path == other.path && eq_opt_expr(&self.value, &other.value)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for SingleTargetAssignment<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<MultipleTargetsAssignment<S, Span, B>> for MultipleTargetsAssignment<S, Span, A>
{
  fn eq(&self, other: &MultipleTargetsAssignment<S, Span, B>) -> bool {
    self.span == other.span
      && self.paths.len() == other.paths.len()
      && self
        .paths
        .iter()
        .zip(other.paths.iter())
        .all(|(a, b)| a == b)
      && eq_opt_call(&self.value, &other.value)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for MultipleTargetsAssignment<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Assignment<S, Span, B>>
  for Assignment<S, Span, A>
{
  fn eq(&self, other: &Assignment<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Single(a), Assignment::Single(b)) => a == b,
      (Self::Multiple(a), Assignment::Multiple(b)) => a == b,
      _ => false,
    }
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Assignment<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Block<S, Span, B>>
  for Block<S, Span, A>
{
  fn eq(&self, other: &Block<S, Span, B>) -> bool {
    eq_blocks(self, other)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Block<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<IfStatement<S, Span, B>>
  for IfStatement<S, Span, A>
{
  fn eq(&self, other: &IfStatement<S, Span, B>) -> bool {
    self.span == other.span
      && eq_exprs(&self.condition, &other.condition)
      && eq_blocks(&self.block, &other.block)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for IfStatement<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<ForStatement<S, Span, B>>
  for ForStatement<S, Span, A>
{
  fn eq(&self, other: &ForStatement<S, Span, B>) -> bool {
    self.span == other.span
      && eq_blocks(&self.init, &other.init)
      && eq_exprs(&self.condition, &other.condition)
      && eq_blocks(&self.post, &other.post)
      && eq_blocks(&self.block, &other.block)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for ForStatement<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<SwitchCase<S, Span, B>>
  for SwitchCase<S, Span, A>
{
  fn eq(&self, other: &SwitchCase<S, Span, B>) -> bool {
    self.span == other.span && self.literal == other.literal && eq_blocks(&self.block, &other.block)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for SwitchCase<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<DefaultCase<S, Span, B>>
  for DefaultCase<S, Span, A>
{
  fn eq(&self, other: &DefaultCase<S, Span, B>) -> bool {
    self.span == other.span && eq_blocks(&self.block, &other.block)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for DefaultCase<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Case<S, Span, B>>
  for Case<S, Span, A>
{
  fn eq(&self, other: &Case<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Switch(a), Case::Switch(b)) => a == b,
      (Self::Default(a), Case::Default(b)) => a == b,
      _ => false,
    }
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Case<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<SwitchStatement<S, Span, B>> for SwitchStatement<S, Span, A>
{
  fn eq(&self, other: &SwitchStatement<S, Span, B>) -> bool {
    self.span == other.span
      && eq_exprs(&self.expression, &other.expression)
      && self.cases.len() == other.cases.len()
      && match (&self.default, &other.default) {
        (None, None) => true,
        (Some(a), Some(b)) => a == b,
        _ => false,
      }
      && self
        .cases
        .iter()
        .zip(other.cases.iter())
        .all(|(a, b)| a == b)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for SwitchStatement<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<FunctionDefinition<S, Span, B>> for FunctionDefinition<S, Span, A>
{
  fn eq(&self, other: &FunctionDefinition<S, Span, B>) -> bool {
    self.span == other.span
      && self.name == other.name
      && self.arguments == other.arguments
      && match (&self.return_parameters, &other.return_parameters) {
        (None, None) => true,
        (Some(a), Some(b)) => a == b,
        _ => false,
      }
      && eq_blocks(&self.block, &other.block)
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for FunctionDefinition<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Statement<S, Span, B>>
  for Statement<S, Span, A>
{
  fn eq(&self, other: &Statement<S, Span, B>) -> bool {
    eq_stmt_slices(core::slice::from_ref(self), core::slice::from_ref(other))
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Statement<S, Span, A> {}

// ── Iterative `Display` ─────────────────────────────────────────────────────────────────────────

fn fmt_lit<S: fmt::Display>(lit: &lexsol::yul::Lit<S>, f: &mut fmt::Formatter<'_>) -> fmt::Result {
  use lexsol::{
    types::{LitBool, LitNumber},
    yul::{Lit, LitStr},
  };
  match lit {
    Lit::Boolean(LitBool::True(t)) => fmt::Display::fmt(t.data_ref(), f),
    Lit::Boolean(LitBool::False(b)) => fmt::Display::fmt(b.data_ref(), f),
    Lit::Number(LitNumber::Decimal(d)) => fmt::Display::fmt(d.source_ref(), f),
    Lit::Number(LitNumber::Hexadecimal(h)) => fmt::Display::fmt(h.source_ref(), f),
    Lit::String(LitStr::Regular(r)) => fmt::Display::fmt(r.source_ref(), f),
    Lit::String(LitStr::Hex(h)) => fmt::Display::fmt(h.source_ref(), f),
    _ => f.write_str("<literal>"),
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Path<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    for (i, seg) in self.segments.iter().enumerate() {
      if i > 0 {
        f.write_str(".")?;
      }
      fmt::Display::fmt(seg, f)?;
    }
    Ok(())
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for FunctionDefinitionArguments<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("(")?;
    for (i, arg) in self.arguments.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(arg, f)?;
    }
    f.write_str(")")
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display
  for FunctionDefinitionReturnParameters<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("-> ")?;
    for (i, p) in self.return_parameters.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(p, f)?;
    }
    Ok(())
  }
}

enum ExprDisplay<'a, S, Span, A: Allocator> {
  Expr(&'a Expression<S, Span, A>),
  Text(&'static str),
}

fn fmt_expr_iter<S: fmt::Display, Span, A: Allocator>(
  expr: &Expression<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  let mut stack = SmallStack::<ExprDisplay<'_, S, Span, A>>::new();
  stack.push(ExprDisplay::Expr(expr));
  while let Some(step) = stack.pop() {
    match step {
      ExprDisplay::Text(s) => f.write_str(s)?,
      ExprDisplay::Expr(e) => match e {
        Expression::Path(p) => fmt::Display::fmt(p, f)?,
        Expression::Literal(l) => fmt_lit(l.data(), f)?,
        Expression::FunctionCall(c) => {
          fmt::Display::fmt(&c.name, f)?;
          f.write_str("(")?;
          stack.push(ExprDisplay::Text(")"));
          for (i, arg) in c.arguments.iter().enumerate().rev() {
            stack.push(ExprDisplay::Expr(arg));
            if i > 0 {
              stack.push(ExprDisplay::Text(", "));
            }
          }
        }
      },
    }
  }
  Ok(())
}

fn fmt_call_iter<S: fmt::Display, Span, A: Allocator>(
  call: &FunctionCall<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  fmt::Display::fmt(&call.name, f)?;
  f.write_str("(")?;
  for (i, arg) in call.arguments.iter().enumerate() {
    if i > 0 {
      f.write_str(", ")?;
    }
    fmt_expr_iter(arg, f)?;
  }
  f.write_str(")")
}

enum StmtDisplay<'a, S, Span, A: Allocator> {
  Block(&'a Block<S, Span, A>),
  Stmt(&'a Statement<S, Span, A>),
  Expr(&'a Expression<S, Span, A>),
  Case(&'a SwitchCase<S, Span, A>),
  Default(&'a DefaultCase<S, Span, A>),
  Text(&'static str),
}

fn fmt_block_iter<S: fmt::Display, Span, A: Allocator>(
  root: StmtDisplay<'_, S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  let mut stack = SmallStack::<StmtDisplay<'_, S, Span, A>>::new();
  stack.push(root);
  while let Some(step) = stack.pop() {
    match step {
      StmtDisplay::Text(s) => f.write_str(s)?,
      StmtDisplay::Expr(e) => fmt_expr_iter(e, f)?,
      StmtDisplay::Block(b) => {
        if b.statements.is_empty() {
          f.write_str("{}")?;
        } else {
          f.write_str("{ ")?;
          stack.push(StmtDisplay::Text(" }"));
          for (i, st) in b.statements.iter().enumerate().rev() {
            stack.push(StmtDisplay::Stmt(st));
            if i > 0 {
              stack.push(StmtDisplay::Text(" "));
            }
          }
        }
      }
      StmtDisplay::Case(c) => {
        f.write_str("case ")?;
        fmt_lit(c.literal.data(), f)?;
        f.write_str(" ")?;
        stack.push(StmtDisplay::Block(&c.block));
      }
      StmtDisplay::Default(d) => {
        f.write_str("default ")?;
        stack.push(StmtDisplay::Block(&d.block));
      }
      StmtDisplay::Stmt(st) => match st {
        Statement::Leave(_) => f.write_str("leave")?,
        Statement::Break(_) => f.write_str("break")?,
        Statement::Continue(_) => f.write_str("continue")?,
        Statement::Block(b) => stack.push(StmtDisplay::Block(b)),
        Statement::VariableDeclaration(v) => fmt::Display::fmt(v, f)?,
        Statement::Assignment(a) => fmt::Display::fmt(a, f)?,
        Statement::FunctionCall(c) => fmt_call_iter(c, f)?,
        Statement::If(s) => {
          f.write_str("if ")?;
          stack.push(StmtDisplay::Block(&s.block));
          stack.push(StmtDisplay::Text(" "));
          stack.push(StmtDisplay::Expr(&s.condition));
        }
        Statement::For(s) => {
          f.write_str("for ")?;
          stack.push(StmtDisplay::Block(&s.block));
          stack.push(StmtDisplay::Text(" "));
          stack.push(StmtDisplay::Block(&s.post));
          stack.push(StmtDisplay::Text(" "));
          stack.push(StmtDisplay::Expr(&s.condition));
          stack.push(StmtDisplay::Text(" "));
          stack.push(StmtDisplay::Block(&s.init));
        }
        Statement::Switch(s) => {
          f.write_str("switch ")?;
          if let Some(d) = &s.default {
            stack.push(StmtDisplay::Default(d));
            stack.push(StmtDisplay::Text(" "));
          }
          for c in s.cases.iter().rev() {
            stack.push(StmtDisplay::Case(c));
            stack.push(StmtDisplay::Text(" "));
          }
          stack.push(StmtDisplay::Expr(&s.expression));
        }
        Statement::FunctionDefinition(s) => {
          write!(f, "function {}{}", s.name, s.arguments)?;
          if let Some(ret) = &s.return_parameters {
            write!(f, " {ret}")?;
          }
          f.write_str(" ")?;
          stack.push(StmtDisplay::Block(&s.block));
        }
      },
    }
  }
  Ok(())
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for FunctionCall<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_call_iter(self, f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Expression<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_expr_iter(self, f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for SingleVariableDeclaration<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "let {}", self.name)?;
    if let Some(val) = &self.value {
      f.write_str(" := ")?;
      fmt_expr_iter(val, f)?;
    }
    Ok(())
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display
  for MultipleVariablesDeclaration<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("let ")?;
    for (i, name) in self.names.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(name, f)?;
    }
    if let Some(val) = &self.value {
      f.write_str(" := ")?;
      fmt_call_iter(val, f)?;
    }
    Ok(())
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for VariableDeclaration<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Single(s) => fmt::Display::fmt(s, f),
      Self::Multiple(m) => fmt::Display::fmt(m, f),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for SingleTargetAssignment<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt::Display::fmt(&self.path, f)?;
    if let Some(val) = &self.value {
      f.write_str(" := ")?;
      fmt_expr_iter(val, f)?;
    }
    Ok(())
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for MultipleTargetsAssignment<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    for (i, path) in self.paths.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt::Display::fmt(path, f)?;
    }
    if let Some(val) = &self.value {
      f.write_str(" := ")?;
      fmt_call_iter(val, f)?;
    }
    Ok(())
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Assignment<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Single(s) => fmt::Display::fmt(s, f),
      Self::Multiple(m) => fmt::Display::fmt(m, f),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Block<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_block_iter(StmtDisplay::Block(self), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for IfStatement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("if ")?;
    fmt_expr_iter(&self.condition, f)?;
    f.write_str(" ")?;
    fmt_block_iter(StmtDisplay::Block(&self.block), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ForStatement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("for ")?;
    fmt_block_iter(StmtDisplay::Block(&self.init), f)?;
    f.write_str(" ")?;
    fmt_expr_iter(&self.condition, f)?;
    f.write_str(" ")?;
    fmt_block_iter(StmtDisplay::Block(&self.post), f)?;
    f.write_str(" ")?;
    fmt_block_iter(StmtDisplay::Block(&self.block), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for SwitchCase<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_block_iter(StmtDisplay::Case(self), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for DefaultCase<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_block_iter(StmtDisplay::Default(self), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Case<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Switch(c) => fmt::Display::fmt(c, f),
      Self::Default(d) => fmt::Display::fmt(d, f),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for SwitchStatement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.write_str("switch ")?;
    fmt_expr_iter(&self.expression, f)?;
    for c in &self.cases {
      f.write_str(" ")?;
      fmt_block_iter(StmtDisplay::Case(c), f)?;
    }
    if let Some(d) = &self.default {
      f.write_str(" ")?;
      fmt_block_iter(StmtDisplay::Default(d), f)?;
    }
    Ok(())
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for FunctionDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "function {}{}", self.name, self.arguments)?;
    if let Some(ret) = &self.return_parameters {
      write!(f, " {ret}")?;
    }
    f.write_str(" ")?;
    fmt_block_iter(StmtDisplay::Block(&self.block), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Statement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_block_iter(StmtDisplay::Stmt(self), f)
  }
}

// ── Iterative `Debug` ───────────────────────────────────────────────────────────────────────────

enum DebugStep<'a, S, Span, A: Allocator> {
  Text(&'static str),
  Expr(&'a Expression<S, Span, A>),
  Call(&'a FunctionCall<S, Span, A>),
  Block(&'a Block<S, Span, A>),
  Stmt(&'a Statement<S, Span, A>),
  Case(&'a SwitchCase<S, Span, A>),
  Default(&'a DefaultCase<S, Span, A>),
}

fn fmt_debug_iter<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  root: DebugStep<'_, S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  let mut stack = SmallStack::<DebugStep<'_, S, Span, A>>::new();
  stack.push(root);
  while let Some(step) = stack.pop() {
    match step {
      DebugStep::Text(s) => f.write_str(s)?,
      DebugStep::Call(c) => {
        write!(
          f,
          "FunctionCall {{ span: {:?}, name: {:?}, arguments: [",
          c.span, c.name
        )?;
        stack.push(DebugStep::Text("] }"));
        for (i, arg) in c.arguments.iter().enumerate().rev() {
          stack.push(DebugStep::Expr(arg));
          if i > 0 {
            stack.push(DebugStep::Text(", "));
          }
        }
      }
      DebugStep::Expr(e) => match e {
        Expression::Path(p) => write!(f, "Path({p:?})")?,
        Expression::Literal(l) => write!(f, "Literal({l:?})")?,
        Expression::FunctionCall(c) => {
          f.write_str("FunctionCall(")?;
          stack.push(DebugStep::Text(")"));
          stack.push(DebugStep::Call(c));
        }
      },
      DebugStep::Block(b) => {
        write!(f, "Block {{ span: {:?}, statements: [", b.span)?;
        stack.push(DebugStep::Text("] }"));
        for (i, st) in b.statements.iter().enumerate().rev() {
          stack.push(DebugStep::Stmt(st));
          if i > 0 {
            stack.push(DebugStep::Text(", "));
          }
        }
      }
      DebugStep::Case(c) => {
        write!(
          f,
          "SwitchCase {{ span: {:?}, literal: {:?}, block: ",
          c.span, c.literal
        )?;
        stack.push(DebugStep::Text(" }"));
        stack.push(DebugStep::Block(&c.block));
      }
      DebugStep::Default(d) => {
        write!(f, "DefaultCase {{ span: {:?}, block: ", d.span)?;
        stack.push(DebugStep::Text(" }"));
        stack.push(DebugStep::Block(&d.block));
      }
      DebugStep::Stmt(st) => match st {
        Statement::Leave(l) => write!(f, "Leave({l:?})")?,
        Statement::Break(b) => write!(f, "Break({b:?})")?,
        Statement::Continue(c) => write!(f, "Continue({c:?})")?,
        Statement::Block(b) => {
          f.write_str("Block(")?;
          stack.push(DebugStep::Text(")"));
          stack.push(DebugStep::Block(b));
        }
        Statement::FunctionCall(c) => {
          f.write_str("FunctionCall(")?;
          stack.push(DebugStep::Text(")"));
          stack.push(DebugStep::Call(c));
        }
        Statement::VariableDeclaration(v) => match v {
          VariableDeclaration::Single(s) => {
            write!(
              f,
              "VariableDeclaration(Single(SingleVariableDeclaration {{ span: {:?}, name: {:?}, value: ",
              s.span, s.name
            )?;
            if let Some(val) = &s.value {
              stack.push(DebugStep::Text(") }))"));
              stack.push(DebugStep::Expr(val));
              stack.push(DebugStep::Text("Some("));
            } else {
              f.write_str("None }))")?;
            }
          }
          VariableDeclaration::Multiple(m) => {
            write!(
              f,
              "VariableDeclaration(Multiple(MultipleVariablesDeclaration {{ span: {:?}, names: {:?}, value: ",
              m.span, m.names
            )?;
            if let Some(val) = &m.value {
              stack.push(DebugStep::Text(") }))"));
              stack.push(DebugStep::Call(val));
              stack.push(DebugStep::Text("Some("));
            } else {
              f.write_str("None }))")?;
            }
          }
        },
        Statement::Assignment(a) => match a {
          Assignment::Single(s) => {
            write!(
              f,
              "Assignment(Single(SingleTargetAssignment {{ span: {:?}, path: {:?}, value: ",
              s.span, s.path
            )?;
            if let Some(val) = &s.value {
              stack.push(DebugStep::Text(") }))"));
              stack.push(DebugStep::Expr(val));
              stack.push(DebugStep::Text("Some("));
            } else {
              f.write_str("None }))")?;
            }
          }
          Assignment::Multiple(m) => {
            write!(
              f,
              "Assignment(Multiple(MultipleTargetsAssignment {{ span: {:?}, paths: {:?}, value: ",
              m.span, m.paths
            )?;
            if let Some(val) = &m.value {
              stack.push(DebugStep::Text(") }))"));
              stack.push(DebugStep::Call(val));
              stack.push(DebugStep::Text("Some("));
            } else {
              f.write_str("None }))")?;
            }
          }
        },
        Statement::If(s) => {
          write!(f, "If(IfStatement {{ span: {:?}, condition: ", s.span)?;
          stack.push(DebugStep::Text(" })"));
          stack.push(DebugStep::Block(&s.block));
          stack.push(DebugStep::Text(", block: "));
          stack.push(DebugStep::Expr(&s.condition));
        }
        Statement::For(s) => {
          write!(f, "For(ForStatement {{ span: {:?}, init: ", s.span)?;
          stack.push(DebugStep::Text(" })"));
          stack.push(DebugStep::Block(&s.block));
          stack.push(DebugStep::Text(", block: "));
          stack.push(DebugStep::Block(&s.post));
          stack.push(DebugStep::Text(", post: "));
          stack.push(DebugStep::Expr(&s.condition));
          stack.push(DebugStep::Text(", condition: "));
          stack.push(DebugStep::Block(&s.init));
        }
        Statement::Switch(s) => {
          write!(
            f,
            "Switch(SwitchStatement {{ span: {:?}, expression: ",
            s.span
          )?;
          stack.push(DebugStep::Text(" })"));
          if let Some(d) = &s.default {
            stack.push(DebugStep::Text(")"));
            stack.push(DebugStep::Default(d));
            stack.push(DebugStep::Text("], default: Some("));
          } else {
            stack.push(DebugStep::Text("], default: None"));
          }
          for (i, c) in s.cases.iter().enumerate().rev() {
            stack.push(DebugStep::Case(c));
            if i > 0 {
              stack.push(DebugStep::Text(", "));
            }
          }
          stack.push(DebugStep::Text(", cases: ["));
          stack.push(DebugStep::Expr(&s.expression));
        }
        Statement::FunctionDefinition(s) => {
          write!(
            f,
            "FunctionDefinition(FunctionDefinition {{ span: {:?}, name: {:?}, arguments: {:?}, return_parameters: {:?}, block: ",
            s.span, s.name, s.arguments, s.return_parameters
          )?;
          stack.push(DebugStep::Text(" })"));
          stack.push(DebugStep::Block(&s.block));
        }
      },
    }
  }
  Ok(())
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for FunctionCall<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_debug_iter(DebugStep::Call(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Expression<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_debug_iter(DebugStep::Expr(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for SingleVariableDeclaration<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("SingleVariableDeclaration")
      .field("span", &self.span)
      .field("name", &self.name)
      .field("value", &self.value)
      .finish()
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for MultipleVariablesDeclaration<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("MultipleVariablesDeclaration")
      .field("span", &self.span)
      .field("names", &self.names)
      .field("value", &self.value)
      .finish()
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for VariableDeclaration<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Single(s) => f.debug_tuple("Single").field(s).finish(),
      Self::Multiple(m) => f.debug_tuple("Multiple").field(m).finish(),
    }
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for SingleTargetAssignment<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("SingleTargetAssignment")
      .field("span", &self.span)
      .field("path", &self.path)
      .field("value", &self.value)
      .finish()
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for MultipleTargetsAssignment<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("MultipleTargetsAssignment")
      .field("span", &self.span)
      .field("paths", &self.paths)
      .field("value", &self.value)
      .finish()
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Assignment<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Single(s) => f.debug_tuple("Single").field(s).finish(),
      Self::Multiple(m) => f.debug_tuple("Multiple").field(m).finish(),
    }
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Block<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_debug_iter(DebugStep::Block(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for IfStatement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "IfStatement {{ span: {:?}, condition: ", self.span)?;
    fmt_debug_iter(DebugStep::Expr(&self.condition), f)?;
    f.write_str(", block: ")?;
    fmt_debug_iter(DebugStep::Block(&self.block), f)?;
    f.write_str(" }")
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ForStatement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "ForStatement {{ span: {:?}, init: ", self.span)?;
    fmt_debug_iter(DebugStep::Block(&self.init), f)?;
    f.write_str(", condition: ")?;
    fmt_debug_iter(DebugStep::Expr(&self.condition), f)?;
    f.write_str(", post: ")?;
    fmt_debug_iter(DebugStep::Block(&self.post), f)?;
    f.write_str(", block: ")?;
    fmt_debug_iter(DebugStep::Block(&self.block), f)?;
    f.write_str(" }")
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for SwitchCase<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_debug_iter(DebugStep::Case(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for DefaultCase<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_debug_iter(DebugStep::Default(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Case<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Switch(c) => {
        f.write_str("Switch(")?;
        fmt_debug_iter(DebugStep::Case(c), f)?;
        f.write_str(")")
      }
      Self::Default(d) => {
        f.write_str("Default(")?;
        fmt_debug_iter(DebugStep::Default(d), f)?;
        f.write_str(")")
      }
    }
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for SwitchStatement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(f, "SwitchStatement {{ span: {:?}, expression: ", self.span)?;
    fmt_debug_iter(DebugStep::Expr(&self.expression), f)?;
    f.write_str(", cases: [")?;
    for (i, c) in self.cases.iter().enumerate() {
      if i > 0 {
        f.write_str(", ")?;
      }
      fmt_debug_iter(DebugStep::Case(c), f)?;
    }
    f.write_str("], default: ")?;
    match &self.default {
      Some(d) => {
        f.write_str("Some(")?;
        fmt_debug_iter(DebugStep::Default(d), f)?;
        f.write_str(")")?;
      }
      None => f.write_str("None")?,
    }
    f.write_str(" }")
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for FunctionDefinition<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    write!(
      f,
      "FunctionDefinition {{ span: {:?}, name: {:?}, arguments: {:?}, return_parameters: {:?}, block: ",
      self.span, self.name, self.arguments, self.return_parameters
    )?;
    fmt_debug_iter(DebugStep::Block(&self.block), f)?;
    f.write_str(" }")
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Statement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_debug_iter(DebugStep::Stmt(self), f)
  }
}
