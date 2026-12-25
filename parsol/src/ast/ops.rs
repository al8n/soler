//! Iterative (non-recursive) `Drop`, `PartialEq`, `Eq`, `Debug`, and `Display` for Solidity AST
//! trees.
//!
//! - **`Drop`** on [`ExprBox`], [`TypeBox`], [`StmtBox`], and recursive containers uses
//!   zero-allocation, O(1)-stack in-place rotation over existing `Box` shells and `Vec` buffers:
//!   it never allocates from either `Global` or `A`, so unwinding a partial AST on `Halt::Memory`
//!   cannot fail or touch the global heap.
//! - **`PartialEq`, `Debug`, and `Display`** use a 32-slot inline stack that spills into `&A`
//!   (never the global heap). On spill OOM, `Debug` and `Display` return `Err(fmt::Error)` and
//!   `PartialEq` panics.

use core::{
  alloc::{AllocError, Allocator},
  fmt, mem,
};
use std::{boxed::Box, vec::Vec};

use super::leaves::{
  AssignOp, BinaryOp, DataLocation, Identifier, PostfixOp, StateMutability, UnaryOp, Visibility,
};
use super::nodes::{
  Block, CallArguments, CallOptionsExpression, CatchClause, Expression, ForInit, FunctionTypeName,
  IdentifierPath, InlineArrayExpression, InlineAssemblyStatement, Literal, NamedArgument,
  NamedArguments, ParameterDeclaration, PositionalArguments, Statement, StringLiteral,
  TryStatement, TupleExpression, TypeName, VariableDeclaration, VariableDeclarationStatement,
  VariableDeclarationTarget, VariableDeclarationTuple,
};

// ── Niche-optimized iterative-drop box wrappers ─────────────────────────────────────────────────

pub(crate) struct ExprBox<S, Span, A: Allocator>(pub(crate) Option<Box<Expression<S, Span, A>, A>>);

impl<S, Span, A: Allocator> ExprBox<S, Span, A> {
  #[inline(always)]
  pub(crate) fn new(boxed: Box<Expression<S, Span, A>, A>) -> Self {
    Self(Some(boxed))
  }

  #[inline(always)]
  pub(crate) fn get(&self) -> &Expression<S, Span, A> {
    self.0.as_deref().expect("live ExprBox")
  }

  #[inline(always)]
  pub(crate) fn alloc(&self) -> &A {
    Box::allocator(self.0.as_ref().expect("live ExprBox"))
  }

  #[inline(always)]
  pub(crate) fn take(&mut self) -> Option<Box<Expression<S, Span, A>, A>> {
    self.0.take()
  }

  #[inline(always)]
  pub(crate) fn put(&mut self, boxed: Box<Expression<S, Span, A>, A>) {
    self.0 = Some(boxed);
  }
}

impl<S, Span, A: Allocator> Drop for ExprBox<S, Span, A> {
  #[inline]
  fn drop(&mut self) {
    if let Some(boxed) = self.0.take() {
      drop_expr_type_iter(DropET::Expr(*boxed));
    }
  }
}

pub(crate) struct TypeBox<S, Span, A: Allocator>(pub(crate) Option<Box<TypeName<S, Span, A>, A>>);

impl<S, Span, A: Allocator> TypeBox<S, Span, A> {
  #[inline(always)]
  pub(crate) fn new(boxed: Box<TypeName<S, Span, A>, A>) -> Self {
    Self(Some(boxed))
  }

  #[inline(always)]
  pub(crate) fn get(&self) -> &TypeName<S, Span, A> {
    self.0.as_deref().expect("live TypeBox")
  }

  #[inline(always)]
  pub(crate) fn alloc(&self) -> &A {
    Box::allocator(self.0.as_ref().expect("live TypeBox"))
  }

  #[inline(always)]
  pub(crate) fn take(&mut self) -> Option<Box<TypeName<S, Span, A>, A>> {
    self.0.take()
  }

  #[inline(always)]
  pub(crate) fn put(&mut self, boxed: Box<TypeName<S, Span, A>, A>) {
    self.0 = Some(boxed);
  }
}

impl<S, Span, A: Allocator> Drop for TypeBox<S, Span, A> {
  #[inline]
  fn drop(&mut self) {
    if let Some(boxed) = self.0.take() {
      drop_expr_type_iter(DropET::Type(*boxed));
    }
  }
}

pub(crate) struct StmtBox<S, Span, A: Allocator>(pub(crate) Option<Box<Statement<S, Span, A>, A>>);

impl<S, Span, A: Allocator> StmtBox<S, Span, A> {
  #[inline(always)]
  pub(crate) fn new(boxed: Box<Statement<S, Span, A>, A>) -> Self {
    Self(Some(boxed))
  }

  #[inline(always)]
  pub(crate) fn get(&self) -> &Statement<S, Span, A> {
    self.0.as_deref().expect("live StmtBox")
  }

  #[inline(always)]
  pub(crate) fn alloc(&self) -> &A {
    Box::allocator(self.0.as_ref().expect("live StmtBox"))
  }

  #[inline(always)]
  pub(crate) fn take(&mut self) -> Option<Box<Statement<S, Span, A>, A>> {
    self.0.take()
  }

  #[inline(always)]
  pub(crate) fn put(&mut self, boxed: Box<Statement<S, Span, A>, A>) {
    self.0 = Some(boxed);
  }
}

impl<S, Span, A: Allocator> Drop for StmtBox<S, Span, A> {
  #[inline]
  fn drop(&mut self) {
    if let Some(boxed) = self.0.take() {
      drop_stmt_iter(*boxed);
    }
  }
}

// ── Zero-allocation, O(1)-stack iterative `Drop` ────────────────────────────────────────────────

enum DropET<S, Span, A: Allocator> {
  Expr(Expression<S, Span, A>),
  Type(TypeName<S, Span, A>),
}

macro_rules! pop_et {
  ($cur:ident, $pe:ident, $pt:ident) => {
    if let Some(next) = $pe.take() {
      $cur = DropET::Expr(next);
    } else if let Some(next) = $pt.take() {
      $cur = DropET::Type(next);
    } else {
      break;
    }
  };
}

fn drop_expr_type_iter<S, Span, A: Allocator>(mut cur: DropET<S, Span, A>) {
  let mut pending_expr: Option<Expression<S, Span, A>> = None;
  let mut pending_type: Option<TypeName<S, Span, A>> = None;

  loop {
    match cur {
      DropET::Expr(expr) => match expr {
        Expression::Identifier(_) | Expression::Literal(_) | Expression::ElementaryType(_) => {
          drop(expr);
          pop_et!(cur, pending_expr, pending_type);
        }
        Expression::Unary(mut u) => {
          if let Some(child) = u.operand.take() {
            drop(u);
            cur = DropET::Expr(*child);
          } else {
            drop(u);
            pop_et!(cur, pending_expr, pending_type);
          }
        }
        Expression::Postfix(mut p) => {
          if let Some(child) = p.operand.take() {
            drop(p);
            cur = DropET::Expr(*child);
          } else {
            drop(p);
            pop_et!(cur, pending_expr, pending_type);
          }
        }
        Expression::MemberAccess(mut m) => {
          if let Some(child) = m.object.take() {
            drop(m);
            cur = DropET::Expr(*child);
          } else {
            drop(m);
            pop_et!(cur, pending_expr, pending_type);
          }
        }
        Expression::New(mut n) => {
          if let Some(ty) = n.ty.take() {
            drop(n);
            cur = DropET::Type(*ty);
          } else {
            drop(n);
            pop_et!(cur, pending_expr, pending_type);
          }
        }
        Expression::Binary(mut b) => match (b.lhs.take(), b.rhs.take()) {
          (None, None) => {
            drop(b);
            pop_et!(cur, pending_expr, pending_type);
          }
          (Some(only), None) | (None, Some(only)) => {
            drop(b);
            cur = DropET::Expr(*only);
          }
          (Some(mut lhs), Some(rhs)) => {
            if let Some(prev) = pending_expr.take() {
              let next = mem::replace(&mut *lhs, prev);
              b.lhs.put(rhs);
              b.rhs.put(lhs);
              pending_expr = Some(Expression::Binary(b));
              cur = DropET::Expr(next);
            } else {
              drop(b);
              pending_expr = Some(*rhs);
              cur = DropET::Expr(*lhs);
            }
          }
        },
        Expression::Assign(mut a) => match (a.lhs.take(), a.rhs.take()) {
          (None, None) => {
            drop(a);
            pop_et!(cur, pending_expr, pending_type);
          }
          (Some(only), None) | (None, Some(only)) => {
            drop(a);
            cur = DropET::Expr(*only);
          }
          (Some(mut lhs), Some(rhs)) => {
            if let Some(prev) = pending_expr.take() {
              let next = mem::replace(&mut *lhs, prev);
              a.lhs.put(rhs);
              a.rhs.put(lhs);
              pending_expr = Some(Expression::Assign(a));
              cur = DropET::Expr(next);
            } else {
              drop(a);
              pending_expr = Some(*rhs);
              cur = DropET::Expr(*lhs);
            }
          }
        },
        Expression::IndexAccess(mut ia) => {
          let base = ia.base.take();
          let index = ia.index.take().and_then(|mut b| b.take());
          match (base, index) {
            (None, None) => {
              drop(ia);
              pop_et!(cur, pending_expr, pending_type);
            }
            (Some(only), None) | (None, Some(only)) => {
              drop(ia);
              cur = DropET::Expr(*only);
            }
            (Some(mut b), Some(idx)) => {
              if let Some(prev) = pending_expr.take() {
                let next = mem::replace(&mut *b, prev);
                ia.base.put(idx);
                ia.index = Some(ExprBox::new(b));
                pending_expr = Some(Expression::IndexAccess(ia));
                cur = DropET::Expr(next);
              } else {
                drop(ia);
                pending_expr = Some(*idx);
                cur = DropET::Expr(*b);
              }
            }
          }
        }
        Expression::Conditional(mut c) => {
          let mut boxes = [
            c.condition.take(),
            c.then_branch.take(),
            c.else_branch.take(),
          ];
          let mut compact: [Option<Box<Expression<S, Span, A>, A>>; 3] = [None, None, None];
          let mut count = 0usize;
          for slot in &mut boxes {
            if let Some(b) = slot.take() {
              compact[count] = Some(b);
              count += 1;
            }
          }
          match count {
            0 => {
              drop(c);
              pop_et!(cur, pending_expr, pending_type);
            }
            1 => {
              let only = compact[0].take().unwrap();
              drop(c);
              cur = DropET::Expr(*only);
            }
            2 => {
              let mut b0 = compact[0].take().unwrap();
              let b1 = compact[1].take().unwrap();
              if let Some(prev) = pending_expr.take() {
                let next = mem::replace(&mut *b0, prev);
                c.condition.put(b1);
                c.then_branch.put(b0);
                pending_expr = Some(Expression::Conditional(c));
                cur = DropET::Expr(next);
              } else {
                drop(c);
                pending_expr = Some(*b1);
                cur = DropET::Expr(*b0);
              }
            }
            _ => {
              let mut b0 = compact[0].take().unwrap();
              let b1 = compact[1].take().unwrap();
              let b2 = compact[2].take().unwrap();
              if let Some(prev) = pending_expr.take() {
                let next = mem::replace(&mut *b0, prev);
                c.condition.put(b0);
                c.then_branch.put(b1);
                c.else_branch.put(b2);
                pending_expr = Some(Expression::Conditional(c));
                cur = DropET::Expr(next);
              } else {
                c.condition.put(b1);
                c.then_branch.put(b2);
                pending_expr = Some(Expression::Conditional(c));
                cur = DropET::Expr(*b0);
              }
            }
          }
        }
        Expression::IndexRangeAccess(mut r) => {
          let mut boxes = [
            r.base.take(),
            r.start.take().and_then(|mut b| b.take()),
            r.end.take().and_then(|mut b| b.take()),
          ];
          let mut compact: [Option<Box<Expression<S, Span, A>, A>>; 3] = [None, None, None];
          let mut count = 0usize;
          for slot in &mut boxes {
            if let Some(b) = slot.take() {
              compact[count] = Some(b);
              count += 1;
            }
          }
          match count {
            0 => {
              drop(r);
              pop_et!(cur, pending_expr, pending_type);
            }
            1 => {
              let only = compact[0].take().unwrap();
              drop(r);
              cur = DropET::Expr(*only);
            }
            2 => {
              let mut b0 = compact[0].take().unwrap();
              let b1 = compact[1].take().unwrap();
              if let Some(prev) = pending_expr.take() {
                let next = mem::replace(&mut *b0, prev);
                r.base.put(b1);
                r.start = Some(ExprBox::new(b0));
                pending_expr = Some(Expression::IndexRangeAccess(r));
                cur = DropET::Expr(next);
              } else {
                drop(r);
                pending_expr = Some(*b1);
                cur = DropET::Expr(*b0);
              }
            }
            _ => {
              let mut b0 = compact[0].take().unwrap();
              let b1 = compact[1].take().unwrap();
              let b2 = compact[2].take().unwrap();
              if let Some(prev) = pending_expr.take() {
                let next = mem::replace(&mut *b0, prev);
                r.base.put(b0);
                r.start = Some(ExprBox::new(b1));
                r.end = Some(ExprBox::new(b2));
                pending_expr = Some(Expression::IndexRangeAccess(r));
                cur = DropET::Expr(next);
              } else {
                r.base.put(b1);
                r.start = Some(ExprBox::new(b2));
                pending_expr = Some(Expression::IndexRangeAccess(r));
                cur = DropET::Expr(*b0);
              }
            }
          }
        }
        Expression::Call(mut c) => match &mut c.arguments {
          CallArguments::Positional(p) => {
            if let Some(next_cur) = p.args.pop() {
              if let Some(prev) = pending_expr.take() {
                p.args.push(prev);
                let last = p.args.len() - 1;
                p.args.swap(0, last);
              }
              pending_expr = Some(Expression::Call(c));
              cur = DropET::Expr(next_cur);
            } else if let Some(callee) = c.callee.take() {
              drop(c);
              cur = DropET::Expr(*callee);
            } else {
              drop(c);
              pop_et!(cur, pending_expr, pending_type);
            }
          }
          CallArguments::Named(n) => {
            if let Some(arg) = n.args.pop() {
              let next_cur = arg.value;
              if let Some(prev) = pending_expr.take() {
                n.args.push(NamedArgument::new(arg.span, arg.name, prev));
                let last = n.args.len() - 1;
                n.args.swap(0, last);
              }
              pending_expr = Some(Expression::Call(c));
              cur = DropET::Expr(next_cur);
            } else if let Some(callee) = c.callee.take() {
              drop(c);
              cur = DropET::Expr(*callee);
            } else {
              drop(c);
              pop_et!(cur, pending_expr, pending_type);
            }
          }
        },
        Expression::CallOptions(mut o) => {
          if let Some(arg) = o.options.pop() {
            let next_cur = arg.value;
            if let Some(prev) = pending_expr.take() {
              o.options.push(NamedArgument::new(arg.span, arg.name, prev));
              let last = o.options.len() - 1;
              o.options.swap(0, last);
            }
            pending_expr = Some(Expression::CallOptions(o));
            cur = DropET::Expr(next_cur);
          } else if let Some(callee) = o.callee.take() {
            drop(o);
            cur = DropET::Expr(*callee);
          } else {
            drop(o);
            pop_et!(cur, pending_expr, pending_type);
          }
        }
        Expression::Tuple(mut t) => {
          let mut found = None;
          while let Some(slot) = t.elements.pop() {
            if let Some(elem) = slot {
              found = Some(elem);
              break;
            }
          }
          if let Some(next_cur) = found {
            if t.elements.is_empty() {
              drop(t);
              cur = DropET::Expr(next_cur);
            } else {
              if let Some(prev) = pending_expr.take() {
                t.elements.push(Some(prev));
                let last = t.elements.len() - 1;
                t.elements.swap(0, last);
              }
              pending_expr = Some(Expression::Tuple(t));
              cur = DropET::Expr(next_cur);
            }
          } else {
            drop(t);
            pop_et!(cur, pending_expr, pending_type);
          }
        }
        Expression::InlineArray(mut a) => {
          if let Some(next_cur) = a.elements.pop() {
            if a.elements.is_empty() {
              drop(a);
              cur = DropET::Expr(next_cur);
            } else {
              if let Some(prev) = pending_expr.take() {
                a.elements.push(prev);
                let last = a.elements.len() - 1;
                a.elements.swap(0, last);
              }
              pending_expr = Some(Expression::InlineArray(a));
              cur = DropET::Expr(next_cur);
            }
          } else {
            drop(a);
            pop_et!(cur, pending_expr, pending_type);
          }
        }
      },
      DropET::Type(ty) => match ty {
        TypeName::Elementary(_) | TypeName::UserDefined(_) => {
          drop(ty);
          pop_et!(cur, pending_expr, pending_type);
        }
        TypeName::Array(mut a) => {
          let base = a.base.take();
          let len = a.length.take().and_then(|mut b| b.take());
          match (base, len) {
            (None, None) => {
              drop(a);
              pop_et!(cur, pending_expr, pending_type);
            }
            (Some(b), None) => {
              drop(a);
              cur = DropET::Type(*b);
            }
            (None, Some(l)) => {
              drop(a);
              cur = DropET::Expr(*l);
            }
            (Some(mut b), Some(l)) => {
              if let Some(prev_t) = pending_type.take() {
                let next_t = mem::replace(&mut *b, prev_t);
                a.base.put(b);
                a.length = Some(ExprBox::new(l));
                pending_type = Some(TypeName::Array(a));
                cur = DropET::Type(next_t);
              } else {
                drop(a);
                pending_type = Some(*b);
                cur = DropET::Expr(*l);
              }
            }
          }
        }
        TypeName::Mapping(mut m) => match (m.key_type.take(), m.value_type.take()) {
          (None, None) => {
            drop(m);
            pop_et!(cur, pending_expr, pending_type);
          }
          (Some(only), None) | (None, Some(only)) => {
            drop(m);
            cur = DropET::Type(*only);
          }
          (Some(mut k), Some(v)) => {
            if let Some(prev_t) = pending_type.take() {
              let next_t = mem::replace(&mut *k, prev_t);
              m.key_type.put(v);
              m.value_type.put(k);
              pending_type = Some(TypeName::Mapping(m));
              cur = DropET::Type(next_t);
            } else {
              drop(m);
              pending_type = Some(*v);
              cur = DropET::Type(*k);
            }
          }
        },
        TypeName::Function(mut f) => {
          let popped = f
            .returns
            .as_mut()
            .and_then(Vec::pop)
            .map(|p| (true, p))
            .or_else(|| f.parameters.pop().map(|p| (false, p)));
          if let Some((from_ret, param)) = popped {
            let next_t = param.ty;
            if let Some(prev_t) = pending_type.take() {
              let target = if from_ret {
                f.returns.as_mut().expect("popped from returns")
              } else {
                &mut f.parameters
              };
              target.push(ParameterDeclaration::new(param.span, prev_t, None, None));
              let last = target.len() - 1;
              target.swap(0, last);
            }
            pending_type = Some(TypeName::Function(f));
            cur = DropET::Type(next_t);
          } else {
            drop(f);
            pop_et!(cur, pending_expr, pending_type);
          }
        }
      },
    }
  }
}

fn drop_stmt_iter<S, Span, A: Allocator>(mut cur: Statement<S, Span, A>) {
  let mut pending: Option<Statement<S, Span, A>> = None;

  loop {
    match cur {
      Statement::Break(_)
      | Statement::Continue(_)
      | Statement::Throw(_)
      | Statement::Placeholder(_)
      | Statement::Expression(_)
      | Statement::Return(_)
      | Statement::Emit(_)
      | Statement::Revert(_)
      | Statement::VariableDeclaration(_)
      | Statement::InlineAssembly(_) => {
        drop(cur);
        let Some(next) = pending.take() else { break };
        cur = next;
      }
      Statement::While(mut w) => {
        if let Some(body) = w.body.take() {
          drop(w);
          cur = *body;
        } else {
          drop(w);
          let Some(next) = pending.take() else { break };
          cur = next;
        }
      }
      Statement::DoWhile(mut w) => {
        if let Some(body) = w.body.take() {
          drop(w);
          cur = *body;
        } else {
          drop(w);
          let Some(next) = pending.take() else { break };
          cur = next;
        }
      }
      Statement::For(mut f) => {
        if let Some(body) = f.body.take() {
          drop(f);
          cur = *body;
        } else {
          drop(f);
          let Some(next) = pending.take() else { break };
          cur = next;
        }
      }
      Statement::If(mut i) => {
        let then_b = i.then_branch.take();
        let else_b = i.else_branch.take().and_then(|mut b| b.take());
        match (then_b, else_b) {
          (None, None) => {
            drop(i);
            let Some(next) = pending.take() else { break };
            cur = next;
          }
          (Some(only), None) | (None, Some(only)) => {
            drop(i);
            cur = *only;
          }
          (Some(mut t), Some(e)) => {
            if let Some(prev) = pending.take() {
              let next = mem::replace(&mut *t, prev);
              i.then_branch.put(e);
              i.else_branch = Some(StmtBox::new(t));
              pending = Some(Statement::If(i));
              cur = next;
            } else {
              drop(i);
              pending = Some(*e);
              cur = *t;
            }
          }
        }
      }
      Statement::Block(mut b) => {
        if let Some(next_cur) = b.statements.pop() {
          if b.statements.is_empty() {
            drop(b);
            cur = next_cur;
          } else {
            if let Some(prev) = pending.take() {
              b.statements.push(prev);
              let last = b.statements.len() - 1;
              b.statements.swap(0, last);
            }
            pending = Some(Statement::Block(b));
            cur = next_cur;
          }
        } else {
          drop(b);
          let Some(next) = pending.take() else { break };
          cur = next;
        }
      }
      Statement::Try(mut t) => {
        if let Some(next_cur) = t.body.statements.pop() {
          if let Some(prev) = pending.take() {
            t.body.statements.push(prev);
            let last = t.body.statements.len() - 1;
            t.body.statements.swap(0, last);
          }
          pending = Some(Statement::Try(t));
          cur = next_cur;
          continue;
        }
        while t
          .catches
          .last()
          .is_some_and(|c| c.body.statements.is_empty())
        {
          t.catches.pop();
        }
        if let Some(last_catch) = t.catches.last_mut()
          && let Some(next_cur) = last_catch.body.statements.pop()
        {
          if let Some(prev) = pending.take() {
            last_catch.body.statements.push(prev);
            let last = last_catch.body.statements.len() - 1;
            last_catch.body.statements.swap(0, last);
          }
          pending = Some(Statement::Try(t));
          cur = next_cur;
          continue;
        }
        drop(t);
        let Some(next) = pending.take() else { break };
        cur = next;
      }
    }
  }
}

impl<S, Span, A: Allocator> Drop for Block<S, Span, A> {
  fn drop(&mut self) {
    while let Some(stmt) = self.statements.pop() {
      drop_stmt_iter(stmt);
    }
  }
}

impl<S, Span, A: Allocator> Drop for TryStatement<S, Span, A> {
  fn drop(&mut self) {
    while let Some(stmt) = self.body.statements.pop() {
      drop_stmt_iter(stmt);
    }
    while let Some(mut catch) = self.catches.pop() {
      while let Some(stmt) = catch.body.statements.pop() {
        drop_stmt_iter(stmt);
      }
    }
  }
}

impl<S, Span, A: Allocator> Drop for TupleExpression<S, Span, A> {
  fn drop(&mut self) {
    while let Some(slot) = self.elements.pop() {
      if let Some(expr) = slot {
        drop_expr_type_iter(DropET::Expr(expr));
      }
    }
  }
}

impl<S, Span, A: Allocator> Drop for InlineArrayExpression<S, Span, A> {
  fn drop(&mut self) {
    while let Some(expr) = self.elements.pop() {
      drop_expr_type_iter(DropET::Expr(expr));
    }
  }
}

impl<S, Span, A: Allocator> Drop for PositionalArguments<S, Span, A> {
  fn drop(&mut self) {
    while let Some(expr) = self.args.pop() {
      drop_expr_type_iter(DropET::Expr(expr));
    }
  }
}

impl<S, Span, A: Allocator> Drop for NamedArguments<S, Span, A> {
  fn drop(&mut self) {
    while let Some(arg) = self.args.pop() {
      drop_expr_type_iter(DropET::Expr(arg.value));
    }
  }
}

impl<S, Span, A: Allocator> Drop for CallOptionsExpression<S, Span, A> {
  fn drop(&mut self) {
    while let Some(arg) = self.options.pop() {
      drop_expr_type_iter(DropET::Expr(arg.value));
    }
  }
}

impl<S, Span, A: Allocator> Drop for FunctionTypeName<S, Span, A> {
  fn drop(&mut self) {
    while let Some(p) = self.parameters.pop() {
      drop_expr_type_iter(DropET::Type(p.ty));
    }
    if let Some(rets) = &mut self.returns {
      while let Some(p) = rets.pop() {
        drop_expr_type_iter(DropET::Type(p.ty));
      }
    }
  }
}

// ── Inline-first explicit stack (zero alloc up to depth 32; spills into `&A`) ───────────────────

struct SmallStack<'a, T, A: Allocator, const N: usize = 32> {
  inline: [Option<T>; N],
  len: usize,
  alloc: Option<&'a A>,
  spill: Option<Vec<T, &'a A>>,
}

impl<'a, T, A: Allocator, const N: usize> SmallStack<'a, T, A, N> {
  #[inline]
  fn new() -> Self {
    Self {
      inline: [const { None }; N],
      len: 0,
      alloc: None,
      spill: None,
    }
  }

  #[inline]
  fn set_alloc(&mut self, alloc: &'a A) {
    if self.alloc.is_none() {
      self.alloc = Some(alloc);
    }
  }

  #[inline]
  fn try_push(&mut self, item: T) -> Result<(), AllocError> {
    if self.spill.as_ref().is_none_or(Vec::is_empty) && self.len < N {
      self.inline[self.len] = Some(item);
      self.len += 1;
      return Ok(());
    }
    self.push_spill(item)
  }

  #[cold]
  #[inline(never)]
  fn push_spill(&mut self, item: T) -> Result<(), AllocError> {
    let vec = match &mut self.spill {
      Some(vec) => vec,
      None => {
        let alloc = self.alloc.ok_or(AllocError)?;
        self.spill.insert(Vec::new_in(alloc))
      }
    };
    if vec.len() == vec.capacity() {
      vec.try_reserve(1).map_err(|_| AllocError)?;
    }
    vec.push(item);
    Ok(())
  }

  #[inline]
  fn push_fmt(&mut self, item: T) -> fmt::Result {
    self.try_push(item).map_err(|_| fmt::Error)
  }

  #[inline]
  fn push_or_panic(&mut self, item: T) {
    if self.try_push(item).is_err() {
      panic!("allocator refused memory while comparing deeply nested Solidity AST");
    }
  }

  #[inline]
  fn pop(&mut self) -> Option<T> {
    if let Some(vec) = &mut self.spill
      && let Some(item) = vec.pop()
    {
      return Some(item);
    }
    if self.len > 0 {
      self.len -= 1;
      return self.inline[self.len].take();
    }
    None
  }
}

// ── Flat leaf-container trait impls ─────────────────────────────────────────────────────────────

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<IdentifierPath<S, Span, B>> for IdentifierPath<S, Span, A>
{
  #[inline]
  fn eq(&self, other: &IdentifierPath<S, Span, B>) -> bool {
    self.span == other.span && self.segments.as_slice() == other.segments.as_slice()
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for IdentifierPath<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for IdentifierPath<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("IdentifierPath")
      .field("span", &self.span)
      .field("segments", &self.segments.as_slice())
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for IdentifierPath<S, Span, A> {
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

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<StringLiteral<S, Span, B>>
  for StringLiteral<S, Span, A>
{
  #[inline]
  fn eq(&self, other: &StringLiteral<S, Span, B>) -> bool {
    self.span == other.span && self.parts.as_slice() == other.parts.as_slice()
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for StringLiteral<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for StringLiteral<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("StringLiteral")
      .field("span", &self.span)
      .field("parts", &self.parts.as_slice())
      .finish()
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for StringLiteral<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    for (i, part) in self.parts.iter().enumerate() {
      if i > 0 {
        f.write_str(" ")?;
      }
      fmt::Display::fmt(part.data().source_ref(), f)?;
    }
    Ok(())
  }
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Literal<S, Span, B>>
  for Literal<S, Span, A>
{
  fn eq(&self, other: &Literal<S, Span, B>) -> bool {
    match (self, other) {
      (Self::Bool(a), Literal::Bool(b)) => a == b,
      (Self::Number(a), Literal::Number(b)) => a == b,
      (Self::String(a), Literal::String(b)) => a == b,
      _ => false,
    }
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Literal<S, Span, A> {}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Literal<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Bool(b) => f.debug_tuple("Bool").field(b).finish(),
      Self::Number(n) => f.debug_tuple("Number").field(n).finish(),
      Self::String(s) => f.debug_tuple("String").field(s).finish(),
    }
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Literal<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Bool(b) => fmt::Display::fmt(b, f),
      Self::Number(n) => fmt::Display::fmt(n, f),
      Self::String(s) => fmt::Display::fmt(s, f),
    }
  }
}

// ── Iterative cross-allocator `PartialEq` for `Expression` and `TypeName` ───────────────────────

enum EqET<'a, 'b, S, Span, A: Allocator, B: Allocator> {
  Expr(&'a Expression<S, Span, A>, &'b Expression<S, Span, B>),
  Type(&'a TypeName<S, Span, A>, &'b TypeName<S, Span, B>),
}

fn eq_opt_expr_box<'a, 'b, S, Span, A: Allocator, B: Allocator>(
  a: &'a Option<ExprBox<S, Span, A>>,
  b: &'b Option<ExprBox<S, Span, B>>,
  stack: &mut SmallStack<'a, EqET<'a, 'b, S, Span, A, B>, A>,
) -> bool {
  match (a, b) {
    (None, None) => true,
    (Some(x), Some(y)) => {
      stack.set_alloc(x.alloc());
      stack.push_or_panic(EqET::Expr(x.get(), y.get()));
      true
    }
    _ => false,
  }
}

fn eq_param_slices<'a, 'b, S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  xs: &'a [ParameterDeclaration<S, Span, A>],
  ys: &'b [ParameterDeclaration<S, Span, B>],
  alloc: &'a A,
  stack: &mut SmallStack<'a, EqET<'a, 'b, S, Span, A, B>, A>,
) -> bool {
  if xs.len() != ys.len() {
    return false;
  }
  stack.set_alloc(alloc);
  for (x, y) in xs.iter().zip(ys.iter()).rev() {
    if x.span != y.span || x.location != y.location || x.name != y.name {
      return false;
    }
    stack.push_or_panic(EqET::Type(&x.ty, &y.ty));
  }
  true
}

fn eq_named_slices<'a, 'b, S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  xs: &'a [NamedArgument<S, Span, A>],
  ys: &'b [NamedArgument<S, Span, B>],
  alloc: &'a A,
  stack: &mut SmallStack<'a, EqET<'a, 'b, S, Span, A, B>, A>,
) -> bool {
  if xs.len() != ys.len() {
    return false;
  }
  stack.set_alloc(alloc);
  for (x, y) in xs.iter().zip(ys.iter()).rev() {
    if x.span != y.span || x.name != y.name {
      return false;
    }
    stack.push_or_panic(EqET::Expr(&x.value, &y.value));
  }
  true
}

fn eq_call_args<'a, 'b, S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &'a CallArguments<S, Span, A>,
  b: &'b CallArguments<S, Span, B>,
  stack: &mut SmallStack<'a, EqET<'a, 'b, S, Span, A, B>, A>,
) -> bool {
  match (a, b) {
    (CallArguments::Positional(p1), CallArguments::Positional(p2)) => {
      if p1.span != p2.span || p1.args.len() != p2.args.len() {
        return false;
      }
      stack.set_alloc(p1.args.allocator());
      for (x, y) in p1.args.iter().zip(p2.args.iter()).rev() {
        stack.push_or_panic(EqET::Expr(x, y));
      }
      true
    }
    (CallArguments::Named(n1), CallArguments::Named(n2)) => {
      n1.span == n2.span && eq_named_slices(&n1.args, &n2.args, n1.args.allocator(), stack)
    }
    _ => false,
  }
}

fn eq_et_iter<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  first: EqET<'_, '_, S, Span, A, B>,
) -> bool {
  let mut stack = SmallStack::<EqET<'_, '_, S, Span, A, B>, A>::new();
  stack.push_or_panic(first);

  while let Some(item) = stack.pop() {
    match item {
      EqET::Expr(a, b) => match (a, b) {
        (Expression::Identifier(x), Expression::Identifier(y)) => {
          if x != y {
            return false;
          }
        }
        (Expression::Literal(x), Expression::Literal(y)) => {
          if x != y {
            return false;
          }
        }
        (Expression::ElementaryType(x), Expression::ElementaryType(y)) => {
          if x != y {
            return false;
          }
        }
        (Expression::Unary(x), Expression::Unary(y)) => {
          if x.span != y.span || x.op != y.op {
            return false;
          }
          stack.set_alloc(x.operand.alloc());
          stack.push_or_panic(EqET::Expr(x.operand.get(), y.operand.get()));
        }
        (Expression::Postfix(x), Expression::Postfix(y)) => {
          if x.span != y.span || x.op != y.op {
            return false;
          }
          stack.set_alloc(x.operand.alloc());
          stack.push_or_panic(EqET::Expr(x.operand.get(), y.operand.get()));
        }
        (Expression::Binary(x), Expression::Binary(y)) => {
          if x.span != y.span || x.op != y.op {
            return false;
          }
          stack.set_alloc(x.lhs.alloc());
          stack.push_or_panic(EqET::Expr(x.rhs.get(), y.rhs.get()));
          stack.push_or_panic(EqET::Expr(x.lhs.get(), y.lhs.get()));
        }
        (Expression::Assign(x), Expression::Assign(y)) => {
          if x.span != y.span || x.op != y.op {
            return false;
          }
          stack.set_alloc(x.lhs.alloc());
          stack.push_or_panic(EqET::Expr(x.rhs.get(), y.rhs.get()));
          stack.push_or_panic(EqET::Expr(x.lhs.get(), y.lhs.get()));
        }
        (Expression::Conditional(x), Expression::Conditional(y)) => {
          if x.span != y.span {
            return false;
          }
          stack.set_alloc(x.condition.alloc());
          stack.push_or_panic(EqET::Expr(x.else_branch.get(), y.else_branch.get()));
          stack.push_or_panic(EqET::Expr(x.then_branch.get(), y.then_branch.get()));
          stack.push_or_panic(EqET::Expr(x.condition.get(), y.condition.get()));
        }
        (Expression::Call(x), Expression::Call(y)) => {
          if x.span != y.span || !eq_call_args(&x.arguments, &y.arguments, &mut stack) {
            return false;
          }
          stack.set_alloc(x.callee.alloc());
          stack.push_or_panic(EqET::Expr(x.callee.get(), y.callee.get()));
        }
        (Expression::CallOptions(x), Expression::CallOptions(y)) => {
          if x.span != y.span
            || !eq_named_slices(&x.options, &y.options, x.options.allocator(), &mut stack)
          {
            return false;
          }
          stack.set_alloc(x.callee.alloc());
          stack.push_or_panic(EqET::Expr(x.callee.get(), y.callee.get()));
        }
        (Expression::MemberAccess(x), Expression::MemberAccess(y)) => {
          if x.span != y.span || x.member != y.member {
            return false;
          }
          stack.set_alloc(x.object.alloc());
          stack.push_or_panic(EqET::Expr(x.object.get(), y.object.get()));
        }
        (Expression::IndexAccess(x), Expression::IndexAccess(y)) => {
          if x.span != y.span || !eq_opt_expr_box(&x.index, &y.index, &mut stack) {
            return false;
          }
          stack.set_alloc(x.base.alloc());
          stack.push_or_panic(EqET::Expr(x.base.get(), y.base.get()));
        }
        (Expression::IndexRangeAccess(x), Expression::IndexRangeAccess(y)) => {
          if x.span != y.span
            || !eq_opt_expr_box(&x.end, &y.end, &mut stack)
            || !eq_opt_expr_box(&x.start, &y.start, &mut stack)
          {
            return false;
          }
          stack.set_alloc(x.base.alloc());
          stack.push_or_panic(EqET::Expr(x.base.get(), y.base.get()));
        }
        (Expression::New(x), Expression::New(y)) => {
          if x.span != y.span {
            return false;
          }
          stack.set_alloc(x.ty.alloc());
          stack.push_or_panic(EqET::Type(x.ty.get(), y.ty.get()));
        }
        (Expression::Tuple(x), Expression::Tuple(y)) => {
          if x.span != y.span || x.elements.len() != y.elements.len() {
            return false;
          }
          stack.set_alloc(x.elements.allocator());
          for (ex, ey) in x.elements.iter().zip(y.elements.iter()).rev() {
            match (ex, ey) {
              (None, None) => {}
              (Some(e1), Some(e2)) => stack.push_or_panic(EqET::Expr(e1, e2)),
              _ => return false,
            }
          }
        }
        (Expression::InlineArray(x), Expression::InlineArray(y)) => {
          if x.span != y.span || x.elements.len() != y.elements.len() {
            return false;
          }
          stack.set_alloc(x.elements.allocator());
          for (e1, e2) in x.elements.iter().zip(y.elements.iter()).rev() {
            stack.push_or_panic(EqET::Expr(e1, e2));
          }
        }
        _ => return false,
      },
      EqET::Type(a, b) => match (a, b) {
        (TypeName::Elementary(x), TypeName::Elementary(y)) => {
          if x != y {
            return false;
          }
        }
        (TypeName::UserDefined(x), TypeName::UserDefined(y)) => {
          if x != y {
            return false;
          }
        }
        (TypeName::Array(x), TypeName::Array(y)) => {
          if x.span != y.span || !eq_opt_expr_box(&x.length, &y.length, &mut stack) {
            return false;
          }
          stack.set_alloc(x.base.alloc());
          stack.push_or_panic(EqET::Type(x.base.get(), y.base.get()));
        }
        (TypeName::Mapping(x), TypeName::Mapping(y)) => {
          if x.span != y.span || x.key_name != y.key_name || x.value_name != y.value_name {
            return false;
          }
          stack.set_alloc(x.key_type.alloc());
          stack.push_or_panic(EqET::Type(x.value_type.get(), y.value_type.get()));
          stack.push_or_panic(EqET::Type(x.key_type.get(), y.key_type.get()));
        }
        (TypeName::Function(x), TypeName::Function(y)) => {
          if x.span != y.span || x.visibility != y.visibility || x.mutability != y.mutability {
            return false;
          }
          match (&x.returns, &y.returns) {
            (None, None) => {}
            (Some(r1), Some(r2)) => {
              if !eq_param_slices(r1, r2, r1.allocator(), &mut stack) {
                return false;
              }
            }
            _ => return false,
          }
          if !eq_param_slices(
            &x.parameters,
            &y.parameters,
            x.parameters.allocator(),
            &mut stack,
          ) {
            return false;
          }
        }
        _ => return false,
      },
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
    (Some(x), Some(y)) => eq_et_iter(EqET::Expr(x, y)),
    _ => false,
  }
}

fn eq_params<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &[ParameterDeclaration<S, Span, A>],
  b: &[ParameterDeclaration<S, Span, B>],
) -> bool {
  a.len() == b.len()
    && a.iter().zip(b.iter()).all(|(x, y)| {
      x.span == y.span
        && x.location == y.location
        && x.name == y.name
        && eq_et_iter(EqET::Type(&x.ty, &y.ty))
    })
}

fn eq_opt_params<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &Option<Vec<ParameterDeclaration<S, Span, A>, A>>,
  b: &Option<Vec<ParameterDeclaration<S, Span, B>, B>>,
) -> bool {
  match (a, b) {
    (None, None) => true,
    (Some(x), Some(y)) => eq_params(x, y),
    _ => false,
  }
}

fn eq_call_args_top<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &CallArguments<S, Span, A>,
  b: &CallArguments<S, Span, B>,
) -> bool {
  match (a, b) {
    (CallArguments::Positional(x), CallArguments::Positional(y)) => {
      x.span == y.span
        && x.args.len() == y.args.len()
        && x
          .args
          .iter()
          .zip(y.args.iter())
          .all(|(e1, e2)| eq_et_iter(EqET::Expr(e1, e2)))
    }
    (CallArguments::Named(x), CallArguments::Named(y)) => {
      x.span == y.span
        && x.args.len() == y.args.len()
        && x.args.iter().zip(y.args.iter()).all(|(n1, n2)| {
          n1.span == n2.span && n1.name == n2.name && eq_et_iter(EqET::Expr(&n1.value, &n2.value))
        })
    }
    _ => false,
  }
}

fn eq_var_decl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &VariableDeclaration<S, Span, A>,
  b: &VariableDeclaration<S, Span, B>,
) -> bool {
  a.span == b.span
    && a.location == b.location
    && a.name == b.name
    && eq_et_iter(EqET::Type(&a.ty, &b.ty))
}

fn eq_var_decl_stmt<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  a: &VariableDeclarationStatement<S, Span, A>,
  b: &VariableDeclarationStatement<S, Span, B>,
) -> bool {
  if a.span != b.span || !eq_opt_expr(&a.initializer, &b.initializer) {
    return false;
  }
  match (&a.target, &b.target) {
    (VariableDeclarationTarget::Single(x), VariableDeclarationTarget::Single(y)) => {
      eq_var_decl(x, y)
    }
    (VariableDeclarationTarget::Tuple(x), VariableDeclarationTarget::Tuple(y)) => {
      x.span == y.span
        && x.declarations.len() == y.declarations.len()
        && x
          .declarations
          .iter()
          .zip(y.declarations.iter())
          .all(|(d1, d2)| match (d1, d2) {
            (None, None) => true,
            (Some(v1), Some(v2)) => eq_var_decl(v1, v2),
            _ => false,
          })
    }
    _ => false,
  }
}

// ── Iterative cross-allocator `PartialEq` for `Statement` and `Block` ───────────────────────────

fn eq_stmt_iter<'a, S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>(
  first_a: &'a [Statement<S, Span, A>],
  first_b: &[Statement<S, Span, B>],
  alloc: Option<&'a A>,
) -> bool {
  let mut stack = SmallStack::<(&'a [Statement<S, Span, A>], &[Statement<S, Span, B>]), A>::new();
  if let Some(a) = alloc {
    stack.set_alloc(a);
  }
  if !first_a.is_empty() || !first_b.is_empty() {
    stack.push_or_panic((first_a, first_b));
  }

  while let Some((xs, ys)) = stack.pop() {
    if xs.len() != ys.len() {
      return false;
    }
    for (x, y) in xs.iter().zip(ys.iter()) {
      match (x, y) {
        (Statement::Break(a), Statement::Break(b)) => {
          if a != b {
            return false;
          }
        }
        (Statement::Continue(a), Statement::Continue(b)) => {
          if a != b {
            return false;
          }
        }
        (Statement::Throw(a), Statement::Throw(b)) => {
          if a != b {
            return false;
          }
        }
        (Statement::Placeholder(a), Statement::Placeholder(b)) => {
          if a != b {
            return false;
          }
        }
        (Statement::Expression(a), Statement::Expression(b)) => {
          if a.span != b.span || !eq_et_iter(EqET::Expr(&a.expression, &b.expression)) {
            return false;
          }
        }
        (Statement::Return(a), Statement::Return(b)) => {
          if a.span != b.span || !eq_opt_expr(&a.value, &b.value) {
            return false;
          }
        }
        (Statement::Emit(a), Statement::Emit(b)) => {
          if a.span != b.span || a.event != b.event || !eq_call_args_top(&a.arguments, &b.arguments)
          {
            return false;
          }
        }
        (Statement::Revert(a), Statement::Revert(b)) => {
          if a.span != b.span || a.error != b.error || !eq_call_args_top(&a.arguments, &b.arguments)
          {
            return false;
          }
        }
        (Statement::VariableDeclaration(a), Statement::VariableDeclaration(b)) => {
          if !eq_var_decl_stmt(a, b) {
            return false;
          }
        }
        (Statement::InlineAssembly(a), Statement::InlineAssembly(b)) => {
          if a.span != b.span
            || a.dialect != b.dialect
            || a.flags.as_slice() != b.flags.as_slice()
            || a.body != b.body
          {
            return false;
          }
        }
        (Statement::Block(a), Statement::Block(b)) => {
          if a.span != b.span
            || a.unchecked != b.unchecked
            || a.statements.len() != b.statements.len()
          {
            return false;
          }
          if !a.statements.is_empty() {
            stack.set_alloc(a.statements.allocator());
            stack.push_or_panic((&a.statements, &b.statements));
          }
        }
        (Statement::If(a), Statement::If(b)) => {
          if a.span != b.span || !eq_et_iter(EqET::Expr(&a.condition, &b.condition)) {
            return false;
          }
          stack.set_alloc(a.then_branch.alloc());
          match (&a.else_branch, &b.else_branch) {
            (None, None) => {}
            (Some(e1), Some(e2)) => {
              stack.push_or_panic((
                core::slice::from_ref(e1.get()),
                core::slice::from_ref(e2.get()),
              ));
            }
            _ => return false,
          }
          stack.push_or_panic((
            core::slice::from_ref(a.then_branch.get()),
            core::slice::from_ref(b.then_branch.get()),
          ));
        }
        (Statement::While(a), Statement::While(b)) => {
          if a.span != b.span || !eq_et_iter(EqET::Expr(&a.condition, &b.condition)) {
            return false;
          }
          stack.set_alloc(a.body.alloc());
          stack.push_or_panic((
            core::slice::from_ref(a.body.get()),
            core::slice::from_ref(b.body.get()),
          ));
        }
        (Statement::DoWhile(a), Statement::DoWhile(b)) => {
          if a.span != b.span || !eq_et_iter(EqET::Expr(&a.condition, &b.condition)) {
            return false;
          }
          stack.set_alloc(a.body.alloc());
          stack.push_or_panic((
            core::slice::from_ref(a.body.get()),
            core::slice::from_ref(b.body.get()),
          ));
        }
        (Statement::For(a), Statement::For(b)) => {
          if a.span != b.span
            || !match (&a.init, &b.init) {
              (None, None) => true,
              (Some(ForInit::VariableDeclaration(v1)), Some(ForInit::VariableDeclaration(v2))) => {
                eq_var_decl_stmt(v1, v2)
              }
              (Some(ForInit::Expression(e1)), Some(ForInit::Expression(e2))) => {
                eq_et_iter(EqET::Expr(e1, e2))
              }
              _ => false,
            }
            || !eq_opt_expr(&a.condition, &b.condition)
            || !eq_opt_expr(&a.post, &b.post)
          {
            return false;
          }
          stack.set_alloc(a.body.alloc());
          stack.push_or_panic((
            core::slice::from_ref(a.body.get()),
            core::slice::from_ref(b.body.get()),
          ));
        }
        (Statement::Try(a), Statement::Try(b)) => {
          if a.span != b.span
            || !eq_et_iter(EqET::Expr(&a.expression, &b.expression))
            || !eq_opt_params(&a.returns, &b.returns)
            || a.body.span != b.body.span
            || a.body.unchecked != b.body.unchecked
            || a.body.statements.len() != b.body.statements.len()
            || a.catches.len() != b.catches.len()
          {
            return false;
          }
          stack.set_alloc(a.catches.allocator());
          for (c1, c2) in a.catches.iter().zip(b.catches.iter()).rev() {
            if c1.span != c2.span
              || c1.error_name != c2.error_name
              || !eq_opt_params(&c1.parameters, &c2.parameters)
              || c1.body.span != c2.body.span
              || c1.body.unchecked != c2.body.unchecked
              || c1.body.statements.len() != c2.body.statements.len()
            {
              return false;
            }
            if !c1.body.statements.is_empty() {
              stack.push_or_panic((&c1.body.statements, &c2.body.statements));
            }
          }
          if !a.body.statements.is_empty() {
            stack.push_or_panic((&a.body.statements, &b.body.statements));
          }
        }
        _ => return false,
      }
    }
  }
  true
}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator>
  PartialEq<ParameterDeclaration<S, Span, B>> for ParameterDeclaration<S, Span, A>
{
  fn eq(&self, other: &ParameterDeclaration<S, Span, B>) -> bool {
    self.span == other.span
      && self.location == other.location
      && self.name == other.name
      && eq_et_iter(EqET::Type(&self.ty, &other.ty))
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for ParameterDeclaration<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<CallArguments<S, Span, B>>
  for CallArguments<S, Span, A>
{
  fn eq(&self, other: &CallArguments<S, Span, B>) -> bool {
    eq_call_args_top(self, other)
  }
}

impl<S: Eq, Span: Eq, A: Allocator> Eq for CallArguments<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<TypeName<S, Span, B>>
  for TypeName<S, Span, A>
{
  /// Compares two type names iteratively across allocators.
  ///
  /// Uses a 32-slot inline stack and spills into `&A` (never the global heap).
  ///
  /// # Panics
  ///
  /// Panics if `A` refuses memory when spilling at nesting depth above 32.
  fn eq(&self, other: &TypeName<S, Span, B>) -> bool {
    eq_et_iter(EqET::Type(self, other))
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for TypeName<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Expression<S, Span, B>>
  for Expression<S, Span, A>
{
  /// Compares two expressions iteratively across allocators.
  ///
  /// Uses a 32-slot inline stack and spills into `&A` (never the global heap).
  ///
  /// # Panics
  ///
  /// Panics if `A` refuses memory when spilling at nesting depth above 32.
  fn eq(&self, other: &Expression<S, Span, B>) -> bool {
    eq_et_iter(EqET::Expr(self, other))
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Expression<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Block<S, Span, B>>
  for Block<S, Span, A>
{
  /// Compares two blocks iteratively across allocators.
  ///
  /// Uses a 32-slot inline stack and spills into `&A` (never the global heap).
  ///
  /// # Panics
  ///
  /// Panics if `A` refuses memory when spilling at nesting depth above 32.
  fn eq(&self, other: &Block<S, Span, B>) -> bool {
    self.span == other.span
      && self.unchecked == other.unchecked
      && self.statements.len() == other.statements.len()
      && eq_stmt_iter(
        &self.statements,
        &other.statements,
        Some(self.statements.allocator()),
      )
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Block<S, Span, A> {}

impl<S: PartialEq, Span: PartialEq, A: Allocator, B: Allocator> PartialEq<Statement<S, Span, B>>
  for Statement<S, Span, A>
{
  /// Compares two statements iteratively across allocators.
  ///
  /// Uses a 32-slot inline stack and spills into `&A` (never the global heap).
  ///
  /// # Panics
  ///
  /// Panics if `A` refuses memory when spilling at nesting depth above 32.
  fn eq(&self, other: &Statement<S, Span, B>) -> bool {
    eq_stmt_iter(
      core::slice::from_ref(self),
      core::slice::from_ref(other),
      None,
    )
  }
}
impl<S: Eq, Span: Eq, A: Allocator> Eq for Statement<S, Span, A> {}

// ── Iterative `Display` ─────────────────────────────────────────────────────────────────────────

enum DispET<'a, S, Span, A: Allocator> {
  Text(&'static str),
  Expr(&'a Expression<S, Span, A>),
  Type(&'a TypeName<S, Span, A>),
  Param(&'a ParameterDeclaration<S, Span, A>),
  Named(&'a NamedArgument<S, Span, A>),
  Ident(&'a Identifier<S, Span>),
  Vis(Visibility),
  Mut(StateMutability),
  BinOp(BinaryOp),
  AssignOp(AssignOp),
  PostfixOp(PostfixOp),
}

fn push_call_args_disp<'a, S, Span, A: Allocator>(
  args: &'a CallArguments<S, Span, A>,
  stack: &mut SmallStack<'a, DispET<'a, S, Span, A>, A>,
) -> fmt::Result {
  match args {
    CallArguments::Positional(p) => {
      stack.set_alloc(p.args.allocator());
      stack.push_fmt(DispET::Text(")"))?;
      for (i, arg) in p.args.iter().enumerate().rev() {
        stack.push_fmt(DispET::Expr(arg))?;
        if i > 0 {
          stack.push_fmt(DispET::Text(", "))?;
        }
      }
      stack.push_fmt(DispET::Text("("))
    }
    CallArguments::Named(n) => {
      stack.set_alloc(n.args.allocator());
      stack.push_fmt(DispET::Text("})"))?;
      for (i, arg) in n.args.iter().enumerate().rev() {
        stack.push_fmt(DispET::Named(arg))?;
        if i > 0 {
          stack.push_fmt(DispET::Text(", "))?;
        }
      }
      stack.push_fmt(DispET::Text("({"))
    }
  }
}

fn fmt_et_display<S: fmt::Display, Span, A: Allocator>(
  first: DispET<'_, S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  let mut stack = SmallStack::<DispET<'_, S, Span, A>, A>::new();
  stack.push_fmt(first)?;

  while let Some(step) = stack.pop() {
    match step {
      DispET::Text(s) => f.write_str(s)?,
      DispET::Ident(id) => fmt::Display::fmt(id, f)?,
      DispET::Vis(v) => fmt::Display::fmt(&v, f)?,
      DispET::Mut(m) => fmt::Display::fmt(&m, f)?,
      DispET::BinOp(op) => write!(f, " {op} ")?,
      DispET::AssignOp(op) => write!(f, " {op} ")?,
      DispET::PostfixOp(op) => fmt::Display::fmt(&op, f)?,
      DispET::Named(arg) => {
        write!(f, "{}: ", arg.name)?;
        stack.push_fmt(DispET::Expr(&arg.value))?;
      }
      DispET::Param(p) => {
        if let Some(name) = &p.name {
          stack.push_fmt(DispET::Ident(name))?;
          stack.push_fmt(DispET::Text(" "))?;
        }
        if let Some(loc) = &p.location {
          let loc_str = match loc.data() {
            DataLocation::Memory => " memory",
            DataLocation::Storage => " storage",
            DataLocation::Calldata => " calldata",
            DataLocation::Transient => " transient",
          };
          stack.push_fmt(DispET::Text(loc_str))?;
        }
        stack.push_fmt(DispET::Type(&p.ty))?;
      }
      DispET::Type(t) => match t {
        TypeName::Elementary(e) => fmt::Display::fmt(e, f)?,
        TypeName::UserDefined(p) => fmt::Display::fmt(p, f)?,
        TypeName::Array(a) => {
          stack.set_alloc(a.base.alloc());
          stack.push_fmt(DispET::Text("]"))?;
          if let Some(len) = &a.length {
            stack.push_fmt(DispET::Expr(len.get()))?;
          }
          stack.push_fmt(DispET::Text("["))?;
          stack.push_fmt(DispET::Type(a.base.get()))?;
        }
        TypeName::Mapping(m) => {
          stack.set_alloc(m.key_type.alloc());
          f.write_str("mapping(")?;
          stack.push_fmt(DispET::Text(")"))?;
          if let Some(vn) = &m.value_name {
            stack.push_fmt(DispET::Ident(vn))?;
            stack.push_fmt(DispET::Text(" "))?;
          }
          stack.push_fmt(DispET::Type(m.value_type.get()))?;
          stack.push_fmt(DispET::Text(" => "))?;
          if let Some(kn) = &m.key_name {
            stack.push_fmt(DispET::Ident(kn))?;
            stack.push_fmt(DispET::Text(" "))?;
          }
          stack.push_fmt(DispET::Type(m.key_type.get()))?;
        }
        TypeName::Function(ft) => {
          stack.set_alloc(ft.parameters.allocator());
          f.write_str("function(")?;
          if let Some(rets) = &ft.returns {
            stack.push_fmt(DispET::Text(")"))?;
            for (i, p) in rets.iter().enumerate().rev() {
              stack.push_fmt(DispET::Param(p))?;
              if i > 0 {
                stack.push_fmt(DispET::Text(", "))?;
              }
            }
            stack.push_fmt(DispET::Text(" returns ("))?;
          }
          if let Some(m) = &ft.mutability {
            stack.push_fmt(DispET::Mut(*m.data()))?;
            stack.push_fmt(DispET::Text(" "))?;
          }
          if let Some(v) = &ft.visibility {
            stack.push_fmt(DispET::Vis(*v.data()))?;
            stack.push_fmt(DispET::Text(" "))?;
          }
          stack.push_fmt(DispET::Text(")"))?;
          for (i, p) in ft.parameters.iter().enumerate().rev() {
            stack.push_fmt(DispET::Param(p))?;
            if i > 0 {
              stack.push_fmt(DispET::Text(", "))?;
            }
          }
        }
      },
      DispET::Expr(e) => match e {
        Expression::Identifier(id) => fmt::Display::fmt(id, f)?,
        Expression::Literal(lit) => fmt::Display::fmt(lit, f)?,
        Expression::ElementaryType(et) => fmt::Display::fmt(et, f)?,
        Expression::Unary(u) => {
          stack.set_alloc(u.operand.alloc());
          fmt::Display::fmt(u.op.data(), f)?;
          if *u.op.data() == UnaryOp::Delete {
            f.write_str(" ")?;
          }
          stack.push_fmt(DispET::Expr(u.operand.get()))?;
        }
        Expression::Postfix(p) => {
          stack.set_alloc(p.operand.alloc());
          stack.push_fmt(DispET::PostfixOp(*p.op.data()))?;
          stack.push_fmt(DispET::Expr(p.operand.get()))?;
        }
        Expression::Binary(b) => {
          stack.set_alloc(b.lhs.alloc());
          stack.push_fmt(DispET::Expr(b.rhs.get()))?;
          stack.push_fmt(DispET::BinOp(*b.op.data()))?;
          stack.push_fmt(DispET::Expr(b.lhs.get()))?;
        }
        Expression::Assign(a) => {
          stack.set_alloc(a.lhs.alloc());
          stack.push_fmt(DispET::Expr(a.rhs.get()))?;
          stack.push_fmt(DispET::AssignOp(*a.op.data()))?;
          stack.push_fmt(DispET::Expr(a.lhs.get()))?;
        }
        Expression::Conditional(c) => {
          stack.set_alloc(c.condition.alloc());
          stack.push_fmt(DispET::Expr(c.else_branch.get()))?;
          stack.push_fmt(DispET::Text(" : "))?;
          stack.push_fmt(DispET::Expr(c.then_branch.get()))?;
          stack.push_fmt(DispET::Text(" ? "))?;
          stack.push_fmt(DispET::Expr(c.condition.get()))?;
        }
        Expression::Call(c) => {
          stack.set_alloc(c.callee.alloc());
          push_call_args_disp(&c.arguments, &mut stack)?;
          stack.push_fmt(DispET::Expr(c.callee.get()))?;
        }
        Expression::CallOptions(o) => {
          stack.set_alloc(o.callee.alloc());
          stack.push_fmt(DispET::Text("}"))?;
          for (i, opt) in o.options.iter().enumerate().rev() {
            stack.push_fmt(DispET::Named(opt))?;
            if i > 0 {
              stack.push_fmt(DispET::Text(", "))?;
            }
          }
          stack.push_fmt(DispET::Text("{"))?;
          stack.push_fmt(DispET::Expr(o.callee.get()))?;
        }
        Expression::MemberAccess(m) => {
          stack.set_alloc(m.object.alloc());
          stack.push_fmt(DispET::Ident(&m.member))?;
          stack.push_fmt(DispET::Text("."))?;
          stack.push_fmt(DispET::Expr(m.object.get()))?;
        }
        Expression::IndexAccess(ia) => {
          stack.set_alloc(ia.base.alloc());
          stack.push_fmt(DispET::Text("]"))?;
          if let Some(idx) = &ia.index {
            stack.push_fmt(DispET::Expr(idx.get()))?;
          }
          stack.push_fmt(DispET::Text("["))?;
          stack.push_fmt(DispET::Expr(ia.base.get()))?;
        }
        Expression::IndexRangeAccess(r) => {
          stack.set_alloc(r.base.alloc());
          stack.push_fmt(DispET::Text("]"))?;
          if let Some(end) = &r.end {
            stack.push_fmt(DispET::Expr(end.get()))?;
          }
          stack.push_fmt(DispET::Text(":"))?;
          if let Some(start) = &r.start {
            stack.push_fmt(DispET::Expr(start.get()))?;
          }
          stack.push_fmt(DispET::Text("["))?;
          stack.push_fmt(DispET::Expr(r.base.get()))?;
        }
        Expression::New(n) => {
          stack.set_alloc(n.ty.alloc());
          f.write_str("new ")?;
          stack.push_fmt(DispET::Type(n.ty.get()))?;
        }
        Expression::Tuple(t) => {
          stack.set_alloc(t.elements.allocator());
          f.write_str("(")?;
          stack.push_fmt(DispET::Text(")"))?;
          for (i, slot) in t.elements.iter().enumerate().rev() {
            if let Some(e) = slot {
              stack.push_fmt(DispET::Expr(e))?;
            }
            if i > 0 {
              stack.push_fmt(DispET::Text(", "))?;
            }
          }
        }
        Expression::InlineArray(a) => {
          stack.set_alloc(a.elements.allocator());
          f.write_str("[")?;
          stack.push_fmt(DispET::Text("]"))?;
          for (i, e) in a.elements.iter().enumerate().rev() {
            stack.push_fmt(DispET::Expr(e))?;
            if i > 0 {
              stack.push_fmt(DispET::Text(", "))?;
            }
          }
        }
      },
    }
  }
  Ok(())
}

fn fmt_params_display<S: fmt::Display, Span, A: Allocator>(
  params: &[ParameterDeclaration<S, Span, A>],
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  f.write_str("(")?;
  for (i, p) in params.iter().enumerate() {
    if i > 0 {
      f.write_str(", ")?;
    }
    fmt_et_display(DispET::Param(p), f)?;
  }
  f.write_str(")")
}

fn fmt_var_decl_display<S: fmt::Display, Span, A: Allocator>(
  v: &VariableDeclaration<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  fmt_et_display(DispET::Type(&v.ty), f)?;
  if let Some(loc) = &v.location {
    write!(f, " {}", loc.data())?;
  }
  write!(f, " {}", v.name)
}

fn fmt_var_decl_stmt_display<S: fmt::Display, Span, A: Allocator>(
  v: &VariableDeclarationStatement<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  match &v.target {
    VariableDeclarationTarget::Single(d) => fmt_var_decl_display(d, f)?,
    VariableDeclarationTarget::Tuple(t) => {
      f.write_str("(")?;
      for (i, slot) in t.declarations.iter().enumerate() {
        if i > 0 {
          f.write_str(", ")?;
        }
        if let Some(d) = slot {
          fmt_var_decl_display(d, f)?;
        }
      }
      f.write_str(")")?;
    }
  }
  if let Some(init) = &v.initializer {
    f.write_str(" = ")?;
    fmt_et_display(DispET::Expr(init), f)?;
  }
  Ok(())
}

fn fmt_call_args_display<S: fmt::Display, Span, A: Allocator>(
  args: &CallArguments<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  match args {
    CallArguments::Positional(p) => {
      f.write_str("(")?;
      for (i, arg) in p.args.iter().enumerate() {
        if i > 0 {
          f.write_str(", ")?;
        }
        fmt_et_display(DispET::Expr(arg), f)?;
      }
      f.write_str(")")
    }
    CallArguments::Named(n) => {
      f.write_str("({")?;
      for (i, arg) in n.args.iter().enumerate() {
        if i > 0 {
          f.write_str(", ")?;
        }
        write!(f, "{}: ", arg.name)?;
        fmt_et_display(DispET::Expr(&arg.value), f)?;
      }
      f.write_str("})")
    }
  }
}

enum DispStmt<'a, S, Span, A: Allocator> {
  Text(&'static str),
  Block(&'a Block<S, Span, A>),
  Stmt(&'a Statement<S, Span, A>),
  Expr(&'a Expression<S, Span, A>),
  Catch(&'a CatchClause<S, Span, A>),
}

fn fmt_stmt_display<S: fmt::Display, Span, A: Allocator>(
  first: DispStmt<'_, S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  let mut stack = SmallStack::<DispStmt<'_, S, Span, A>, A>::new();
  stack.push_fmt(first)?;

  while let Some(step) = stack.pop() {
    match step {
      DispStmt::Text(s) => f.write_str(s)?,
      DispStmt::Expr(e) => fmt_et_display(DispET::Expr(e), f)?,
      DispStmt::Block(b) => {
        if b.unchecked {
          f.write_str("unchecked ")?;
        }
        if b.statements.is_empty() {
          f.write_str("{}")?;
        } else {
          stack.set_alloc(b.statements.allocator());
          f.write_str("{ ")?;
          stack.push_fmt(DispStmt::Text(" }"))?;
          for (i, st) in b.statements.iter().enumerate().rev() {
            stack.push_fmt(DispStmt::Stmt(st))?;
            if i > 0 {
              stack.push_fmt(DispStmt::Text(" "))?;
            }
          }
        }
      }
      DispStmt::Catch(c) => {
        f.write_str("catch")?;
        if let Some(name) = &c.error_name {
          write!(f, " {name}")?;
        }
        if let Some(params) = &c.parameters {
          if c.error_name.is_none() {
            f.write_str(" ")?;
          }
          fmt_params_display(params, f)?;
        }
        f.write_str(" ")?;
        stack.set_alloc(c.body.statements.allocator());
        stack.push_fmt(DispStmt::Block(&c.body))?;
      }
      DispStmt::Stmt(st) => match st {
        Statement::Break(b) => fmt::Display::fmt(b, f)?,
        Statement::Continue(c) => fmt::Display::fmt(c, f)?,
        Statement::Throw(t) => fmt::Display::fmt(t, f)?,
        Statement::Placeholder(p) => fmt::Display::fmt(p, f)?,
        Statement::Block(b) => {
          stack.set_alloc(b.statements.allocator());
          stack.push_fmt(DispStmt::Block(b))?;
        }
        Statement::Expression(e) => {
          fmt_et_display(DispET::Expr(&e.expression), f)?;
          f.write_str(";")?;
        }
        Statement::Return(r) => {
          f.write_str("return")?;
          if let Some(val) = &r.value {
            f.write_str(" ")?;
            fmt_et_display(DispET::Expr(val), f)?;
          }
          f.write_str(";")?;
        }
        Statement::Emit(e) => {
          write!(f, "emit {}", e.event)?;
          fmt_call_args_display(&e.arguments, f)?;
          f.write_str(";")?;
        }
        Statement::Revert(r) => {
          write!(f, "revert {}", r.error)?;
          fmt_call_args_display(&r.arguments, f)?;
          f.write_str(";")?;
        }
        Statement::VariableDeclaration(v) => {
          fmt_var_decl_stmt_display(v, f)?;
          f.write_str(";")?;
        }
        Statement::InlineAssembly(a) => {
          f.write_str("assembly ")?;
          if let Some(d) = &a.dialect {
            write!(f, "{} ", d.data().source_ref())?;
          }
          if !a.flags.is_empty() {
            f.write_str("(")?;
            for (i, flag) in a.flags.iter().enumerate() {
              if i > 0 {
                f.write_str(", ")?;
              }
              fmt::Display::fmt(flag.data().source_ref(), f)?;
            }
            f.write_str(") ")?;
          }
          fmt::Display::fmt(&a.body, f)?;
        }
        Statement::If(s) => {
          stack.set_alloc(s.then_branch.alloc());
          f.write_str("if (")?;
          if let Some(els) = &s.else_branch {
            stack.push_fmt(DispStmt::Stmt(els.get()))?;
            stack.push_fmt(DispStmt::Text(" else "))?;
          }
          stack.push_fmt(DispStmt::Stmt(s.then_branch.get()))?;
          stack.push_fmt(DispStmt::Text(") "))?;
          stack.push_fmt(DispStmt::Expr(&s.condition))?;
        }
        Statement::While(s) => {
          stack.set_alloc(s.body.alloc());
          f.write_str("while (")?;
          stack.push_fmt(DispStmt::Stmt(s.body.get()))?;
          stack.push_fmt(DispStmt::Text(") "))?;
          stack.push_fmt(DispStmt::Expr(&s.condition))?;
        }
        Statement::DoWhile(s) => {
          stack.set_alloc(s.body.alloc());
          f.write_str("do ")?;
          stack.push_fmt(DispStmt::Text(");"))?;
          stack.push_fmt(DispStmt::Expr(&s.condition))?;
          stack.push_fmt(DispStmt::Text(" while ("))?;
          stack.push_fmt(DispStmt::Stmt(s.body.get()))?;
        }
        Statement::For(s) => {
          stack.set_alloc(s.body.alloc());
          f.write_str("for (")?;
          if let Some(init) = &s.init {
            match init {
              ForInit::VariableDeclaration(v) => fmt_var_decl_stmt_display(v, f)?,
              ForInit::Expression(e) => fmt_et_display(DispET::Expr(e), f)?,
            }
          }
          f.write_str(";")?;
          if let Some(cond) = &s.condition {
            f.write_str(" ")?;
            fmt_et_display(DispET::Expr(cond), f)?;
          }
          f.write_str(";")?;
          if let Some(post) = &s.post {
            f.write_str(" ")?;
            fmt_et_display(DispET::Expr(post), f)?;
          }
          f.write_str(") ")?;
          stack.push_fmt(DispStmt::Stmt(s.body.get()))?;
        }
        Statement::Try(s) => {
          stack.set_alloc(s.catches.allocator());
          f.write_str("try ")?;
          fmt_et_display(DispET::Expr(&s.expression), f)?;
          if let Some(rets) = &s.returns {
            f.write_str(" returns ")?;
            fmt_params_display(rets, f)?;
          }
          f.write_str(" ")?;
          for c in s.catches.iter().rev() {
            stack.push_fmt(DispStmt::Catch(c))?;
            stack.push_fmt(DispStmt::Text(" "))?;
          }
          stack.push_fmt(DispStmt::Block(&s.body))?;
        }
      },
    }
  }
  Ok(())
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for ParameterDeclaration<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_et_display(DispET::Param(self), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for CallArguments<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_call_args_display(self, f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for TypeName<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_et_display(DispET::Type(self), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Expression<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_et_display(DispET::Expr(self), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Block<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_stmt_display(DispStmt::Block(self), f)
  }
}

impl<S: fmt::Display, Span, A: Allocator> fmt::Display for Statement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_stmt_display(DispStmt::Stmt(self), f)
  }
}

// ── Iterative `Debug` ───────────────────────────────────────────────────────────────────────────

enum DebugET<'a, S, Span, A: Allocator> {
  Text(&'static str),
  Expr(&'a Expression<S, Span, A>),
  Type(&'a TypeName<S, Span, A>),
  Param(&'a ParameterDeclaration<S, Span, A>),
  Named(&'a NamedArgument<S, Span, A>),
}

fn push_call_args_debug<'a, S, Span, A: Allocator>(
  args: &'a CallArguments<S, Span, A>,
  stack: &mut SmallStack<'a, DebugET<'a, S, Span, A>, A>,
) -> fmt::Result {
  match args {
    CallArguments::Positional(p) => {
      stack.set_alloc(p.args.allocator());
      stack.push_fmt(DebugET::Text("])"))?;
      for (i, arg) in p.args.iter().enumerate().rev() {
        stack.push_fmt(DebugET::Expr(arg))?;
        if i > 0 {
          stack.push_fmt(DebugET::Text(", "))?;
        }
      }
      stack.push_fmt(DebugET::Text("Positional(["))
    }
    CallArguments::Named(n) => {
      stack.set_alloc(n.args.allocator());
      stack.push_fmt(DebugET::Text("])"))?;
      for (i, arg) in n.args.iter().enumerate().rev() {
        stack.push_fmt(DebugET::Named(arg))?;
        if i > 0 {
          stack.push_fmt(DebugET::Text(", "))?;
        }
      }
      stack.push_fmt(DebugET::Text("Named(["))
    }
  }
}

fn fmt_et_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  first: DebugET<'_, S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  let mut stack = SmallStack::<DebugET<'_, S, Span, A>, A>::new();
  stack.push_fmt(first)?;

  while let Some(step) = stack.pop() {
    match step {
      DebugET::Text(s) => f.write_str(s)?,
      DebugET::Named(n) => {
        write!(
          f,
          "NamedArgument {{ span: {:?}, name: {:?}, value: ",
          n.span, n.name
        )?;
        stack.push_fmt(DebugET::Text(" }"))?;
        stack.push_fmt(DebugET::Expr(&n.value))?;
      }
      DebugET::Param(p) => {
        write!(
          f,
          "ParameterDeclaration {{ span: {:?}, location: {:?}, name: {:?}, ty: ",
          p.span, p.location, p.name
        )?;
        stack.push_fmt(DebugET::Text(" }"))?;
        stack.push_fmt(DebugET::Type(&p.ty))?;
      }
      DebugET::Type(t) => match t {
        TypeName::Elementary(e) => write!(f, "Elementary({e:?})")?,
        TypeName::UserDefined(p) => write!(f, "UserDefined({p:?})")?,
        TypeName::Array(a) => {
          stack.set_alloc(a.base.alloc());
          write!(f, "Array(ArrayTypeName {{ span: {:?}, base: ", a.span)?;
          stack.push_fmt(DebugET::Text(" })"))?;
          if let Some(len) = &a.length {
            stack.push_fmt(DebugET::Text(")"))?;
            stack.push_fmt(DebugET::Expr(len.get()))?;
            stack.push_fmt(DebugET::Text(", length: Some("))?;
          } else {
            stack.push_fmt(DebugET::Text(", length: None"))?;
          }
          stack.push_fmt(DebugET::Type(a.base.get()))?;
        }
        TypeName::Mapping(m) => {
          stack.set_alloc(m.key_type.alloc());
          write!(
            f,
            "Mapping(MappingTypeName {{ span: {:?}, key_name: {:?}, value_name: {:?}, key_type: ",
            m.span, m.key_name, m.value_name
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          stack.push_fmt(DebugET::Type(m.value_type.get()))?;
          stack.push_fmt(DebugET::Text(", value_type: "))?;
          stack.push_fmt(DebugET::Type(m.key_type.get()))?;
        }
        TypeName::Function(ft) => {
          stack.set_alloc(ft.parameters.allocator());
          write!(
            f,
            "Function(FunctionTypeName {{ span: {:?}, visibility: {:?}, mutability: {:?}, parameters: [",
            ft.span, ft.visibility, ft.mutability
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          if let Some(rets) = &ft.returns {
            stack.push_fmt(DebugET::Text("])"))?;
            for (i, p) in rets.iter().enumerate().rev() {
              stack.push_fmt(DebugET::Param(p))?;
              if i > 0 {
                stack.push_fmt(DebugET::Text(", "))?;
              }
            }
            stack.push_fmt(DebugET::Text("], returns: Some(["))?;
          } else {
            stack.push_fmt(DebugET::Text("], returns: None"))?;
          }
          for (i, p) in ft.parameters.iter().enumerate().rev() {
            stack.push_fmt(DebugET::Param(p))?;
            if i > 0 {
              stack.push_fmt(DebugET::Text(", "))?;
            }
          }
        }
      },
      DebugET::Expr(e) => match e {
        Expression::Identifier(id) => write!(f, "Identifier({id:?})")?,
        Expression::Literal(lit) => write!(f, "Literal({lit:?})")?,
        Expression::ElementaryType(et) => write!(f, "ElementaryType({et:?})")?,
        Expression::Unary(u) => {
          stack.set_alloc(u.operand.alloc());
          write!(
            f,
            "Unary(UnaryExpression {{ span: {:?}, op: {:?}, operand: ",
            u.span, u.op
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          stack.push_fmt(DebugET::Expr(u.operand.get()))?;
        }
        Expression::Postfix(p) => {
          stack.set_alloc(p.operand.alloc());
          write!(
            f,
            "Postfix(PostfixExpression {{ span: {:?}, op: {:?}, operand: ",
            p.span, p.op
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          stack.push_fmt(DebugET::Expr(p.operand.get()))?;
        }
        Expression::Binary(b) => {
          stack.set_alloc(b.lhs.alloc());
          write!(
            f,
            "Binary(BinaryExpression {{ span: {:?}, op: {:?}, lhs: ",
            b.span, b.op
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          stack.push_fmt(DebugET::Expr(b.rhs.get()))?;
          stack.push_fmt(DebugET::Text(", rhs: "))?;
          stack.push_fmt(DebugET::Expr(b.lhs.get()))?;
        }
        Expression::Assign(a) => {
          stack.set_alloc(a.lhs.alloc());
          write!(
            f,
            "Assign(AssignExpression {{ span: {:?}, op: {:?}, lhs: ",
            a.span, a.op
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          stack.push_fmt(DebugET::Expr(a.rhs.get()))?;
          stack.push_fmt(DebugET::Text(", rhs: "))?;
          stack.push_fmt(DebugET::Expr(a.lhs.get()))?;
        }
        Expression::Conditional(c) => {
          stack.set_alloc(c.condition.alloc());
          write!(
            f,
            "Conditional(ConditionalExpression {{ span: {:?}, condition: ",
            c.span
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          stack.push_fmt(DebugET::Expr(c.else_branch.get()))?;
          stack.push_fmt(DebugET::Text(", else_branch: "))?;
          stack.push_fmt(DebugET::Expr(c.then_branch.get()))?;
          stack.push_fmt(DebugET::Text(", then_branch: "))?;
          stack.push_fmt(DebugET::Expr(c.condition.get()))?;
        }
        Expression::Call(c) => {
          stack.set_alloc(c.callee.alloc());
          write!(f, "Call(CallExpression {{ span: {:?}, callee: ", c.span)?;
          stack.push_fmt(DebugET::Text(" })"))?;
          push_call_args_debug(&c.arguments, &mut stack)?;
          stack.push_fmt(DebugET::Text(", arguments: "))?;
          stack.push_fmt(DebugET::Expr(c.callee.get()))?;
        }
        Expression::CallOptions(o) => {
          stack.set_alloc(o.callee.alloc());
          write!(
            f,
            "CallOptions(CallOptionsExpression {{ span: {:?}, callee: ",
            o.span
          )?;
          stack.push_fmt(DebugET::Text("] })"))?;
          for (i, opt) in o.options.iter().enumerate().rev() {
            stack.push_fmt(DebugET::Named(opt))?;
            if i > 0 {
              stack.push_fmt(DebugET::Text(", "))?;
            }
          }
          stack.push_fmt(DebugET::Text(", options: ["))?;
          stack.push_fmt(DebugET::Expr(o.callee.get()))?;
        }
        Expression::MemberAccess(m) => {
          stack.set_alloc(m.object.alloc());
          write!(
            f,
            "MemberAccess(MemberAccessExpression {{ span: {:?}, member: {:?}, object: ",
            m.span, m.member
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          stack.push_fmt(DebugET::Expr(m.object.get()))?;
        }
        Expression::IndexAccess(ia) => {
          stack.set_alloc(ia.base.alloc());
          write!(
            f,
            "IndexAccess(IndexAccessExpression {{ span: {:?}, base: ",
            ia.span
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          if let Some(idx) = &ia.index {
            stack.push_fmt(DebugET::Text(")"))?;
            stack.push_fmt(DebugET::Expr(idx.get()))?;
            stack.push_fmt(DebugET::Text(", index: Some("))?;
          } else {
            stack.push_fmt(DebugET::Text(", index: None"))?;
          }
          stack.push_fmt(DebugET::Expr(ia.base.get()))?;
        }
        Expression::IndexRangeAccess(r) => {
          stack.set_alloc(r.base.alloc());
          write!(
            f,
            "IndexRangeAccess(IndexRangeAccessExpression {{ span: {:?}, base: ",
            r.span
          )?;
          stack.push_fmt(DebugET::Text(" })"))?;
          if let Some(end) = &r.end {
            stack.push_fmt(DebugET::Text(")"))?;
            stack.push_fmt(DebugET::Expr(end.get()))?;
            stack.push_fmt(DebugET::Text(", end: Some("))?;
          } else {
            stack.push_fmt(DebugET::Text(", end: None"))?;
          }
          if let Some(start) = &r.start {
            stack.push_fmt(DebugET::Text(")"))?;
            stack.push_fmt(DebugET::Expr(start.get()))?;
            stack.push_fmt(DebugET::Text(", start: Some("))?;
          } else {
            stack.push_fmt(DebugET::Text(", start: None"))?;
          }
          stack.push_fmt(DebugET::Expr(r.base.get()))?;
        }
        Expression::New(n) => {
          stack.set_alloc(n.ty.alloc());
          write!(f, "New(NewExpression {{ span: {:?}, ty: ", n.span)?;
          stack.push_fmt(DebugET::Text(" })"))?;
          stack.push_fmt(DebugET::Type(n.ty.get()))?;
        }
        Expression::Tuple(t) => {
          stack.set_alloc(t.elements.allocator());
          write!(
            f,
            "Tuple(TupleExpression {{ span: {:?}, elements: [",
            t.span
          )?;
          stack.push_fmt(DebugET::Text("] })"))?;
          for (i, slot) in t.elements.iter().enumerate().rev() {
            if let Some(e) = slot {
              stack.push_fmt(DebugET::Text(")"))?;
              stack.push_fmt(DebugET::Expr(e))?;
              stack.push_fmt(DebugET::Text("Some("))?;
            } else {
              stack.push_fmt(DebugET::Text("None"))?;
            }
            if i > 0 {
              stack.push_fmt(DebugET::Text(", "))?;
            }
          }
        }
        Expression::InlineArray(a) => {
          stack.set_alloc(a.elements.allocator());
          write!(
            f,
            "InlineArray(InlineArrayExpression {{ span: {:?}, elements: [",
            a.span
          )?;
          stack.push_fmt(DebugET::Text("] })"))?;
          for (i, e) in a.elements.iter().enumerate().rev() {
            stack.push_fmt(DebugET::Expr(e))?;
            if i > 0 {
              stack.push_fmt(DebugET::Text(", "))?;
            }
          }
        }
      },
    }
  }
  Ok(())
}

enum DebugStmt<'a, S, Span, A: Allocator> {
  Text(&'static str),
  Block(&'a Block<S, Span, A>),
  Stmt(&'a Statement<S, Span, A>),
  Catch(&'a CatchClause<S, Span, A>),
}

fn fmt_params_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  params: &[ParameterDeclaration<S, Span, A>],
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  f.write_str("[")?;
  for (i, p) in params.iter().enumerate() {
    if i > 0 {
      f.write_str(", ")?;
    }
    fmt_et_debug(DebugET::Param(p), f)?;
  }
  f.write_str("]")
}

fn fmt_var_decl_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  v: &VariableDeclaration<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  write!(
    f,
    "VariableDeclaration {{ span: {:?}, location: {:?}, name: {:?}, ty: ",
    v.span, v.location, v.name
  )?;
  fmt_et_debug(DebugET::Type(&v.ty), f)?;
  f.write_str(" }")
}

fn fmt_var_decl_tuple_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  t: &VariableDeclarationTuple<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  write!(
    f,
    "VariableDeclarationTuple {{ span: {:?}, declarations: [",
    t.span
  )?;
  for (i, slot) in t.declarations.iter().enumerate() {
    if i > 0 {
      f.write_str(", ")?;
    }
    match slot {
      Some(d) => {
        f.write_str("Some(")?;
        fmt_var_decl_debug(d, f)?;
        f.write_str(")")?;
      }
      None => f.write_str("None")?,
    }
  }
  f.write_str("] }")
}

fn fmt_var_decl_target_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  target: &VariableDeclarationTarget<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  match target {
    VariableDeclarationTarget::Single(d) => {
      f.write_str("Single(")?;
      fmt_var_decl_debug(d, f)?;
      f.write_str(")")
    }
    VariableDeclarationTarget::Tuple(t) => {
      f.write_str("Tuple(")?;
      fmt_var_decl_tuple_debug(t, f)?;
      f.write_str(")")
    }
  }
}

fn fmt_var_decl_stmt_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  v: &VariableDeclarationStatement<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  write!(
    f,
    "VariableDeclarationStatement {{ span: {:?}, target: ",
    v.span
  )?;
  fmt_var_decl_target_debug(&v.target, f)?;
  f.write_str(", initializer: ")?;
  match &v.initializer {
    Some(init) => {
      f.write_str("Some(")?;
      fmt_et_debug(DebugET::Expr(init), f)?;
      f.write_str(")")?;
    }
    None => f.write_str("None")?,
  }
  f.write_str(" }")
}

fn fmt_positional_args_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  p: &PositionalArguments<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  write!(f, "PositionalArguments {{ span: {:?}, args: [", p.span)?;
  for (i, a) in p.args.iter().enumerate() {
    if i > 0 {
      f.write_str(", ")?;
    }
    fmt_et_debug(DebugET::Expr(a), f)?;
  }
  f.write_str("] }")
}

fn fmt_named_args_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  n: &NamedArguments<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  write!(f, "NamedArguments {{ span: {:?}, args: [", n.span)?;
  for (i, a) in n.args.iter().enumerate() {
    if i > 0 {
      f.write_str(", ")?;
    }
    fmt_et_debug(DebugET::Named(a), f)?;
  }
  f.write_str("] }")
}

fn fmt_call_args_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  args: &CallArguments<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  match args {
    CallArguments::Positional(p) => {
      f.write_str("Positional(")?;
      fmt_positional_args_debug(p, f)?;
      f.write_str(")")
    }
    CallArguments::Named(n) => {
      f.write_str("Named(")?;
      fmt_named_args_debug(n, f)?;
      f.write_str(")")
    }
  }
}

fn fmt_for_init_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  init: &ForInit<S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  match init {
    ForInit::VariableDeclaration(v) => {
      f.write_str("VariableDeclaration(")?;
      fmt_var_decl_stmt_debug(v, f)?;
      f.write_str(")")
    }
    ForInit::Expression(e) => {
      f.write_str("Expression(")?;
      fmt_et_debug(DebugET::Expr(e), f)?;
      f.write_str(")")
    }
  }
}

fn fmt_stmt_debug<S: fmt::Debug, Span: fmt::Debug, A: Allocator>(
  first: DebugStmt<'_, S, Span, A>,
  f: &mut fmt::Formatter<'_>,
) -> fmt::Result {
  let mut stack = SmallStack::<DebugStmt<'_, S, Span, A>, A>::new();
  stack.push_fmt(first)?;

  while let Some(step) = stack.pop() {
    match step {
      DebugStmt::Text(s) => f.write_str(s)?,
      DebugStmt::Block(b) => {
        stack.set_alloc(b.statements.allocator());
        write!(
          f,
          "Block {{ span: {:?}, unchecked: {}, statements: [",
          b.span, b.unchecked
        )?;
        stack.push_fmt(DebugStmt::Text("] }"))?;
        for (i, st) in b.statements.iter().enumerate().rev() {
          stack.push_fmt(DebugStmt::Stmt(st))?;
          if i > 0 {
            stack.push_fmt(DebugStmt::Text(", "))?;
          }
        }
      }
      DebugStmt::Catch(c) => {
        stack.set_alloc(c.body.statements.allocator());
        write!(
          f,
          "CatchClause {{ span: {:?}, error_name: {:?}, parameters: ",
          c.span, c.error_name
        )?;
        match &c.parameters {
          Some(p) => {
            f.write_str("Some(")?;
            fmt_params_debug(p, f)?;
            f.write_str(")")?;
          }
          None => f.write_str("None")?,
        }
        f.write_str(", body: ")?;
        stack.push_fmt(DebugStmt::Text(" }"))?;
        stack.push_fmt(DebugStmt::Block(&c.body))?;
      }
      DebugStmt::Stmt(st) => match st {
        Statement::Break(b) => write!(f, "Break({b:?})")?,
        Statement::Continue(c) => write!(f, "Continue({c:?})")?,
        Statement::Throw(t) => write!(f, "Throw({t:?})")?,
        Statement::Placeholder(p) => write!(f, "Placeholder({p:?})")?,
        Statement::Block(b) => {
          stack.set_alloc(b.statements.allocator());
          f.write_str("Block(")?;
          stack.push_fmt(DebugStmt::Text(")"))?;
          stack.push_fmt(DebugStmt::Block(b))?;
        }
        Statement::Expression(e) => {
          write!(
            f,
            "Expression(ExpressionStatement {{ span: {:?}, expression: ",
            e.span
          )?;
          fmt_et_debug(DebugET::Expr(&e.expression), f)?;
          f.write_str(" })")?;
        }
        Statement::Return(r) => {
          write!(f, "Return(ReturnStatement {{ span: {:?}, value: ", r.span)?;
          match &r.value {
            Some(v) => {
              f.write_str("Some(")?;
              fmt_et_debug(DebugET::Expr(v), f)?;
              f.write_str(")")?;
            }
            None => f.write_str("None")?,
          }
          f.write_str(" })")?;
        }
        Statement::Emit(e) => {
          write!(
            f,
            "Emit(EmitStatement {{ span: {:?}, event: {:?}, arguments: ",
            e.span, e.event
          )?;
          fmt_call_args_debug(&e.arguments, f)?;
          f.write_str(" })")?;
        }
        Statement::Revert(r) => {
          write!(
            f,
            "Revert(RevertStatement {{ span: {:?}, error: {:?}, arguments: ",
            r.span, r.error
          )?;
          fmt_call_args_debug(&r.arguments, f)?;
          f.write_str(" })")?;
        }
        Statement::VariableDeclaration(v) => {
          f.write_str("VariableDeclaration(")?;
          fmt_var_decl_stmt_debug(v, f)?;
          f.write_str(")")?;
        }
        Statement::InlineAssembly(a) => {
          write!(
            f,
            "InlineAssembly(InlineAssemblyStatement {{ span: {:?}, dialect: {:?}, flags: {:?}, body: {:?} }})",
            a.span,
            a.dialect,
            a.flags.as_slice(),
            a.body
          )?;
        }
        Statement::If(s) => {
          stack.set_alloc(s.then_branch.alloc());
          write!(f, "If(IfStatement {{ span: {:?}, condition: ", s.span)?;
          fmt_et_debug(DebugET::Expr(&s.condition), f)?;
          f.write_str(", then_branch: ")?;
          stack.push_fmt(DebugStmt::Text(" })"))?;
          if let Some(els) = &s.else_branch {
            stack.push_fmt(DebugStmt::Text(")"))?;
            stack.push_fmt(DebugStmt::Stmt(els.get()))?;
            stack.push_fmt(DebugStmt::Text(", else_branch: Some("))?;
          } else {
            stack.push_fmt(DebugStmt::Text(", else_branch: None"))?;
          }
          stack.push_fmt(DebugStmt::Stmt(s.then_branch.get()))?;
        }
        Statement::While(s) => {
          stack.set_alloc(s.body.alloc());
          write!(f, "While(WhileStatement {{ span: {:?}, condition: ", s.span)?;
          fmt_et_debug(DebugET::Expr(&s.condition), f)?;
          f.write_str(", body: ")?;
          stack.push_fmt(DebugStmt::Text(" })"))?;
          stack.push_fmt(DebugStmt::Stmt(s.body.get()))?;
        }
        Statement::DoWhile(s) => {
          stack.set_alloc(s.body.alloc());
          write!(
            f,
            "DoWhile(DoWhileStatement {{ span: {:?}, condition: ",
            s.span
          )?;
          fmt_et_debug(DebugET::Expr(&s.condition), f)?;
          f.write_str(", body: ")?;
          stack.push_fmt(DebugStmt::Text(" })"))?;
          stack.push_fmt(DebugStmt::Stmt(s.body.get()))?;
        }
        Statement::For(s) => {
          stack.set_alloc(s.body.alloc());
          write!(f, "For(ForStatement {{ span: {:?}, init: ", s.span)?;
          match &s.init {
            Some(init) => {
              f.write_str("Some(")?;
              fmt_for_init_debug(init, f)?;
              f.write_str(")")?;
            }
            None => f.write_str("None")?,
          }
          f.write_str(", condition: ")?;
          match &s.condition {
            Some(c) => {
              f.write_str("Some(")?;
              fmt_et_debug(DebugET::Expr(c), f)?;
              f.write_str(")")?;
            }
            None => f.write_str("None")?,
          }
          f.write_str(", post: ")?;
          match &s.post {
            Some(p) => {
              f.write_str("Some(")?;
              fmt_et_debug(DebugET::Expr(p), f)?;
              f.write_str(")")?;
            }
            None => f.write_str("None")?,
          }
          f.write_str(", body: ")?;
          stack.push_fmt(DebugStmt::Text(" })"))?;
          stack.push_fmt(DebugStmt::Stmt(s.body.get()))?;
        }
        Statement::Try(s) => {
          stack.set_alloc(s.catches.allocator());
          write!(f, "Try(TryStatement {{ span: {:?}, expression: ", s.span)?;
          fmt_et_debug(DebugET::Expr(&s.expression), f)?;
          f.write_str(", returns: ")?;
          match &s.returns {
            Some(r) => {
              f.write_str("Some(")?;
              fmt_params_debug(r, f)?;
              f.write_str(")")?;
            }
            None => f.write_str("None")?,
          }
          f.write_str(", body: ")?;
          stack.push_fmt(DebugStmt::Text("] })"))?;
          for (i, c) in s.catches.iter().enumerate().rev() {
            stack.push_fmt(DebugStmt::Catch(c))?;
            if i > 0 {
              stack.push_fmt(DebugStmt::Text(", "))?;
            }
          }
          stack.push_fmt(DebugStmt::Text(", catches: ["))?;
          stack.push_fmt(DebugStmt::Block(&s.body))?;
        }
      },
    }
  }
  Ok(())
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for TypeName<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_et_debug(DebugET::Type(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Expression<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_et_debug(DebugET::Expr(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Block<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_stmt_debug(DebugStmt::Block(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for Statement<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_stmt_debug(DebugStmt::Stmt(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for InlineAssemblyStatement<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("InlineAssemblyStatement")
      .field("span", &self.span)
      .field("dialect", &self.dialect)
      .field("flags", &self.flags.as_slice())
      .field("body", &self.body)
      .finish()
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for VariableDeclarationStatement<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_var_decl_stmt_debug(self, f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for CallArguments<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_call_args_debug(self, f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for PositionalArguments<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_positional_args_debug(self, f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for NamedArguments<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_named_args_debug(self, f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for NamedArgument<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_et_debug(DebugET::Named(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for ParameterDeclaration<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_et_debug(DebugET::Param(self), f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for VariableDeclaration<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_var_decl_debug(self, f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for VariableDeclarationTuple<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_var_decl_tuple_debug(self, f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug
  for VariableDeclarationTarget<S, Span, A>
{
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_var_decl_target_debug(self, f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for ForInit<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_for_init_debug(self, f)
  }
}

impl<S: fmt::Debug, Span: fmt::Debug, A: Allocator> fmt::Debug for CatchClause<S, Span, A> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    fmt_stmt_debug(DebugStmt::Catch(self), f)
  }
}
