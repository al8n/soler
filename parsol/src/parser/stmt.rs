//! Solidity statement parsing with single-pass `IndexAccessedPath` disambiguation.
//!
//! Statements like `a.b[0][1] x;` (variable declaration) and `a.b[0][1] = 2;` (expression
//! statement), and their tuple counterparts `(, a.b[0] x) = f();` vs `(, a.b[0]) = f();`, are
//! disambiguated in a single pass with zero expression backtracking, guaranteeing O(N) scaling
//! on arbitrarily nested index chains.

use core::alloc::Allocator;
use std::{boxed::Box, vec::Vec};

use lexsol::{
  sol::syntactic::TokenKind as SolKind,
  syntactic::TokenKind as CombinedKind,
  tk::{Input, PResult},
};
use tokora::{SimpleSpan, span::Spanned};

use super::{
  SolBraceOf, SolBracketOf, SolParenOf, close_delim, emit_syntax,
  expr::{call_arguments, expression, expression_after},
  identifier, identifier_or_address, identifier_path, parameter_list, peek_sol, sol_kind,
  span_bytes, syntax_err, type_name,
  types::{as_data_location, as_state_mutability, elementary_type_name, is_elementary_type_kind},
};
use crate::{
  ast::{
    ArrayTypeName, Block, BreakStatement, CatchClause, ContinueStatement, DoWhileStatement,
    ElementaryType, EmitStatement, Expression, ExpressionStatement, ForInit, ForStatement,
    Identifier, IdentifierPath, IfStatement, IndexAccessExpression, IndexRangeAccessExpression,
    MemberAccessExpression, PlaceholderStatement, ReturnStatement, RevertStatement, Statement,
    ThrowStatement, TryStatement, TupleExpression, TypeName, VariableDeclaration,
    VariableDeclarationStatement, VariableDeclarationTarget, VariableDeclarationTuple,
    WhileStatement,
  },
  context::SolContext,
  error::ExpectedConstruct,
};

/// Parses a Solidity block (`{ stmt* }` or `unchecked { stmt* }`).
pub fn block<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Block<C::Text, SimpleSpan, C::Alloc>, C> {
  block_inner(inp, true, false)
}

/// Parses a Solidity modifier body block (`{ stmt* }`), where `_;` parses as
/// [`PlaceholderStatement`].
pub fn modifier_block<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Block<C::Text, SimpleSpan, C::Alloc>, C> {
  block_inner(inp, false, true)
}

/// Parses a Solidity statement (outside a modifier body).
pub fn statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  statement_inner(inp, true, false)
}

/// Parses a Solidity statement inside a modifier body (where `_;` parses as
/// [`PlaceholderStatement`]).
pub fn modifier_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  statement_inner(inp, true, true)
}

pub(crate) fn block_inner<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  allow_unchecked: bool,
  inside_modifier: bool,
) -> PResult<'inp, Block<C::Text, SimpleSpan, C::Alloc>, C> {
  inp.descend(|inp| {
    let (start, unchecked) = if peek_sol(inp)? == Some(SolKind::Unchecked) {
      let kw = inp.take();
      if !allow_unchecked {
        emit_syntax(inp, kw, ExpectedConstruct::UncheckedOnlyInBlock)?;
      }
      (kw.start(), true)
    } else {
      (inp.here()?, false)
    };

    let stmts = paryul::combinator::enclosed::<C, SolBraceOf<'inp, C>, _>(
      inp,
      |inp: &mut Input<'inp, C>| statement_inner(inp, true, inside_modifier),
    )?;
    Ok(Block::new(inp.since(start), unchecked, stmts.data))
  })
}

fn statement_inner<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  allow_unchecked: bool,
  inside_modifier: bool,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  let Some(kind) = peek_sol(inp)? else {
    return Err(syntax_err(inp, ExpectedConstruct::Statement)?);
  };

  match kind {
    SolKind::LBrace | SolKind::Unchecked => {
      block_inner(inp, allow_unchecked, inside_modifier).map(Statement::Block)
    }
    SolKind::If => if_statement(inp, inside_modifier),
    SolKind::While => while_statement(inp, inside_modifier),
    SolKind::Do => do_while_statement(inp, inside_modifier),
    SolKind::For => for_statement(inp, inside_modifier),
    SolKind::Try => try_statement(inp, inside_modifier),
    SolKind::Assembly => super::assembly::inline_assembly(inp).map(Statement::InlineAssembly),
    SolKind::Continue => {
      let span = inp.take();
      inp.expect(sol_kind(SolKind::Semicolon))?;
      Ok(Statement::Continue(ContinueStatement::new(span)))
    }
    SolKind::Break => {
      let span = inp.take();
      inp.expect(sol_kind(SolKind::Semicolon))?;
      Ok(Statement::Break(BreakStatement::new(span)))
    }
    SolKind::Return => {
      let kw = inp.take();
      let value = if peek_sol(inp)? == Some(SolKind::Semicolon) {
        None
      } else {
        Some(expression(inp)?)
      };
      let span = inp.since(kw.start());
      inp.expect(sol_kind(SolKind::Semicolon))?;
      Ok(Statement::Return(ReturnStatement::new(span, value)))
    }
    SolKind::Emit => {
      let stmt = emit_statement(inp)?;
      inp.expect(sol_kind(SolKind::Semicolon))?;
      Ok(Statement::Emit(stmt))
    }
    SolKind::Identifier => {
      let head_span = inp.head()?.expect("peeked identifier").span();
      let bytes = span_bytes(inp, head_span);
      if bytes == b"throw" {
        let span = inp.take();
        inp.expect(sol_kind(SolKind::Semicolon))?;
        return Ok(Statement::Throw(ThrowStatement::new(span)));
      }
      if bytes == b"revert" {
        let [_, second, third] = inp.kinds::<3>()?;
        if second == Some(sol_kind(SolKind::Identifier))
          && matches!(
            third,
            Some(CombinedKind::Sol(SolKind::LParen | SolKind::Dot))
          )
        {
          let stmt = revert_statement(inp)?;
          inp.expect(sol_kind(SolKind::Semicolon))?;
          return Ok(Statement::Revert(stmt));
        }
      }
      if inside_modifier && bytes == b"_" {
        let [_, second] = inp.kinds::<2>()?;
        if second == Some(sol_kind(SolKind::Semicolon)) {
          let span = inp.take();
          inp.expect(sol_kind(SolKind::Semicolon))?;
          return Ok(Statement::Placeholder(PlaceholderStatement::new(span)));
        }
      }
      let stmt = simple_statement(inp)?;
      inp.expect(sol_kind(SolKind::Semicolon))?;
      Ok(stmt)
    }
    _ => {
      let stmt = simple_statement(inp)?;
      inp.expect(sol_kind(SolKind::Semicolon))?;
      Ok(stmt)
    }
  }
}

fn if_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  inside_modifier: bool,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  inp.descend(|inp| {
    // Parse `if (...) ... else if (...) ... else ...` iteratively so arbitrarily long `else if`
    // chains spend one descent level and O(1) call-stack frames.
    let mut branches = Vec::new_in(inp.alloc());
    let mut final_else = None;

    loop {
      let kw = inp.expect(sol_kind(SolKind::If))?;
      let open = inp.expect(sol_kind(SolKind::LParen))?;
      let condition = expression(inp)?;
      close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;
      let then_branch = inp.boxed(statement_inner(inp, false, inside_modifier)?)?;
      inp.push_into(&mut branches, (kw.start(), condition, then_branch))?;

      if inp.eat(sol_kind(SolKind::Else))?.is_none() {
        break;
      }
      if peek_sol(inp)? == Some(SolKind::If) {
        continue;
      }
      final_else = Some(inp.boxed(statement_inner(inp, false, inside_modifier)?)?);
      break;
    }

    let mut tail = final_else;
    loop {
      let (start, condition, then_branch) = branches.pop().expect("at least one if branch");
      let end = match &tail {
        Some(els) => els.span().end(),
        None => then_branch.span().end(),
      };
      let if_stmt = inp.boxed(IfStatement::new(
        SimpleSpan::new(start, end),
        condition,
        then_branch,
        tail,
      ))?;
      let stmt = Statement::If(if_stmt);
      if branches.is_empty() {
        return Ok(stmt);
      }
      tail = Some(inp.boxed(stmt)?);
    }
  })
}

fn while_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  inside_modifier: bool,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  inp.descend(|inp| {
    let kw = inp.expect(sol_kind(SolKind::While))?;
    let open = inp.expect(sol_kind(SolKind::LParen))?;
    let condition = expression(inp)?;
    close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;
    let body = inp.boxed(statement_inner(inp, false, inside_modifier)?)?;
    let stmt = inp.boxed(WhileStatement::new(inp.since(kw.start()), condition, body))?;
    Ok(Statement::While(stmt))
  })
}

fn do_while_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  inside_modifier: bool,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  inp.descend(|inp| {
    let kw = inp.expect(sol_kind(SolKind::Do))?;
    let body = inp.boxed(statement_inner(inp, false, inside_modifier)?)?;
    inp.expect(sol_kind(SolKind::While))?;
    let open = inp.expect(sol_kind(SolKind::LParen))?;
    let condition = expression(inp)?;
    close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;
    inp.expect(sol_kind(SolKind::Semicolon))?;
    let stmt = inp.boxed(DoWhileStatement::new(
      inp.since(kw.start()),
      body,
      condition,
    ))?;
    Ok(Statement::DoWhile(stmt))
  })
}

fn for_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  inside_modifier: bool,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  inp.descend(|inp| {
    let kw = inp.expect(sol_kind(SolKind::For))?;
    let open = inp.expect(sol_kind(SolKind::LParen))?;

    let init = if peek_sol(inp)? == Some(SolKind::Semicolon) {
      None
    } else {
      Some(simple_statement_parts(inp)?)
    };
    inp.expect(sol_kind(SolKind::Semicolon))?;

    let condition = if peek_sol(inp)? == Some(SolKind::Semicolon) {
      None
    } else {
      Some(expression(inp)?)
    };
    inp.expect(sol_kind(SolKind::Semicolon))?;

    let post = if peek_sol(inp)? == Some(SolKind::RParen) {
      None
    } else {
      Some(expression(inp)?)
    };
    close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;

    let body = inp.boxed(statement_inner(inp, false, inside_modifier)?)?;
    let stmt = inp.boxed(ForStatement::new(
      inp.since(kw.start()),
      init,
      condition,
      post,
      body,
    ))?;
    Ok(Statement::For(stmt))
  })
}

fn try_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  inside_modifier: bool,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Try))?;
  let expr = expression(inp)?;
  let returns = if inp.eat(sol_kind(SolKind::Returns))?.is_some() {
    Some(parameter_list(inp, false)?)
  } else {
    None
  };
  let body = block_inner(inp, false, inside_modifier)?;

  if peek_sol(inp)? != Some(SolKind::Catch) {
    return Err(syntax_err(inp, ExpectedConstruct::CatchClause)?);
  }
  let mut catches = Vec::new_in(inp.alloc());
  while peek_sol(inp)? == Some(SolKind::Catch) {
    let clause = catch_clause(inp, inside_modifier)?;
    inp.push_into(&mut catches, clause)?;
  }

  let stmt = inp.boxed(TryStatement::new(
    inp.since(kw.start()),
    expr,
    returns,
    body,
    catches,
  ))?;
  Ok(Statement::Try(stmt))
}

fn catch_clause<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  inside_modifier: bool,
) -> PResult<'inp, CatchClause<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Catch))?;
  let mut error_name = None;
  let mut parameters = None;
  if peek_sol(inp)? != Some(SolKind::LBrace) {
    if peek_sol(inp)? == Some(SolKind::Identifier) {
      error_name = Some(identifier(inp)?);
    }
    parameters = Some(parameter_list(inp, error_name.is_some())?);
  }
  let body = block_inner(inp, false, inside_modifier)?;
  Ok(CatchClause::new(
    inp.since(kw.start()),
    error_name,
    parameters,
    body,
  ))
}

fn emit_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, EmitStatement<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Emit))?;
  if peek_sol(inp)? != Some(SolKind::Identifier) {
    return Err(syntax_err(inp, ExpectedConstruct::EventPath)?);
  }
  let event = identifier_path(inp)?;
  let arguments = call_arguments(inp)?;
  Ok(EmitStatement::new(inp.since(kw.start()), event, arguments))
}

fn revert_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, RevertStatement<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.take();
  if peek_sol(inp)? != Some(SolKind::Identifier) {
    return Err(syntax_err(inp, ExpectedConstruct::ErrorPath)?);
  }
  let error = identifier_path(inp)?;
  let arguments = call_arguments(inp)?;
  Ok(RevertStatement::new(
    inp.since(kw.start()),
    error,
    arguments,
  ))
}

// ── Simple statements & single-pass IndexAccessedPath disambiguation ────────────────────────────

#[derive(Copy, Clone, PartialEq, Eq)]
enum StatementLookAhead {
  VariableDeclaration,
  Expression,
  IndexAccessStructure,
}

enum IapBase<S, Span, A: Allocator> {
  Elementary(ElementaryType<S, Span>),
  Path {
    segments: Vec<Identifier<S, Span>, A>,
    address_segment_span: Option<Span>,
  },
}

struct IapIndex<S, Span, A: Allocator> {
  span: Span,
  start: Option<Box<Expression<S, Span, A>, A>>,
  end: Option<Option<Box<Expression<S, Span, A>, A>>>,
}

struct IndexAccessedPath<S, Span, A: Allocator> {
  base: IapBase<S, Span, A>,
  indices: Vec<IapIndex<S, Span, A>, A>,
}

fn peek_statement_type<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, StatementLookAhead, C> {
  let [first, second] = inp.kinds::<2>()?;
  let Some(CombinedKind::Sol(tok)) = first else {
    return Ok(StatementLookAhead::Expression);
  };

  if matches!(tok, SolKind::Mapping | SolKind::Function) {
    return Ok(StatementLookAhead::VariableDeclaration);
  }

  let is_elem = is_elementary_type_kind(tok);
  if (is_elem || tok == SolKind::Identifier)
    && let Some(CombinedKind::Sol(next)) = second
  {
    if is_elem && as_state_mutability(next).is_some() {
      return Ok(StatementLookAhead::VariableDeclaration);
    }
    if next == SolKind::Identifier || as_data_location(next).is_some() {
      return Ok(StatementLookAhead::VariableDeclaration);
    }
    if matches!(next, SolKind::LBracket | SolKind::Dot) {
      return Ok(StatementLookAhead::IndexAccessStructure);
    }
  }

  Ok(StatementLookAhead::Expression)
}

fn parse_index_accessed_path<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, IndexAccessedPath<C::Text, SimpleSpan, C::Alloc>, C> {
  let (path_start, base) = if peek_sol(inp)? == Some(SolKind::Identifier) {
    let first = identifier(inp)?;
    let start = first.span().start();
    let mut segments = Vec::new_in(inp.alloc());
    inp.push_into(&mut segments, first)?;
    let mut address_segment_span = None;
    while inp.eat(sol_kind(SolKind::Dot))?.is_some() {
      let is_addr = peek_sol(inp)? == Some(SolKind::Address);
      let member = identifier_or_address(inp)?;
      if is_addr && address_segment_span.is_none() {
        address_segment_span = Some(member.span());
      }
      inp.push_into(&mut segments, member)?;
    }
    (
      start,
      IapBase::Path {
        segments,
        address_segment_span,
      },
    )
  } else {
    let elem = elementary_type_name(inp, false)?;
    (elem.span().start(), IapBase::Elementary(elem))
  };

  let mut indices = Vec::new_in(inp.alloc());
  while let Some(open) = inp.eat(sol_kind(SolKind::LBracket))? {
    let start_idx = if matches!(peek_sol(inp)?, Some(SolKind::RBracket | SolKind::Colon)) {
      None
    } else {
      Some(inp.boxed(expression(inp)?)?)
    };
    let end_idx = if inp.eat(sol_kind(SolKind::Colon))?.is_some() {
      let end_expr = if peek_sol(inp)? == Some(SolKind::RBracket) {
        None
      } else {
        Some(inp.boxed(expression(inp)?)?)
      };
      Some(end_expr)
    } else {
      None
    };
    close_delim::<C, SolBracketOf<'inp, C>>(inp, open)?;
    inp.push_into(
      &mut indices,
      IapIndex {
        span: inp.since(path_start),
        start: start_idx,
        end: end_idx,
      },
    )?;
  }

  Ok(IndexAccessedPath { base, indices })
}

fn try_parse_index_accessed_path<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<
  'inp,
  (
    StatementLookAhead,
    Option<IndexAccessedPath<C::Text, SimpleSpan, C::Alloc>>,
  ),
  C,
> {
  match peek_statement_type(inp)? {
    StatementLookAhead::VariableDeclaration => Ok((StatementLookAhead::VariableDeclaration, None)),
    StatementLookAhead::Expression => Ok((StatementLookAhead::Expression, None)),
    StatementLookAhead::IndexAccessStructure => {
      let iap = parse_index_accessed_path(inp)?;
      let is_decl = match peek_sol(inp)? {
        Some(SolKind::Identifier) => true,
        Some(k) => as_data_location(k).is_some(),
        None => false,
      };
      let kind = if is_decl {
        StatementLookAhead::VariableDeclaration
      } else {
        StatementLookAhead::Expression
      };
      Ok((kind, Some(iap)))
    }
  }
}

fn type_name_from_iap<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  iap: IndexAccessedPath<C::Text, SimpleSpan, C::Alloc>,
) -> PResult<'inp, TypeName<C::Text, SimpleSpan, C::Alloc>, C> {
  let mut ty = match iap.base {
    IapBase::Elementary(elem) => TypeName::Elementary(elem),
    IapBase::Path {
      segments,
      address_segment_span,
    } => {
      if let Some(addr_span) = address_segment_span {
        emit_syntax(inp, addr_span, ExpectedConstruct::Identifier)?;
      }
      let start = segments[0].span().start();
      let end = segments[segments.len() - 1].span().end();
      TypeName::UserDefined(IdentifierPath::new(SimpleSpan::new(start, end), segments))
    }
  };

  for idx in iap.indices {
    if idx.end.is_some() {
      emit_syntax(inp, idx.span, ExpectedConstruct::ArrayLengthExpression)?;
    }
    let base = inp.boxed(ty)?;
    ty = TypeName::Array(ArrayTypeName::new(idx.span, base, idx.start));
  }

  Ok(ty)
}

fn expression_from_iap<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  iap: IndexAccessedPath<C::Text, SimpleSpan, C::Alloc>,
) -> PResult<'inp, Expression<C::Text, SimpleSpan, C::Alloc>, C> {
  let mut expr = match iap.base {
    IapBase::Elementary(elem) => Expression::ElementaryType(elem),
    IapBase::Path { segments, .. } => {
      let mut iter = segments.into_iter();
      let first = iter.next().expect("non-empty path");
      let start = first.span().start();
      let mut out = Expression::Identifier(first);
      for member in iter {
        let end = member.span().end();
        let object = inp.boxed(out)?;
        out = Expression::MemberAccess(MemberAccessExpression::new(
          SimpleSpan::new(start, end),
          object,
          member,
        ));
      }
      out
    }
  };

  for idx in iap.indices {
    let base = inp.boxed(expr)?;
    expr = match idx.end {
      Some(end) => Expression::IndexRangeAccess(IndexRangeAccessExpression::new(
        idx.span, base, idx.start, end,
      )),
      None => Expression::IndexAccess(IndexAccessExpression::new(idx.span, base, idx.start)),
    };
  }

  Ok(expr)
}

fn variable_declaration_with_type<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  pre_ty: Option<TypeName<C::Text, SimpleSpan, C::Alloc>>,
) -> PResult<'inp, VariableDeclaration<C::Text, SimpleSpan, C::Alloc>, C> {
  let (start, ty) = match pre_ty {
    Some(ty) => (ty.span().start(), ty),
    None => (inp.here()?, type_name(inp)?),
  };
  let mut location = None;
  while let Some(loc) = peek_sol(inp)?.and_then(as_data_location) {
    let span = inp.take();
    if location.is_some() {
      emit_syntax(inp, span, ExpectedConstruct::DuplicateDataLocation)?;
    } else {
      location = Some(Spanned::new(span, loc));
    }
  }
  let name = identifier(inp)?;
  Ok(VariableDeclaration::new(
    inp.since(start),
    ty,
    location,
    name,
  ))
}

fn simple_statement<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  match simple_statement_parts(inp)? {
    ForInit::VariableDeclaration(decl) => Ok(Statement::VariableDeclaration(decl)),
    ForInit::Expression(expr) => {
      let span = expr.span();
      Ok(Statement::Expression(ExpressionStatement::new(span, expr)))
    }
  }
}

fn simple_statement_parts<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ForInit<C::Text, SimpleSpan, C::Alloc>, C> {
  if peek_sol(inp)? == Some(SolKind::LParen) {
    let open = inp.take();
    let mut empty_components = 0usize;
    while inp.eat(sol_kind(SolKind::Comma))?.is_some() {
      empty_components += 1;
    }

    // Empty or all-comma tuple expression (`()` or `(,)`).
    if peek_sol(inp)? == Some(SolKind::RParen) {
      inp.take();
      let mut elements = Vec::new_in(inp.alloc());
      if empty_components > 0 {
        for _ in 0..=empty_components {
          inp.push_into(&mut elements, None)?;
        }
      }
      let tuple = Expression::Tuple(TupleExpression::new(inp.since(open.start()), elements));
      let full = expression_after(inp, tuple)?;
      return Ok(ForInit::Expression(full));
    }

    let (kind, iap) = try_parse_index_accessed_path(inp)?;
    match kind {
      StatementLookAhead::VariableDeclaration => {
        let mut decls = Vec::new_in(inp.alloc());
        for _ in 0..empty_components {
          inp.push_into(&mut decls, None)?;
        }
        let pre_ty = match iap {
          Some(iap) => Some(type_name_from_iap(inp, iap)?),
          None => None,
        };
        let first_decl = variable_declaration_with_type(inp, pre_ty)?;
        inp.push_into(&mut decls, Some(first_decl))?;

        while !matches!(peek_sol(inp)?, None | Some(SolKind::RParen)) {
          inp.expect(sol_kind(SolKind::Comma))?;
          if matches!(peek_sol(inp)?, Some(SolKind::Comma | SolKind::RParen)) {
            inp.push_into(&mut decls, None)?;
          } else if peek_sol(inp)?.is_none() {
            break;
          } else {
            let next_decl = variable_declaration_with_type(inp, None)?;
            inp.push_into(&mut decls, Some(next_decl))?;
          }
        }
        close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;
        let tuple_span = inp.since(open.start());

        inp.expect(sol_kind(SolKind::Assign))?;
        let initializer = expression(inp)?;
        Ok(ForInit::VariableDeclaration(
          VariableDeclarationStatement::new(
            inp.since(open.start()),
            VariableDeclarationTarget::Tuple(VariableDeclarationTuple::new(tuple_span, decls)),
            Some(initializer),
          ),
        ))
      }
      StatementLookAhead::Expression | StatementLookAhead::IndexAccessStructure => {
        let mut elements = Vec::new_in(inp.alloc());
        for _ in 0..empty_components {
          inp.push_into(&mut elements, None)?;
        }
        let first_expr = match iap {
          Some(iap) => {
            let partial = expression_from_iap(inp, iap)?;
            expression_after(inp, partial)?
          }
          None => expression(inp)?,
        };
        inp.push_into(&mut elements, Some(first_expr))?;

        while !matches!(peek_sol(inp)?, None | Some(SolKind::RParen)) {
          inp.expect(sol_kind(SolKind::Comma))?;
          if matches!(peek_sol(inp)?, Some(SolKind::Comma | SolKind::RParen)) {
            inp.push_into(&mut elements, None)?;
          } else if peek_sol(inp)?.is_none() {
            break;
          } else {
            let next_expr = expression(inp)?;
            inp.push_into(&mut elements, Some(next_expr))?;
          }
        }
        close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;
        let tuple = Expression::Tuple(TupleExpression::new(inp.since(open.start()), elements));
        let full = expression_after(inp, tuple)?;
        Ok(ForInit::Expression(full))
      }
    }
  } else {
    let (kind, iap) = try_parse_index_accessed_path(inp)?;
    match kind {
      StatementLookAhead::VariableDeclaration => {
        let pre_ty = match iap {
          Some(iap) => Some(type_name_from_iap(inp, iap)?),
          None => None,
        };
        let decl = variable_declaration_with_type(inp, pre_ty)?;
        let start = decl.span().start();
        let initializer = if inp.eat(sol_kind(SolKind::Assign))?.is_some() {
          Some(expression(inp)?)
        } else {
          None
        };
        Ok(ForInit::VariableDeclaration(
          VariableDeclarationStatement::new(
            inp.since(start),
            VariableDeclarationTarget::Single(decl),
            initializer,
          ),
        ))
      }
      StatementLookAhead::Expression | StatementLookAhead::IndexAccessStructure => {
        let expr = match iap {
          Some(iap) => {
            let partial = expression_from_iap(inp, iap)?;
            expression_after(inp, partial)?
          }
          None => expression(inp)?,
        };
        Ok(ForInit::Expression(expr))
      }
    }
  }
}
