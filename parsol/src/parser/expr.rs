//! Solidity expression parsing built on `tokora`'s `pratt()` driver.
//!
//! Operator precedence and associativity match `solc v0.8.39`:
//! - Postfix LHS (`(...)`, `{k: v}`, `.member`, `[i]`, `[a:b]`) — highest
//! - Postfix `++` / `--` (at most one, not chainable)
//! - Prefix unary (`!`, `~`, `++`, `--`, `delete`, `-`; unary `+` is rejected)
//! - `**` (right-associative, below prefix unary: `-a ** b == (-a) ** b`, `a ** -b == a ** (-b)`)
//! - `* / %` > `+ -` > `<< >> >>>` > `&` > `^` > `|` > `< <= > >=` > `== !=` > `&&` > `||`
//!   (all left-associative)
//! - `?:` and assignments (`=`, `+=`, ...) at the lowest level, both right-associative.
//!
//! In `rhs`, only the single operator or opening delimiter token is consumed before `pratt`
//! commits its branch; all compound postfix payloads and the `: else_branch` of `?:` are parsed
//! inside the folds so no expression is ever backtracked or buffered in the lookahead window.

use core::convert::Infallible;
use std::vec::Vec;

use lexsol::{
  sol::syntactic::TokenKind as SolKind,
  tk::{
    Failure, Input, PResult, ParseAttempt, ParseInput as _, TryParseInput as _,
    pratt::{PrattInfix, PrattLHS, PrattPower, PrattRHS, Precedenced, pratt},
  },
};
use tokora::{SimpleSpan, span::Spanned};

use super::{
  SolBraceOf, SolBracketOf, SolCommaOf, SolParenOf, close_delim, elementary_type_name, identifier,
  identifier_or_address, peek_sol, sol_kind, syntax_err, try_literal, type_name,
  types::is_elementary_type_kind,
};
use crate::{
  ast::{
    AssignExpression, AssignOp, BinaryExpression, BinaryOp, CallArguments, CallExpression,
    CallOptionsExpression, ConditionalExpression, ElementaryType, ElementaryTypeKind, Expression,
    Identifier, IndexAccessExpression, IndexRangeAccessExpression, InlineArrayExpression,
    MemberAccessExpression, NamedArgument, NamedArguments, NewExpression, PositionalArguments,
    PostfixExpression, PostfixOp, TupleExpression, UnaryExpression, UnaryOp,
  },
  context::SolContext,
  error::{ExpectedConstruct, SyntaxError},
};

type ExprOf<'inp, C> = Expression<
  <C as paryul::YulContext<'inp>>::Text,
  SimpleSpan,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;
type ExprVec<'inp, C> = Vec<ExprOf<'inp, C>, <C as lexsol::tk::Context<'inp>>::Alloc>;
type NamedArgVec<'inp, C> = Vec<
  NamedArgument<
    <C as paryul::YulContext<'inp>>::Text,
    SimpleSpan,
    <C as lexsol::tk::Context<'inp>>::Alloc,
  >,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;

#[derive(Debug, Default, Copy, Clone, PartialEq, Eq, PartialOrd, Ord)]
enum Prec {
  #[default]
  Lowest,
  Assign,
  Or,
  And,
  Eq,
  Cmp,
  BitOr,
  BitXor,
  BitAnd,
  Shift,
  Add,
  Mul,
  Exp,
  Prefix,
  PostfixIncDec,
  Postfix,
}

impl PrattPower for Prec {}

type PreOp = Spanned<UnaryOp, SimpleSpan>;
type LeftOp = Spanned<BinaryOp, SimpleSpan>;

#[derive(Copy, Clone)]
enum RightOp {
  Exp(SimpleSpan),
  Assign(Spanned<AssignOp, SimpleSpan>),
  Conditional,
}

#[derive(Copy, Clone)]
enum PostOp {
  Call(SimpleSpan),
  CallOptions(SimpleSpan),
  Member(SimpleSpan),
  Index(SimpleSpan),
  IncDec(Spanned<PostfixOp, SimpleSpan>),
}

/// Parses a Solidity expression.
pub fn expression<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Expression<C::Text, SimpleSpan, C::Alloc>, C> {
  pratt::<_, _, _, _, _, Prec>(
    parse_lhs::<C>,
    parse_rhs::<C>,
    fold_prefix::<C>,
    fold_infix::<C>,
    fold_postfix::<C>,
  )
  .parse_input(inp)
}

/// Continues parsing an expression after an initial operand has already been parsed (used by
/// single-pass `IndexAccessedPath` statement disambiguation without re-parsing).
pub(crate) fn expression_after<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  initial_lhs: Expression<C::Text, SimpleSpan, C::Alloc>,
) -> PResult<'inp, Expression<C::Text, SimpleSpan, C::Alloc>, C> {
  let mut seed = Some(initial_lhs);
  let lhs = |inp: &mut Input<'inp, C>| -> PResult<'inp, PrattLHS<ExprOf<'inp, C>, PreOp, Prec>, C> {
    if let Some(expr) = seed.take() {
      return Ok(PrattLHS::Operand(expr));
    }
    parse_lhs(inp)
  };
  pratt::<_, _, _, _, _, Prec>(
    lhs,
    parse_rhs::<C>,
    fold_prefix::<C>,
    fold_infix::<C>,
    fold_postfix::<C>,
  )
  .parse_input(inp)
}

/// Parses parenthesized positional `(a, b)` or named `({a: 1, b: 2})` call arguments.
pub(crate) fn call_arguments<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, CallArguments<C::Text, SimpleSpan, C::Alloc>, C> {
  let open = inp.expect(sol_kind(SolKind::LParen))?;
  call_arguments_after_lparen(inp, open)
}

fn call_arguments_after_lparen<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, CallArguments<C::Text, SimpleSpan, C::Alloc>, C> {
  if peek_sol(inp)? == Some(SolKind::LBrace) {
    let lbrace = inp.take();
    let args = named_arguments_after_lbrace(inp, lbrace)?;
    close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;
    Ok(CallArguments::Named(NamedArguments::new(
      inp.since(open.start()),
      args,
    )))
  } else {
    let args = try_call_arg::<C>
      .separated::<SolCommaOf<'inp, C>>()
      .collect::<ExprVec<'inp, C>>()
      .parse_input(inp)?;
    close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;
    Ok(CallArguments::Positional(PositionalArguments::new(
      inp.since(open.start()),
      args,
    )))
  }
}

fn try_call_arg<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<ExprOf<'inp, C>>, C> {
  match peek_sol(inp)? {
    None | Some(SolKind::RParen | SolKind::Comma | SolKind::Semicolon | SolKind::RBrace) => {
      Ok(ParseAttempt::Decline)
    }
    Some(_) => expression(inp).map(ParseAttempt::Accept),
  }
}

fn named_arguments_after_lbrace<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, NamedArgVec<'inp, C>, C> {
  let args = try_named_arg::<C>
    .separated::<SolCommaOf<'inp, C>>()
    .collect::<NamedArgVec<'inp, C>>()
    .parse_input(inp)?;
  close_delim::<C, SolBraceOf<'inp, C>>(inp, open)?;
  Ok(args)
}

fn try_named_arg<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<NamedArgument<C::Text, SimpleSpan, C::Alloc>>, C> {
  match peek_sol(inp)? {
    None | Some(SolKind::RBrace | SolKind::Comma | SolKind::Semicolon) => Ok(ParseAttempt::Decline),
    Some(SolKind::Identifier) => {
      let name = identifier(inp)?;
      let start = name.span().start();
      inp.expect(sol_kind(SolKind::Colon))?;
      let value = expression(inp)?;
      Ok(ParseAttempt::Accept(NamedArgument::new(
        inp.since(start),
        name,
        value,
      )))
    }
    Some(_) => {
      let span = inp.take();
      Err(Failure::new::<SyntaxError<SimpleSpan>>(SyntaxError::new(
        span,
        ExpectedConstruct::Identifier,
      )))
    }
  }
}

fn parse_tuple_expression<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ExprOf<'inp, C>, C> {
  let open = inp.expect(sol_kind(SolKind::LParen))?;
  let mut elements = Vec::new_in(inp.alloc());

  if peek_sol(inp)? != Some(SolKind::RParen) {
    loop {
      match peek_sol(inp)? {
        Some(SolKind::Comma | SolKind::RParen) => {
          inp.push_into(&mut elements, None)?;
        }
        None => break,
        Some(_) => {
          let expr = expression(inp)?;
          inp.push_into(&mut elements, Some(expr))?;
        }
      }
      if peek_sol(inp)? == Some(SolKind::RParen) {
        break;
      }
      if inp.eat(sol_kind(SolKind::Comma))?.is_none() {
        break;
      }
    }
  }

  close_delim::<C, SolParenOf<'inp, C>>(inp, open)?;
  Ok(Expression::Tuple(TupleExpression::new(
    inp.since(open.start()),
    elements,
  )))
}

fn try_array_elem<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<ExprOf<'inp, C>>, C> {
  match peek_sol(inp)? {
    None | Some(SolKind::RBracket | SolKind::Comma | SolKind::Semicolon | SolKind::RBrace) => {
      Ok(ParseAttempt::Decline)
    }
    Some(_) => expression(inp).map(ParseAttempt::Accept),
  }
}

fn parse_inline_array<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ExprOf<'inp, C>, C> {
  let start = inp.here()?;
  let elements = try_array_elem::<C>
    .separated::<SolCommaOf<'inp, C>>()
    .delimited::<SolBracketOf<'inp, C>>()
    .collect::<ExprVec<'inp, C>>()
    .parse_input(inp)?;
  Ok(Expression::InlineArray(InlineArrayExpression::new(
    inp.since(start),
    elements,
  )))
}

fn parse_lhs<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, PrattLHS<ExprOf<'inp, C>, PreOp, Prec>, C> {
  let Some(kind) = peek_sol(inp)? else {
    return Err(syntax_err(inp, ExpectedConstruct::PrimaryExpression)?);
  };

  match kind {
    SolKind::Add => {
      let span = inp.take();
      Err(Failure::new::<SyntaxError<SimpleSpan>>(SyntaxError::new(
        span,
        ExpectedConstruct::UnaryPlusDisallowed,
      )))
    }
    SolKind::Not => Ok(PrattLHS::Prefix(Precedenced::new(
      Spanned::new(inp.take(), UnaryOp::Not),
      Prec::Prefix,
    ))),
    SolKind::BitNot => Ok(PrattLHS::Prefix(Precedenced::new(
      Spanned::new(inp.take(), UnaryOp::BitNot),
      Prec::Prefix,
    ))),
    SolKind::Inc => Ok(PrattLHS::Prefix(Precedenced::new(
      Spanned::new(inp.take(), UnaryOp::Inc),
      Prec::Prefix,
    ))),
    SolKind::Dec => Ok(PrattLHS::Prefix(Precedenced::new(
      Spanned::new(inp.take(), UnaryOp::Dec),
      Prec::Prefix,
    ))),
    SolKind::Delete => Ok(PrattLHS::Prefix(Precedenced::new(
      Spanned::new(inp.take(), UnaryOp::Delete),
      Prec::Prefix,
    ))),
    SolKind::Sub => Ok(PrattLHS::Prefix(Precedenced::new(
      Spanned::new(inp.take(), UnaryOp::Neg),
      Prec::Prefix,
    ))),
    SolKind::New => {
      let kw = inp.take();
      let ty = type_name(inp)?;
      let ty_box = inp.boxed(ty)?;
      Ok(PrattLHS::Operand(Expression::New(NewExpression::new(
        inp.since(kw.start()),
        ty_box,
      ))))
    }
    SolKind::Payable => {
      let span = inp.take();
      if peek_sol(inp)? != Some(SolKind::LParen) {
        return Err(inp.unexpected(sol_kind(SolKind::LParen)));
      }
      Ok(PrattLHS::Operand(Expression::ElementaryType(
        ElementaryType::new(span, ElementaryTypeKind::AddressPayable),
      )))
    }
    SolKind::Type => {
      let span = inp.take();
      let text = inp.text(&span);
      Ok(PrattLHS::Operand(Expression::Identifier(
        Identifier::from_parts(span, text),
      )))
    }
    SolKind::LParen => parse_tuple_expression(inp).map(PrattLHS::Operand),
    SolKind::LBracket => parse_inline_array(inp).map(PrattLHS::Operand),
    SolKind::Lit(_) => match try_literal(inp)? {
      ParseAttempt::Accept(lit) => Ok(PrattLHS::Operand(Expression::Literal(lit))),
      ParseAttempt::Decline => Err(syntax_err(inp, ExpectedConstruct::PrimaryExpression)?),
    },
    SolKind::Identifier => identifier(inp).map(|id| PrattLHS::Operand(Expression::Identifier(id))),
    SolKind::Address => {
      let span = inp.take();
      let start = span.start();
      let kind = if inp.eat(sol_kind(SolKind::Payable))?.is_some() {
        ElementaryTypeKind::AddressPayable
      } else {
        ElementaryTypeKind::Address
      };
      Ok(PrattLHS::Operand(Expression::ElementaryType(
        ElementaryType::new(inp.since(start), kind),
      )))
    }
    k if is_elementary_type_kind(k) => {
      elementary_type_name(inp, false).map(|et| PrattLHS::Operand(Expression::ElementaryType(et)))
    }
    _ => Err(syntax_err(inp, ExpectedConstruct::PrimaryExpression)?),
  }
}

fn parse_rhs<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, PrattRHS<LeftOp, RightOp, Infallible, PostOp, Prec>, C> {
  let Some(kind) = peek_sol(inp)? else {
    return Ok(PrattRHS::End);
  };

  match kind {
    // Postfix LHS (highest precedence)
    SolKind::LParen => Ok(PrattRHS::Postfix(Precedenced::new(
      PostOp::Call(inp.take()),
      Prec::Postfix,
    ))),
    SolKind::LBrace => {
      // Only `{ <ident> : ... }` is function call options; otherwise `{` starts a block (e.g. `try`).
      let [_, second, third] = inp.kinds::<3>()?;
      if second == Some(sol_kind(SolKind::Identifier)) && third == Some(sol_kind(SolKind::Colon)) {
        Ok(PrattRHS::Postfix(Precedenced::new(
          PostOp::CallOptions(inp.take()),
          Prec::Postfix,
        )))
      } else {
        Ok(PrattRHS::End)
      }
    }
    SolKind::Dot => Ok(PrattRHS::Postfix(Precedenced::new(
      PostOp::Member(inp.take()),
      Prec::Postfix,
    ))),
    SolKind::LBracket => Ok(PrattRHS::Postfix(Precedenced::new(
      PostOp::Index(inp.take()),
      Prec::Postfix,
    ))),

    // Postfix increment / decrement
    SolKind::Inc => Ok(PrattRHS::Postfix(Precedenced::new(
      PostOp::IncDec(Spanned::new(inp.take(), PostfixOp::Inc)),
      Prec::PostfixIncDec,
    ))),
    SolKind::Dec => Ok(PrattRHS::Postfix(Precedenced::new(
      PostOp::IncDec(Spanned::new(inp.take(), PostfixOp::Dec)),
      Prec::PostfixIncDec,
    ))),

    // Exponentiation (right-associative, below Prefix)
    SolKind::Exp => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Exp(inp.take())),
      Prec::Exp,
    ))),

    // Multiplicative
    SolKind::Mul => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Mul)),
      Prec::Mul,
    ))),
    SolKind::Div => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Div)),
      Prec::Mul,
    ))),
    SolKind::Mod => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Mod)),
      Prec::Mul,
    ))),

    // Additive
    SolKind::Add => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Add)),
      Prec::Add,
    ))),
    SolKind::Sub => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Sub)),
      Prec::Add,
    ))),

    // Shifts
    SolKind::Shl => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Shl)),
      Prec::Shift,
    ))),
    SolKind::Sar => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Sar)),
      Prec::Shift,
    ))),
    SolKind::Shr => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Shr)),
      Prec::Shift,
    ))),

    // Bitwise
    SolKind::BitAnd => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::BitAnd)),
      Prec::BitAnd,
    ))),
    SolKind::BitXor => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::BitXor)),
      Prec::BitXor,
    ))),
    SolKind::BitOr => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::BitOr)),
      Prec::BitOr,
    ))),

    // Comparisons
    SolKind::Lt => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Lt)),
      Prec::Cmp,
    ))),
    SolKind::Le => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Le)),
      Prec::Cmp,
    ))),
    SolKind::Gt => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Gt)),
      Prec::Cmp,
    ))),
    SolKind::Ge => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Ge)),
      Prec::Cmp,
    ))),

    // Equality
    SolKind::Eq => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Eq)),
      Prec::Eq,
    ))),
    SolKind::Ne => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Ne)),
      Prec::Eq,
    ))),

    // Logical
    SolKind::And => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::And)),
      Prec::And,
    ))),
    SolKind::Or => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Left(Spanned::new(inp.take(), BinaryOp::Or)),
      Prec::Or,
    ))),

    // Conditional & assignment (lowest precedence, both right-associative)
    SolKind::Question => {
      inp.take();
      Ok(PrattRHS::Infix(Precedenced::new(
        PrattInfix::Right(RightOp::Conditional),
        Prec::Assign,
      )))
    }
    SolKind::Assign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(inp.take(), AssignOp::Assign))),
      Prec::Assign,
    ))),
    SolKind::BitOrAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::BitOrAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::BitXorAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::BitXorAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::BitAndAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::BitAndAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::ShlAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::ShlAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::SarAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::SarAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::ShrAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::ShrAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::AddAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::AddAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::SubAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::SubAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::MulAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::MulAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::DivAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::DivAssign,
      ))),
      Prec::Assign,
    ))),
    SolKind::ModAssign => Ok(PrattRHS::Infix(Precedenced::new(
      PrattInfix::Right(RightOp::Assign(Spanned::new(
        inp.take(),
        AssignOp::ModAssign,
      ))),
      Prec::Assign,
    ))),

    _ => Ok(PrattRHS::End),
  }
}

fn fold_prefix<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  operand: ExprOf<'inp, C>,
  operator: Precedenced<PreOp, Prec>,
) -> PResult<'inp, ExprOf<'inp, C>, C> {
  let op = operator.into_components().0;
  let start = op.span().start();
  let operand_box = inp.boxed(operand)?;
  Ok(Expression::Unary(UnaryExpression::new(
    inp.since(start),
    op,
    operand_box,
  )))
}

fn fold_infix<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  left: ExprOf<'inp, C>,
  right: ExprOf<'inp, C>,
  operator: Precedenced<PrattInfix<LeftOp, RightOp, Infallible>, Prec>,
) -> PResult<'inp, ExprOf<'inp, C>, C> {
  let start = left.span().start();
  match operator.into_components().0 {
    PrattInfix::Left(op) => {
      let lhs = inp.boxed(left)?;
      let rhs = inp.boxed(right)?;
      Ok(Expression::Binary(BinaryExpression::new(
        inp.since(start),
        lhs,
        op,
        rhs,
      )))
    }
    PrattInfix::Right(RightOp::Exp(op_span)) => {
      let lhs = inp.boxed(left)?;
      let rhs = inp.boxed(right)?;
      Ok(Expression::Binary(BinaryExpression::new(
        inp.since(start),
        lhs,
        Spanned::new(op_span, BinaryOp::Exp),
        rhs,
      )))
    }
    PrattInfix::Right(RightOp::Assign(op)) => {
      let lhs = inp.boxed(left)?;
      let rhs = inp.boxed(right)?;
      Ok(Expression::Assign(AssignExpression::new(
        inp.since(start),
        lhs,
        op,
        rhs,
      )))
    }
    PrattInfix::Right(RightOp::Conditional) => {
      inp.expect(sol_kind(SolKind::Colon))?;
      let else_branch = expression(inp)?;
      let cond_box = inp.boxed(left)?;
      let then_box = inp.boxed(right)?;
      let else_box = inp.boxed(else_branch)?;
      Ok(Expression::Conditional(ConditionalExpression::new(
        inp.since(start),
        cond_box,
        then_box,
        else_box,
      )))
    }
    PrattInfix::Neither(never) => match never {},
  }
}

fn fold_postfix<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  operand: ExprOf<'inp, C>,
  operator: Precedenced<PostOp, Prec>,
) -> PResult<'inp, ExprOf<'inp, C>, C> {
  let start = operand.span().start();
  let op = operator.into_components().0;
  // In `solc`, postfix `++`/`--` sits outside the LHS postfix loop and cannot be chained.
  if operand.is_postfix() {
    let span = match op {
      PostOp::Call(s) | PostOp::CallOptions(s) | PostOp::Member(s) | PostOp::Index(s) => s,
      PostOp::IncDec(s) => s.span(),
    };
    return Err(Failure::new::<SyntaxError<SimpleSpan>>(SyntaxError::new(
      span,
      ExpectedConstruct::Expression,
    )));
  }

  match op {
    PostOp::Call(open) => {
      let args = call_arguments_after_lparen(inp, open)?;
      let callee = inp.boxed(operand)?;
      Ok(Expression::Call(CallExpression::new(
        inp.since(start),
        callee,
        args,
      )))
    }
    PostOp::CallOptions(open) => {
      let options = named_arguments_after_lbrace(inp, open)?;
      let callee = inp.boxed(operand)?;
      Ok(Expression::CallOptions(CallOptionsExpression::new(
        inp.since(start),
        callee,
        options,
      )))
    }
    PostOp::Member(_) => {
      let member = identifier_or_address(inp)?;
      let object = inp.boxed(operand)?;
      Ok(Expression::MemberAccess(MemberAccessExpression::new(
        inp.since(start),
        object,
        member,
      )))
    }
    PostOp::Index(open) => {
      let start_idx = if matches!(peek_sol(inp)?, Some(SolKind::RBracket | SolKind::Colon)) {
        None
      } else {
        Some(inp.boxed(expression(inp)?)?)
      };
      if inp.eat(sol_kind(SolKind::Colon))?.is_some() {
        let end_idx = if peek_sol(inp)? == Some(SolKind::RBracket) {
          None
        } else {
          Some(inp.boxed(expression(inp)?)?)
        };
        close_delim::<C, SolBracketOf<'inp, C>>(inp, open)?;
        let base = inp.boxed(operand)?;
        Ok(Expression::IndexRangeAccess(
          IndexRangeAccessExpression::new(inp.since(start), base, start_idx, end_idx),
        ))
      } else {
        close_delim::<C, SolBracketOf<'inp, C>>(inp, open)?;
        let base = inp.boxed(operand)?;
        Ok(Expression::IndexAccess(IndexAccessExpression::new(
          inp.since(start),
          base,
          start_idx,
        )))
      }
    }
    PostOp::IncDec(op) => {
      let inner = inp.boxed(operand)?;
      Ok(Expression::Postfix(PostfixExpression::new(
        inp.since(start),
        inner,
        op,
      )))
    }
  }
}
