//! Solidity expression productions (expanded with full Pratt precedence in the next commit).

use lexsol::{
  sol::syntactic::TokenKind as SolKind,
  tk::{Input, PResult, ParseAttempt},
};
use tokora::SimpleSpan;

use super::{identifier, peek_sol, syntax_err, try_literal};
use crate::{ast::Expression, context::SolContext, error::ExpectedConstruct};

/// Parses a Solidity expression.
pub fn expression<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Expression<C::Text, SimpleSpan, C::Alloc>, C> {
  if let ParseAttempt::Accept(lit) = try_literal(inp)? {
    return Ok(Expression::Literal(lit));
  }
  if peek_sol(inp)? == Some(SolKind::Identifier) {
    return identifier(inp).map(Expression::Identifier);
  }
  Err(syntax_err(inp, ExpectedConstruct::Expression)?)
}
