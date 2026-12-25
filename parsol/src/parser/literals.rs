//! Solidity literal productions (booleans, numbers with optional subdenomination, and consecutive
//! regular, hex, or unicode string literals).

use std::vec::Vec;

use lexsol::{
  sol::{Lit as SolLit, LitStr, syntactic::TokenKind as SolKind},
  tk::{Input, PResult, ParseAttempt},
};
use tokora::{SimpleSpan, span::Spanned};

use super::{peek_sol, syntax_err};
use crate::{
  ast::{BoolLiteral, Literal, NumberLiteral, StringLiteral},
  context::SolContext,
  error::ExpectedConstruct,
};

#[derive(Copy, Clone, PartialEq, Eq)]
enum StrGroup {
  Regular,
  Hex,
  Unicode,
}

#[inline(always)]
const fn str_group(s: &LitStr<()>) -> StrGroup {
  match s {
    LitStr::Empty(_) | LitStr::Regular(_) => StrGroup::Regular,
    LitStr::Hex(_) => StrGroup::Hex,
    LitStr::Unicode(_) => StrGroup::Unicode,
    _ => StrGroup::Regular,
  }
}

/// Parses a Solidity literal, declining if the next token cannot start one.
///
/// Consecutive string literals of the same family (regular+empty, hex, or unicode) are grouped
/// into one [`StringLiteral`] node without copying their slices. Number literals consume a
/// following ether or time subdenomination when present.
pub fn try_literal<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<Literal<C::Text, SimpleSpan, C::Alloc>>, C> {
  let Some(SolKind::Lit(lit_unit)) = peek_sol(inp)? else {
    return Ok(ParseAttempt::Decline);
  };

  match lit_unit {
    SolLit::Boolean(b_unit) => {
      let span = inp.take();
      let text = inp.text(&span);
      Ok(ParseAttempt::Accept(Literal::Bool(BoolLiteral::new(
        span,
        b_unit.map(|()| text),
      ))))
    }
    SolLit::Number(n_unit) => {
      let span = inp.take();
      let start = span.start();
      let text = inp.text(&span);
      let value = Spanned::new(span, n_unit.map(|()| text));
      let denomination = match peek_sol(inp)? {
        Some(SolKind::Denomination(d)) => {
          let d_span = inp.take();
          Some(Spanned::new(d_span, d))
        }
        _ => None,
      };
      Ok(ParseAttempt::Accept(Literal::Number(NumberLiteral::new(
        inp.since(start),
        value,
        denomination,
      ))))
    }
    SolLit::String(first_unit) => {
      let group = str_group(&first_unit);
      let first_span = inp.take();
      let start = first_span.start();
      let first_text = inp.text(&first_span);
      let mut parts = Vec::new_in(inp.alloc());
      inp.push_into(
        &mut parts,
        Spanned::new(first_span, first_unit.map(|()| first_text)),
      )?;

      while let Some(SolKind::Lit(SolLit::String(next_unit))) = peek_sol(inp)? {
        if str_group(&next_unit) != group {
          break;
        }
        let next_span = inp.take();
        let next_text = inp.text(&next_span);
        inp.push_into(
          &mut parts,
          Spanned::new(next_span, next_unit.map(|()| next_text)),
        )?;
      }

      Ok(ParseAttempt::Accept(Literal::String(StringLiteral::new(
        inp.since(start),
        parts,
      ))))
    }
    _ => Ok(ParseAttempt::Decline),
  }
}

/// Parses a mandatory Solidity literal.
pub fn literal<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Literal<C::Text, SimpleSpan, C::Alloc>, C> {
  match try_literal(inp)? {
    ParseAttempt::Accept(lit) => Ok(lit),
    ParseAttempt::Decline => Err(syntax_err(inp, ExpectedConstruct::Literal)?),
  }
}
