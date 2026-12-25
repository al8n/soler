//! Inline Yul `assembly` statement parsing on the same `Input` and allocator as Solidity.
//!
//! Switches the combined lexer's [`State`] via [`State::enter_assembly`] right before `{` and
//! hands the same `Input` directly to [`paryul::block`]. `lexsol` tracks brace nesting depth
//! inside `State` and returns to Solidity mode automatically when the outermost `}` closes,
//! preserving [`State::evm_version`].

use std::vec::Vec;

use lexsol::{
  State,
  sol::{Lit as SolLit, LitStr, syntactic::TokenKind as SolKind},
  tk::{Failure, Input, PResult, ParseAttempt, ParseInput as _, TryParseInput as _},
};
use tokora::{SimpleSpan, span::Spanned};

use super::{SolCommaOf, SolParenOf, emit_syntax, peek_sol, sol_kind, span_bytes};
use crate::{
  ast::InlineAssemblyStatement,
  context::SolContext,
  error::{ExpectedConstruct, SyntaxError},
};

type FlagVec<'inp, C> = Vec<
  Spanned<LitStr<<C as paryul::YulContext<'inp>>::Text>, SimpleSpan>,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;

fn try_assembly_flag<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<Spanned<LitStr<C::Text>, SimpleSpan>>, C> {
  match peek_sol(inp)? {
    None | Some(SolKind::RParen | SolKind::Comma | SolKind::LBrace | SolKind::Semicolon) => {
      Ok(ParseAttempt::Decline)
    }
    Some(SolKind::Lit(SolLit::String(s_unit @ (LitStr::Empty(_) | LitStr::Regular(_))))) => {
      let span = inp.take();
      let text = inp.text(&span);
      Ok(ParseAttempt::Accept(Spanned::new(
        span,
        s_unit.map(|()| text),
      )))
    }
    Some(_) => {
      let span = inp.take();
      Err(Failure::new::<SyntaxError<SimpleSpan>>(SyntaxError::new(
        span,
        ExpectedConstruct::AssemblyFlag,
      )))
    }
  }
}

/// Parses an inline Yul `assembly ["evmasm"] [("memory-safe", ...)] { ... }` statement on the
/// same `Input` and allocator `C::Alloc` as the surrounding Solidity parser.
pub fn inline_assembly<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, InlineAssemblyStatement<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Assembly))?;
  let start = kw.start();

  let dialect = match peek_sol(inp)? {
    Some(SolKind::Lit(SolLit::String(s_unit @ (LitStr::Empty(_) | LitStr::Regular(_))))) => {
      let span = inp.take();
      let bytes = span_bytes(inp, span);
      if bytes != b"\"evmasm\"" && bytes != b"'evmasm'" {
        emit_syntax(inp, span, ExpectedConstruct::UnsupportedAssemblyDialect)?;
      }
      let text = inp.text(&span);
      Some(Spanned::new(span, s_unit.map(|()| text)))
    }
    _ => None,
  };

  let flags = if peek_sol(inp)? == Some(SolKind::LParen) {
    try_assembly_flag::<C>
      .separated::<SolCommaOf<'inp, C>>()
      .at_least(1)
      .delimited::<SolParenOf<'inp, C>>()
      .collect::<FlagVec<'inp, C>>()
      .parse_input(inp)?
  } else {
    Vec::new_in(inp.alloc())
  };

  if peek_sol(inp)? != Some(SolKind::LBrace) {
    return Err(inp.unexpected(sol_kind(SolKind::LBrace)));
  }

  let evm_version = inp.state().evm_version();
  inp.set_state(inp.state().enter_assembly());
  let body = match paryul::block(inp) {
    Ok(block) => {
      // On well-formed input, `lexsol` already returned to Solidity mode (preserving `evm_version`)
      // on the outermost `}`. Restore explicitly if a recovering emitter exited early on an
      // unclosed block.
      if !inp.state().is_solidity() {
        inp.set_state(State::solidity().with_evm_version(evm_version));
      }
      block
    }
    Err(Failure::Error(err)) => {
      if !inp.state().is_solidity() {
        inp.set_state(State::solidity().with_evm_version(evm_version));
      }
      return Err(Failure::Error(err));
    }
    Err(halt) => return Err(halt),
  };

  Ok(InlineAssemblyStatement::new(
    inp.since(start),
    dialect,
    flags,
    body,
  ))
}
