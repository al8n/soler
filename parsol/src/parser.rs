//! Solidity grammar productions parameterized by a single [`SolContext`] bound.

mod assembly;
mod expr;
mod items;
mod literals;
mod stmt;
mod types;

use std::vec::Vec;

use lexsol::{
  SourceText as _,
  sol::{ReservedKeyword, syntactic::TokenKind as SolKind},
  syntactic::TokenKind as CombinedKind,
  tk::{
    Failure, Input, PResult,
    input::Tok,
    problem::UnclosedOf,
    punct::{Pair, Punct},
  },
};
use tokora::{SimpleSpan, error::Unclosed};

use crate::{
  ast::{Identifier, IdentifierPath},
  context::{SolContext, SolToken},
  error::{ExpectedConstruct, SyntaxError},
};

pub use assembly::inline_assembly;
pub use expr::expression;
pub use items::{
  contract_definition, contract_item, enum_definition, error_definition, event_definition,
  function_definition, import_directive, modifier_definition, modifier_invocation,
  override_specifier, pragma_directive, source_unit, source_unit_item, state_variable_declaration,
  struct_definition, user_defined_value_type_definition, using_directive,
};
pub use literals::{literal, try_literal};
pub use stmt::{block, modifier_block, modifier_statement, statement};
pub use types::{
  elementary_type_name, function_type_name, mapping_type_name, parameter_list, type_name,
};

pub(crate) type SolBraceOf<'inp, C> = <Tok<'inp, C> as SolToken<'inp>>::SolBrace;
pub(crate) type SolParenOf<'inp, C> = <Tok<'inp, C> as SolToken<'inp>>::SolParen;
pub(crate) type SolBracketOf<'inp, C> = <Tok<'inp, C> as SolToken<'inp>>::SolBracket;
pub(crate) type SolCommaOf<'inp, C> = <Tok<'inp, C> as SolToken<'inp>>::SolComma;

pub(crate) fn close_delim<'inp, C, D>(
  inp: &mut Input<'inp, C>,
  open: SimpleSpan,
) -> PResult<'inp, (), C>
where
  C: SolContext<'inp>,
  D: Pair<'inp, Tok<'inp, C>>,
{
  let close_kind = <D::Close as Punct<'inp, Tok<'inp, C>>>::kind();
  match inp.peek()? {
    Some(kind) if D::is_close(&kind) => {
      inp.take();
      Ok(())
    }
    None => {
      let problem = Unclosed::of(open, D::KIND, D::name());
      inp.problem::<UnclosedOf<'inp, C>>(open, problem)
    }
    Some(_) => Err(inp.unexpected(close_kind)),
  }
}

#[inline(always)]
pub(crate) const fn sol_kind(kind: SolKind) -> CombinedKind {
  CombinedKind::Sol(kind)
}

#[inline(always)]
pub(crate) fn peek_sol<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Option<SolKind>, C> {
  Ok(match inp.peek()? {
    Some(CombinedKind::Sol(k)) => Some(k),
    _ => None,
  })
}

#[inline(always)]
pub(crate) fn span_bytes<'inp, C: SolContext<'inp>>(
  inp: &Input<'inp, C>,
  span: SimpleSpan,
) -> &'inp [u8] {
  &inp.source().octets()[span.start()..span.end()]
}

#[inline]
pub(crate) fn head_or_eof_span<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, SimpleSpan, C> {
  Ok(match inp.head()? {
    Some(head) => head.span(),
    None => {
      let at = inp.offset();
      SimpleSpan::new(at, at)
    }
  })
}

#[cold]
#[inline(never)]
pub(crate) fn syntax_err<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  expected: ExpectedConstruct,
) -> PResult<'inp, Failure<C::Error, usize>, C> {
  let span = head_or_eof_span(inp)?;
  Ok(Failure::new::<SyntaxError<SimpleSpan>>(SyntaxError::new(
    span, expected,
  )))
}

#[cold]
#[inline(never)]
pub(crate) fn emit_syntax<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  span: SimpleSpan,
  expected: ExpectedConstruct,
) -> PResult<'inp, (), C> {
  inp.problem(span, SyntaxError::new(span, expected))
}

/// Recognizes Solidity's 31 reserved keywords (disallowed as user identifiers by `solc`).
///
/// Contextual keywords (`from`, `error`, `revert`, `global`, `transient`, `layout`, `at`, `leave`)
/// are NOT reserved and remain valid identifiers here.
pub(crate) fn reserved_keyword(bytes: &[u8]) -> Option<ReservedKeyword> {
  match bytes {
    b"after" => Some(ReservedKeyword::After),
    b"alias" => Some(ReservedKeyword::Alias),
    b"apply" => Some(ReservedKeyword::Apply),
    b"auto" => Some(ReservedKeyword::Auto),
    b"byte" => Some(ReservedKeyword::Byte),
    b"case" => Some(ReservedKeyword::Case),
    b"copyof" => Some(ReservedKeyword::Copyof),
    b"default" => Some(ReservedKeyword::Default),
    b"define" => Some(ReservedKeyword::Define),
    b"final" => Some(ReservedKeyword::Final),
    b"implements" => Some(ReservedKeyword::Implements),
    b"in" => Some(ReservedKeyword::In),
    b"inline" => Some(ReservedKeyword::Inline),
    b"let" => Some(ReservedKeyword::Let),
    b"macro" => Some(ReservedKeyword::Macro),
    b"match" => Some(ReservedKeyword::Match),
    b"mutable" => Some(ReservedKeyword::Mutable),
    b"null" => Some(ReservedKeyword::Null),
    b"of" => Some(ReservedKeyword::Of),
    b"partial" => Some(ReservedKeyword::Partial),
    b"promise" => Some(ReservedKeyword::Promise),
    b"reference" => Some(ReservedKeyword::Reference),
    b"relocatable" => Some(ReservedKeyword::Relocatable),
    b"sealed" => Some(ReservedKeyword::Sealed),
    b"sizeof" => Some(ReservedKeyword::Sizeof),
    b"static" => Some(ReservedKeyword::Static),
    b"supports" => Some(ReservedKeyword::Supports),
    b"switch" => Some(ReservedKeyword::Switch),
    b"typedef" => Some(ReservedKeyword::Typedef),
    b"typeof" => Some(ReservedKeyword::Typeof),
    b"var" => Some(ReservedKeyword::Var),
    _ => None,
  }
}

/// Returns `true` if the next token is a Solidity `Identifier` that is neither a reserved keyword
/// nor the legacy `throw` keyword.
pub(crate) fn at_valid_identifier<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, bool, C> {
  if peek_sol(inp)? != Some(SolKind::Identifier) {
    return Ok(false);
  }
  let span = inp.head()?.expect("peeked identifier").span();
  let bytes = span_bytes(inp, span);
  Ok(bytes != b"throw" && reserved_keyword(bytes).is_none())
}

/// Parses a Solidity identifier, rejecting reserved keywords and `throw` with a parser error.
pub fn identifier<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Identifier<C::Text, SimpleSpan>, C> {
  if peek_sol(inp)? != Some(SolKind::Identifier) {
    return Err(syntax_err(inp, ExpectedConstruct::Identifier)?);
  }
  let span = inp.take();
  let bytes = span_bytes(inp, span);
  if let Some(kw) = reserved_keyword(bytes) {
    emit_syntax(inp, span, ExpectedConstruct::ReservedKeyword(kw))?;
  } else if bytes == b"throw" {
    emit_syntax(inp, span, ExpectedConstruct::ThrowAsIdentifier)?;
  }
  let text = inp.text(&span);
  Ok(Identifier::from_parts(span, text))
}

/// Parses a Solidity identifier or the `address` keyword (valid after `.` in member access).
pub(crate) fn identifier_or_address<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Identifier<C::Text, SimpleSpan>, C> {
  if peek_sol(inp)? == Some(SolKind::Address) {
    let span = inp.take();
    let text = inp.text(&span);
    return Ok(Identifier::from_parts(span, text));
  }
  identifier(inp)
}

/// Parses a dot-separated Solidity identifier path (`A`, `A.B.C`).
pub fn identifier_path<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, IdentifierPath<C::Text, SimpleSpan, C::Alloc>, C> {
  let first = identifier(inp)?;
  let start = first.span().start();
  let mut segments = Vec::new_in(inp.alloc());
  inp.push_into(&mut segments, first)?;

  // list-without-end: identifier paths end where no `.` follows (no closing delimiter).
  while inp.eat(sol_kind(SolKind::Dot))?.is_some() {
    let next = identifier(inp)?;
    inp.push_into(&mut segments, next)?;
  }

  Ok(IdentifierPath::new(inp.since(start), segments))
}
