//! Solidity type name and parameter list productions.

use std::vec::Vec;

use lexsol::{
  sol::syntactic::TokenKind as SolKind,
  tk::{Failure, Input, PResult, ParseAttempt, ParseInput as _, TryParseInput as _},
};
use tokora::{SimpleSpan, span::Spanned};

use super::{
  SolCommaOf, SolParenOf, at_valid_identifier, emit_syntax, expression, identifier,
  identifier_path, peek_sol, sol_kind, syntax_err,
};
use crate::{
  ast::{
    ArrayTypeName, DataLocation, ElementaryType, ElementaryTypeKind, FunctionTypeName,
    MappingTypeName, ParameterDeclaration, StateMutability, TypeName, Visibility,
  },
  context::SolContext,
  error::{ExpectedConstruct, SyntaxError},
};

type ParamVec<'inp, C> = Vec<
  ParameterDeclaration<
    <C as paryul::YulContext<'inp>>::Text,
    SimpleSpan,
    <C as lexsol::tk::Context<'inp>>::Alloc,
  >,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;

#[inline(always)]
pub(crate) const fn is_type_name_start(kind: SolKind) -> bool {
  is_elementary_type_kind(kind)
    || matches!(
      kind,
      SolKind::Function | SolKind::Mapping | SolKind::Identifier
    )
}

#[inline(always)]
pub(crate) const fn is_elementary_type_kind(kind: SolKind) -> bool {
  matches!(
    kind,
    SolKind::Address
      | SolKind::Bool
      | SolKind::String
      | SolKind::Bytes
      | SolKind::FixedBytes(_)
      | SolKind::Int(_)
      | SolKind::Uint(_)
      | SolKind::Fixed
      | SolKind::UFixed
  )
}

#[inline(always)]
pub(crate) const fn as_data_location(kind: SolKind) -> Option<DataLocation> {
  match kind {
    SolKind::Memory => Some(DataLocation::Memory),
    SolKind::Storage => Some(DataLocation::Storage),
    SolKind::Calldata => Some(DataLocation::Calldata),
    _ => None,
  }
}

#[inline(always)]
pub(crate) const fn as_state_mutability(kind: SolKind) -> Option<StateMutability> {
  match kind {
    SolKind::Pure => Some(StateMutability::Pure),
    SolKind::View => Some(StateMutability::View),
    SolKind::Payable => Some(StateMutability::Payable),
    _ => None,
  }
}

#[inline(always)]
pub(crate) const fn as_visibility(kind: SolKind) -> Option<Visibility> {
  match kind {
    SolKind::Public => Some(Visibility::Public),
    SolKind::Private => Some(Visibility::Private),
    SolKind::Internal => Some(Visibility::Internal),
    SolKind::External => Some(Visibility::External),
    _ => None,
  }
}

#[inline(always)]
const fn as_function_type_visibility(kind: SolKind) -> Option<Visibility> {
  match kind {
    SolKind::Internal => Some(Visibility::Internal),
    SolKind::External => Some(Visibility::External),
    _ => None,
  }
}

/// Parses a Solidity elementary type name (`uint256`, `address payable`, `bytes32`, `bool`, etc.).
///
/// When `allow_mutability` is `true`, `address payable` (and `address view`/`pure`, left to later
/// semantic checks as in `solc`) is accepted, while a state mutability specifier after any other
/// elementary type emits `StateMutabilityOnlyOnAddress`.
pub fn elementary_type_name<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  allow_mutability: bool,
) -> PResult<'inp, ElementaryType<C::Text, SimpleSpan>, C> {
  let Some(kind) = peek_sol(inp)? else {
    return Err(syntax_err(inp, ExpectedConstruct::TypeName)?);
  };
  let mut elem_kind = match kind {
    SolKind::Address => ElementaryTypeKind::Address,
    SolKind::Bool => ElementaryTypeKind::Bool,
    SolKind::String => ElementaryTypeKind::String,
    SolKind::Bytes => ElementaryTypeKind::Bytes,
    SolKind::FixedBytes(fb) => ElementaryTypeKind::FixedBytes(fb),
    SolKind::Int(i) => ElementaryTypeKind::Int(i),
    SolKind::Uint(u) => ElementaryTypeKind::Uint(u),
    SolKind::Fixed => {
      let span = inp.take();
      let text = inp.text(&span);
      return finish_elementary_mutability(
        inp,
        span.start(),
        ElementaryTypeKind::Fixed(text),
        allow_mutability,
      );
    }
    SolKind::UFixed => {
      let span = inp.take();
      let text = inp.text(&span);
      return finish_elementary_mutability(
        inp,
        span.start(),
        ElementaryTypeKind::UFixed(text),
        allow_mutability,
      );
    }
    _ => return Err(syntax_err(inp, ExpectedConstruct::TypeName)?),
  };

  let span = inp.take();
  let start = span.start();
  if allow_mutability
    && let Some(next) = peek_sol(inp)?
    && let Some(mutability) = as_state_mutability(next)
  {
    let m_span = inp.take();
    if matches!(elem_kind, ElementaryTypeKind::Address) {
      if mutability == StateMutability::Payable {
        elem_kind = ElementaryTypeKind::AddressPayable;
      }
    } else {
      emit_syntax(inp, m_span, ExpectedConstruct::StateMutabilityOnlyOnAddress)?;
    }
  }

  Ok(ElementaryType::new(inp.since(start), elem_kind))
}

fn finish_elementary_mutability<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  start: usize,
  kind: ElementaryTypeKind<C::Text>,
  allow_mutability: bool,
) -> PResult<'inp, ElementaryType<C::Text, SimpleSpan>, C> {
  if allow_mutability
    && let Some(next) = peek_sol(inp)?
    && as_state_mutability(next).is_some()
  {
    let m_span = inp.take();
    emit_syntax(inp, m_span, ExpectedConstruct::StateMutabilityOnlyOnAddress)?;
  }
  Ok(ElementaryType::new(inp.since(start), kind))
}

/// Parses a Solidity `mapping(KeyType keyName? => ValueType valueName?)` type name.
pub fn mapping_type_name<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, MappingTypeName<C::Text, SimpleSpan, C::Alloc>, C> {
  inp.descend(mapping_type_name_inner)
}

fn mapping_type_name_inner<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, MappingTypeName<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw_span = inp.expect(sol_kind(SolKind::Mapping))?;
  let start = kw_span.start();
  inp.expect(sol_kind(SolKind::LParen))?;

  let key_type = match peek_sol(inp)? {
    Some(SolKind::Identifier) => TypeName::UserDefined(identifier_path(inp)?),
    Some(k) if is_elementary_type_kind(k) => {
      TypeName::Elementary(elementary_type_name(inp, false)?)
    }
    _ => return Err(syntax_err(inp, ExpectedConstruct::MappingKeyType)?),
  };
  let key_name = if at_valid_identifier(inp)? {
    Some(identifier(inp)?)
  } else {
    None
  };

  inp.expect(sol_kind(SolKind::FatArrow))?;
  let value_type = type_name(inp)?;
  let value_name = if at_valid_identifier(inp)? {
    Some(identifier(inp)?)
  } else {
    None
  };

  inp.expect(sol_kind(SolKind::RParen))?;
  let key_box = inp.boxed(key_type)?;
  let val_box = inp.boxed(value_type)?;
  Ok(MappingTypeName::new(
    inp.since(start),
    key_box,
    key_name,
    val_box,
    value_name,
  ))
}

fn parameter_declaration<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParameterDeclaration<C::Text, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let ty = type_name(inp)?;
  let mut location = None;
  while let Some(loc) = peek_sol(inp)?.and_then(as_data_location) {
    let span = inp.take();
    if location.is_some() {
      emit_syntax(inp, span, ExpectedConstruct::DuplicateDataLocation)?;
    } else {
      location = Some(Spanned::new(span, loc));
    }
  }
  let name = if at_valid_identifier(inp)? {
    Some(identifier(inp)?)
  } else {
    None
  };
  Ok(ParameterDeclaration::new(
    inp.since(start),
    ty,
    location,
    name,
  ))
}

fn try_parameter<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<ParameterDeclaration<C::Text, SimpleSpan, C::Alloc>>, C> {
  match peek_sol(inp)? {
    None
    | Some(
      SolKind::RParen | SolKind::Comma | SolKind::Semicolon | SolKind::LBrace | SolKind::RBrace,
    ) => Ok(ParseAttempt::Decline),
    Some(k)
      if is_elementary_type_kind(k)
        || matches!(
          k,
          SolKind::Function | SolKind::Mapping | SolKind::Identifier
        ) =>
    {
      parameter_declaration(inp).map(ParseAttempt::Accept)
    }
    Some(_) => {
      let span = inp.take();
      Err(Failure::new::<SyntaxError<SimpleSpan>>(SyntaxError::new(
        span,
        ExpectedConstruct::TypeName,
      )))
    }
  }
}

/// Parses a parenthesized parameter list `(T1 loc1? name1?, ...)` using `tokora`'s `Repetition`.
pub fn parameter_list<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  allow_empty: bool,
) -> PResult<'inp, ParamVec<'inp, C>, C> {
  if allow_empty {
    try_parameter::<C>
      .separated::<SolCommaOf<'inp, C>>()
      .delimited::<SolParenOf<'inp, C>>()
      .collect::<ParamVec<'inp, C>>()
      .parse_input(inp)
  } else {
    try_parameter::<C>
      .separated::<SolCommaOf<'inp, C>>()
      .at_least(1)
      .delimited::<SolParenOf<'inp, C>>()
      .collect::<ParamVec<'inp, C>>()
      .parse_input(inp)
  }
}

/// Parses a Solidity function type name (`function(...) external pure returns (...)`).
pub fn function_type_name<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, FunctionTypeName<C::Text, SimpleSpan, C::Alloc>, C> {
  inp.descend(function_type_name_inner)
}

fn function_type_name_inner<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, FunctionTypeName<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw_span = inp.expect(sol_kind(SolKind::Function))?;
  let start = kw_span.start();
  let parameters = parameter_list(inp, true)?;

  let mut visibility: Option<Spanned<Visibility, SimpleSpan>> = None;
  let mut mutability: Option<Spanned<StateMutability, SimpleSpan>> = None;

  loop {
    let Some(k) = peek_sol(inp)? else {
      break;
    };
    // Function types accept at most one `internal` or `external` visibility specifier.
    // Leaving `public`/`private`, or a second `internal`, unconsumed lets state variables such as
    // `function() public f;` and `function() external internal f;` parse cleanly in one pass,
    // while invalid placements fail immediately in the caller.
    if let Some(vis) = as_function_type_visibility(k) {
      if visibility.is_some() {
        if vis == Visibility::Internal {
          break;
        }
        let span = inp.take();
        emit_syntax(inp, span, ExpectedConstruct::DuplicateVisibility)?;
      } else {
        let span = inp.take();
        visibility = Some(Spanned::new(span, vis));
      }
    } else if let Some(m) = as_state_mutability(k) {
      let span = inp.take();
      if mutability.is_some() {
        emit_syntax(inp, span, ExpectedConstruct::DuplicateStateMutability)?;
      } else {
        mutability = Some(Spanned::new(span, m));
      }
    } else {
      break;
    }
  }

  let returns = if inp.eat(sol_kind(SolKind::Returns))?.is_some() {
    Some(parameter_list(inp, false)?)
  } else {
    None
  };

  Ok(FunctionTypeName::new(
    inp.since(start),
    parameters,
    visibility,
    mutability,
    returns,
  ))
}

/// Parses a Solidity type name including any trailing `[len?]` array dimensions.
pub fn type_name<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, TypeName<C::Text, SimpleSpan, C::Alloc>, C> {
  inp.descend(|inp| {
    let start = inp.here()?;
    let mut ty = match peek_sol(inp)? {
      Some(k) if is_elementary_type_kind(k) => {
        TypeName::Elementary(elementary_type_name(inp, true)?)
      }
      Some(SolKind::Function) => TypeName::Function(function_type_name_inner(inp)?),
      Some(SolKind::Mapping) => TypeName::Mapping(mapping_type_name_inner(inp)?),
      Some(SolKind::Identifier) => TypeName::UserDefined(identifier_path(inp)?),
      _ => return Err(syntax_err(inp, ExpectedConstruct::TypeName)?),
    };

    while inp.eat(sol_kind(SolKind::LBracket))?.is_some() {
      let length = if peek_sol(inp)? == Some(SolKind::RBracket) {
        None
      } else {
        Some(inp.boxed(expression(inp)?)?)
      };
      inp.expect(sol_kind(SolKind::RBracket))?;
      let base = inp.boxed(ty)?;
      ty = TypeName::Array(ArrayTypeName::new(inp.since(start), base, length));
    }

    Ok(ty)
  })
}
