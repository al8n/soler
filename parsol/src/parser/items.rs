//! Top-level and contract-body Solidity grammar productions (`pragma`, `import`, `using`,
//! `type`, `struct`, `enum`, `event`, `error`, state/file variables, `modifier`, `function` /
//! `constructor` / `fallback` / `receive`, `contract` / `interface` / `library`, and
//! `SourceUnit`).

use std::vec::Vec;

use lexsol::{
  sol::{Lit as SolLit, LitStr, syntactic::TokenKind as SolKind},
  syntactic::TokenKind as CombinedKind,
  tk::{Failure, Input, PResult, ParseAttempt, ParseInput as _, TryParseInput as _},
};
use tokora::{SimpleSpan, span::Spanned};

use super::{
  SolBraceOf, SolCommaOf, SolParenOf, at_valid_identifier, emit_syntax,
  expr::{call_arguments, expression},
  head_or_eof_span, identifier, identifier_path, peek_sol, sol_kind, span_bytes,
  stmt::{block_inner, modifier_block},
  syntax_err,
  types::{
    as_state_mutability, as_visibility, elementary_type_name, is_type_name_start, parameter_list,
    type_name,
  },
};
use crate::{
  ast::{
    ContractDefinition, ContractItem, ContractKind, DataLocation, EnumDefinition, ErrorDefinition,
    ErrorParameter, EventDefinition, EventParameter, FunctionDefinition, FunctionKind, Identifier,
    IdentifierPath, ImportAlias, ImportAliases, ImportDirective, ImportKind, ImportPath,
    ImportWildcard, InheritanceSpecifier, ModifierDefinition, ModifierInvocation,
    OverrideSpecifier, PragmaDirective, SourceUnit, SourceUnitItem, StateMutability,
    StateVariableDeclaration, StructDefinition, StructMember, TypeName, UserDefinedOperator,
    UserDefinedValueTypeDefinition, UsingDirective, UsingFunction, UsingKind, UsingTarget,
    VariableMutability, Visibility,
  },
  context::SolContext,
  error::{ExpectedConstruct, SyntaxError},
};

type ImportAliasVec<'inp, C> = Vec<
  ImportAlias<<C as paryul::YulContext<'inp>>::Text, SimpleSpan>,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;
type UsingFnVec<'inp, C> = Vec<
  UsingFunction<
    <C as paryul::YulContext<'inp>>::Text,
    SimpleSpan,
    <C as lexsol::tk::Context<'inp>>::Alloc,
  >,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;
type IdentVec<'inp, C> = Vec<
  Identifier<<C as paryul::YulContext<'inp>>::Text, SimpleSpan>,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;
type IdentPathVec<'inp, C> = Vec<
  IdentifierPath<
    <C as paryul::YulContext<'inp>>::Text,
    SimpleSpan,
    <C as lexsol::tk::Context<'inp>>::Alloc,
  >,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;
type EventParamVec<'inp, C> = Vec<
  EventParameter<
    <C as paryul::YulContext<'inp>>::Text,
    SimpleSpan,
    <C as lexsol::tk::Context<'inp>>::Alloc,
  >,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;
type ErrorParamVec<'inp, C> = Vec<
  ErrorParameter<
    <C as paryul::YulContext<'inp>>::Text,
    SimpleSpan,
    <C as lexsol::tk::Context<'inp>>::Alloc,
  >,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;

#[inline]
fn at_contextual<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  expected: &[u8],
) -> PResult<'inp, bool, C> {
  if peek_sol(inp)? != Some(SolKind::Identifier) {
    return Ok(false);
  }
  let span = inp.head()?.expect("peeked identifier").span();
  Ok(span_bytes(inp, span) == expected)
}

fn expect_contextual<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  expected: &[u8],
  construct: ExpectedConstruct,
) -> PResult<'inp, SimpleSpan, C> {
  if at_contextual(inp, expected)? {
    Ok(inp.take())
  } else {
    Err(syntax_err(inp, construct)?)
  }
}

fn import_path_literal<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Spanned<LitStr<C::Text>, SimpleSpan>, C> {
  match peek_sol(inp)? {
    Some(SolKind::Lit(SolLit::String(s_unit @ (LitStr::Empty(_) | LitStr::Regular(_))))) => {
      let span = inp.take();
      let text = inp.text(&span);
      Ok(Spanned::new(span, s_unit.map(|()| text)))
    }
    _ => Err(syntax_err(inp, ExpectedConstruct::ImportPath)?),
  }
}

#[inline]
const fn as_user_defined_operator(kind: SolKind) -> Option<UserDefinedOperator> {
  match kind {
    SolKind::BitAnd => Some(UserDefinedOperator::BitAnd),
    SolKind::BitOr => Some(UserDefinedOperator::BitOr),
    SolKind::BitXor => Some(UserDefinedOperator::BitXor),
    SolKind::BitNot => Some(UserDefinedOperator::BitNot),
    SolKind::Add => Some(UserDefinedOperator::Add),
    SolKind::Sub => Some(UserDefinedOperator::Sub),
    SolKind::Mul => Some(UserDefinedOperator::Mul),
    SolKind::Div => Some(UserDefinedOperator::Div),
    SolKind::Mod => Some(UserDefinedOperator::Mod),
    SolKind::Eq => Some(UserDefinedOperator::Eq),
    SolKind::Ne => Some(UserDefinedOperator::Ne),
    SolKind::Lt => Some(UserDefinedOperator::Lt),
    SolKind::Le => Some(UserDefinedOperator::Le),
    SolKind::Gt => Some(UserDefinedOperator::Gt),
    SolKind::Ge => Some(UserDefinedOperator::Ge),
    _ => None,
  }
}

// ── Pragma ──────────────────────────────────────────────────────────────────────────────────────

/// Parses a `pragma <name> [<value>];` directive, reading tokens up to `;` without a separate
/// lexer mode.
pub fn pragma_directive<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, PragmaDirective<C::Text, SimpleSpan>, C> {
  let kw = inp.expect(sol_kind(SolKind::Pragma))?;
  let start = kw.start();

  let Some(first_kind) = peek_sol(inp)? else {
    return Err(syntax_err(inp, ExpectedConstruct::PragmaToken)?);
  };
  if first_kind == SolKind::Semicolon {
    return Err(syntax_err(inp, ExpectedConstruct::PragmaToken)?);
  }
  let name_span = inp.take();
  let name = Spanned::new(name_span, inp.text(&name_span));

  let mut val_bounds: Option<(usize, usize)> = None;
  while let Some(kind) = peek_sol(inp)? {
    if kind == SolKind::Semicolon {
      break;
    }
    let tok_span = inp.take();
    val_bounds = Some(match val_bounds {
      Some((s, _)) => (s, tok_span.end()),
      None => (tok_span.start(), tok_span.end()),
    });
  }
  inp.expect(sol_kind(SolKind::Semicolon))?;

  let value = val_bounds.map(|(s, e)| {
    let sp = SimpleSpan::new(s, e);
    Spanned::new(sp, inp.text(&sp))
  });
  Ok(PragmaDirective::new(inp.since(start), name, value))
}

// ── Imports ─────────────────────────────────────────────────────────────────────────────────────

fn try_import_alias<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<ImportAlias<C::Text, SimpleSpan>>, C> {
  match peek_sol(inp)? {
    None | Some(SolKind::RBrace | SolKind::Comma | SolKind::Semicolon) => Ok(ParseAttempt::Decline),
    Some(SolKind::Identifier) => {
      let symbol = identifier(inp)?;
      let start = symbol.span().start();
      let alias = if inp.eat(sol_kind(SolKind::As))?.is_some() {
        Some(identifier(inp)?)
      } else {
        None
      };
      Ok(ParseAttempt::Accept(ImportAlias::new(
        inp.since(start),
        symbol,
        alias,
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

/// Parses a Solidity `import` directive in any of its four forms.
pub fn import_directive<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ImportDirective<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Import))?;
  let start = kw.start();

  let kind = match peek_sol(inp)? {
    Some(SolKind::Lit(SolLit::String(LitStr::Empty(_) | LitStr::Regular(_)))) => {
      let path = import_path_literal(inp)?;
      let path_start = path.span().start();
      let alias = if inp.eat(sol_kind(SolKind::As))?.is_some() {
        Some(identifier(inp)?)
      } else {
        None
      };
      ImportKind::Path(ImportPath::new(inp.since(path_start), path, alias))
    }
    Some(SolKind::Mul) => {
      let star = inp.take();
      inp.expect(sol_kind(SolKind::As))?;
      let alias = identifier(inp)?;
      expect_contextual(inp, b"from", ExpectedConstruct::FromKeyword)?;
      let path = import_path_literal(inp)?;
      ImportKind::Wildcard(ImportWildcard::new(inp.since(star.start()), alias, path))
    }
    Some(SolKind::LBrace) => {
      let open_start = inp.here()?;
      let aliases = try_import_alias::<C>
        .separated::<SolCommaOf<'inp, C>>()
        .at_least(1)
        .delimited::<SolBraceOf<'inp, C>>()
        .collect::<ImportAliasVec<'inp, C>>()
        .parse_input(inp)?;
      expect_contextual(inp, b"from", ExpectedConstruct::FromKeyword)?;
      let path = import_path_literal(inp)?;
      ImportKind::Aliases(ImportAliases::new(inp.since(open_start), aliases, path))
    }
    _ => return Err(syntax_err(inp, ExpectedConstruct::ImportPath)?),
  };

  inp.expect(sol_kind(SolKind::Semicolon))?;
  Ok(ImportDirective::new(inp.since(start), kind))
}

// ── `using` directives ──────────────────────────────────────────────────────────────────────────

fn try_using_function<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<UsingFunction<C::Text, SimpleSpan, C::Alloc>>, C> {
  match peek_sol(inp)? {
    None | Some(SolKind::RBrace | SolKind::Comma | SolKind::Semicolon) => Ok(ParseAttempt::Decline),
    Some(SolKind::Identifier) => {
      let path = identifier_path(inp)?;
      let start = path.span().start();
      let operator = if inp.eat(sol_kind(SolKind::As))?.is_some() {
        let Some(op) = peek_sol(inp)?.and_then(as_user_defined_operator) else {
          return Err(syntax_err(inp, ExpectedConstruct::UsingOperator)?);
        };
        let op_span = inp.take();
        Some(Spanned::new(op_span, op))
      } else {
        None
      };
      Ok(ParseAttempt::Accept(UsingFunction::new(
        inp.since(start),
        path,
        operator,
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

/// Parses a `using <Lib | { f, g as + }> for <Type | *> [global];` directive.
pub fn using_directive<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, UsingDirective<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Using))?;
  let start = kw.start();

  let kind = if peek_sol(inp)? == Some(SolKind::LBrace) {
    let fns = try_using_function::<C>
      .separated::<SolCommaOf<'inp, C>>()
      .at_least(1)
      .delimited::<SolBraceOf<'inp, C>>()
      .collect::<UsingFnVec<'inp, C>>()
      .parse_input(inp)?;
    UsingKind::Functions(fns)
  } else {
    UsingKind::Library(identifier_path(inp)?)
  };

  inp.expect(sol_kind(SolKind::For))?;
  let target = if let Some(star) = inp.eat(sol_kind(SolKind::Mul))? {
    UsingTarget::Wildcard(star)
  } else {
    UsingTarget::Type(type_name(inp)?)
  };

  let global = if at_contextual(inp, b"global")? {
    Some(inp.take())
  } else {
    None
  };
  inp.expect(sol_kind(SolKind::Semicolon))?;

  Ok(UsingDirective::new(inp.since(start), kind, target, global))
}

// ── User-defined value types, structs, enums, events, errors ────────────────────────────────────

/// Parses a `type Name is ElementaryType;` user-defined value type definition.
pub fn user_defined_value_type_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, UserDefinedValueTypeDefinition<C::Text, SimpleSpan>, C> {
  let kw = inp.expect(sol_kind(SolKind::Type))?;
  let name = identifier(inp)?;
  inp.expect(sol_kind(SolKind::Is))?;
  let underlying = elementary_type_name(inp, true)?;
  inp.expect(sol_kind(SolKind::Semicolon))?;
  Ok(UserDefinedValueTypeDefinition::new(
    inp.since(kw.start()),
    name,
    underlying,
  ))
}

fn struct_member<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, StructMember<C::Text, SimpleSpan, C::Alloc>, C> {
  let ty = type_name(inp)?;
  let start = ty.span().start();
  let name = identifier(inp)?;
  inp.expect(sol_kind(SolKind::Semicolon))?;
  Ok(StructMember::new(inp.since(start), ty, name))
}

/// Parses a `struct Name { ... }` definition.
pub fn struct_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, StructDefinition<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Struct))?;
  let name = identifier(inp)?;
  let members = paryul::combinator::enclosed::<C, SolBraceOf<'inp, C>, _>(inp, struct_member)?;
  Ok(StructDefinition::new(
    inp.since(kw.start()),
    name,
    members.data,
  ))
}

fn try_enum_variant<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<Identifier<C::Text, SimpleSpan>>, C> {
  match peek_sol(inp)? {
    None | Some(SolKind::RBrace | SolKind::Comma | SolKind::Semicolon) => Ok(ParseAttempt::Decline),
    Some(SolKind::Identifier) => identifier(inp).map(ParseAttempt::Accept),
    Some(_) => {
      let span = inp.take();
      Err(Failure::new::<SyntaxError<SimpleSpan>>(SyntaxError::new(
        span,
        ExpectedConstruct::Identifier,
      )))
    }
  }
}

/// Parses an `enum Name { A, B, ... }` definition.
pub fn enum_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, EnumDefinition<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Enum))?;
  let name = identifier(inp)?;
  let variants = try_enum_variant::<C>
    .separated::<SolCommaOf<'inp, C>>()
    .delimited::<SolBraceOf<'inp, C>>()
    .collect::<IdentVec<'inp, C>>()
    .parse_input(inp)?;
  Ok(EnumDefinition::new(inp.since(kw.start()), name, variants))
}

fn try_event_param<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<EventParameter<C::Text, SimpleSpan, C::Alloc>>, C> {
  match peek_sol(inp)? {
    None
    | Some(
      SolKind::RParen | SolKind::Comma | SolKind::Semicolon | SolKind::LBrace | SolKind::RBrace,
    ) => Ok(ParseAttempt::Decline),
    Some(k) if is_type_name_start(k) => {
      let ty = type_name(inp)?;
      let start = ty.span().start();
      let indexed = inp.eat(sol_kind(SolKind::Indexed))?;
      let name = if at_valid_identifier(inp)? {
        Some(identifier(inp)?)
      } else {
        None
      };
      Ok(ParseAttempt::Accept(EventParameter::new(
        inp.since(start),
        ty,
        indexed,
        name,
      )))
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

/// Parses an `event Name(...) [anonymous];` definition.
pub fn event_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, EventDefinition<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Event))?;
  let name = identifier(inp)?;
  let parameters = try_event_param::<C>
    .separated::<SolCommaOf<'inp, C>>()
    .delimited::<SolParenOf<'inp, C>>()
    .collect::<EventParamVec<'inp, C>>()
    .parse_input(inp)?;
  let anonymous = inp.eat(sol_kind(SolKind::Anonymous))?;
  inp.expect(sol_kind(SolKind::Semicolon))?;
  Ok(EventDefinition::new(
    inp.since(kw.start()),
    name,
    parameters,
    anonymous,
  ))
}

fn try_error_param<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<ErrorParameter<C::Text, SimpleSpan, C::Alloc>>, C> {
  match peek_sol(inp)? {
    None
    | Some(
      SolKind::RParen | SolKind::Comma | SolKind::Semicolon | SolKind::LBrace | SolKind::RBrace,
    ) => Ok(ParseAttempt::Decline),
    Some(k) if is_type_name_start(k) => {
      let ty = type_name(inp)?;
      let start = ty.span().start();
      let name = if at_valid_identifier(inp)? {
        Some(identifier(inp)?)
      } else {
        None
      };
      Ok(ParseAttempt::Accept(ErrorParameter::new(
        inp.since(start),
        ty,
        name,
      )))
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

/// Parses a custom `error Name(...);` definition.
pub fn error_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ErrorDefinition<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = expect_contextual(inp, b"error", ExpectedConstruct::ErrorKeyword)?;
  let name = identifier(inp)?;
  let parameters = try_error_param::<C>
    .separated::<SolCommaOf<'inp, C>>()
    .delimited::<SolParenOf<'inp, C>>()
    .collect::<ErrorParamVec<'inp, C>>()
    .parse_input(inp)?;
  inp.expect(sol_kind(SolKind::Semicolon))?;
  Ok(ErrorDefinition::new(
    inp.since(kw.start()),
    name,
    parameters,
  ))
}

fn at_error_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, bool, C> {
  if !at_contextual(inp, b"error")? {
    return Ok(false);
  }
  let [_, second, third] = inp.kinds::<3>()?;
  Ok(second == Some(sol_kind(SolKind::Identifier)) && third == Some(sol_kind(SolKind::LParen)))
}

// ── Overrides, modifiers, state variables, functions ────────────────────────────────────────────

fn try_override_path<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<IdentifierPath<C::Text, SimpleSpan, C::Alloc>>, C> {
  match peek_sol(inp)? {
    None
    | Some(
      SolKind::RParen | SolKind::Comma | SolKind::Semicolon | SolKind::LBrace | SolKind::RBrace,
    ) => Ok(ParseAttempt::Decline),
    Some(SolKind::Identifier) => identifier_path(inp).map(ParseAttempt::Accept),
    Some(_) => {
      let span = inp.take();
      Err(Failure::new::<SyntaxError<SimpleSpan>>(SyntaxError::new(
        span,
        ExpectedConstruct::Identifier,
      )))
    }
  }
}

/// Parses an `override` or `override(A, B)` specifier.
pub fn override_specifier<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, OverrideSpecifier<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Override))?;
  let overrides = if peek_sol(inp)? == Some(SolKind::LParen) {
    try_override_path::<C>
      .separated::<SolCommaOf<'inp, C>>()
      .at_least(1)
      .delimited::<SolParenOf<'inp, C>>()
      .collect::<IdentPathVec<'inp, C>>()
      .parse_input(inp)?
  } else {
    Vec::new_in(inp.alloc())
  };
  Ok(OverrideSpecifier::new(inp.since(kw.start()), overrides))
}

/// Parses a modifier or base-constructor invocation (`onlyOwner`, `Base(1)`).
pub fn modifier_invocation<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ModifierInvocation<C::Text, SimpleSpan, C::Alloc>, C> {
  let path = identifier_path(inp)?;
  let start = path.span().start();
  let arguments = if peek_sol(inp)? == Some(SolKind::LParen) {
    Some(call_arguments(inp)?)
  } else {
    None
  };
  Ok(ModifierInvocation::new(inp.since(start), path, arguments))
}

/// Parses a contract state variable declaration (`uint256 public immutable x = 1;`).
pub fn state_variable_declaration<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, StateVariableDeclaration<C::Text, SimpleSpan, C::Alloc>, C> {
  let ty = type_name(inp)?;
  state_variable_declaration_with_type(inp, ty, false)
}

fn state_variable_declaration_with_type<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
  ty: TypeName<C::Text, SimpleSpan, C::Alloc>,
  is_file_level: bool,
) -> PResult<'inp, StateVariableDeclaration<C::Text, SimpleSpan, C::Alloc>, C> {
  let start = ty.span().start();
  let mut visibility: Option<Spanned<Visibility, SimpleSpan>> = None;
  let mut mutability: Option<Spanned<VariableMutability, SimpleSpan>> = None;
  let mut location: Option<Spanned<DataLocation, SimpleSpan>> = None;
  let mut override_spec: Option<OverrideSpecifier<C::Text, SimpleSpan, C::Alloc>> = None;

  loop {
    let Some(kind) = peek_sol(inp)? else {
      break;
    };
    if is_file_level {
      if kind == SolKind::Constant {
        let span = inp.take();
        if mutability.is_some() {
          emit_syntax(inp, span, ExpectedConstruct::DuplicateVariableMutability)?;
        } else {
          mutability = Some(Spanned::new(span, VariableMutability::Constant));
        }
        continue;
      }
      break;
    }

    match kind {
      SolKind::Public => {
        let span = inp.take();
        if visibility.is_some() {
          emit_syntax(inp, span, ExpectedConstruct::DuplicateVisibility)?;
        } else {
          visibility = Some(Spanned::new(span, Visibility::Public));
        }
      }
      SolKind::Private => {
        let span = inp.take();
        if visibility.is_some() {
          emit_syntax(inp, span, ExpectedConstruct::DuplicateVisibility)?;
        } else {
          visibility = Some(Spanned::new(span, Visibility::Private));
        }
      }
      SolKind::Internal => {
        let span = inp.take();
        if visibility.is_some() {
          emit_syntax(inp, span, ExpectedConstruct::DuplicateVisibility)?;
        } else {
          visibility = Some(Spanned::new(span, Visibility::Internal));
        }
      }
      SolKind::Constant => {
        let span = inp.take();
        if mutability.is_some() {
          emit_syntax(inp, span, ExpectedConstruct::DuplicateVariableMutability)?;
        } else {
          mutability = Some(Spanned::new(span, VariableMutability::Constant));
        }
      }
      SolKind::Immutable => {
        let span = inp.take();
        if mutability.is_some() {
          emit_syntax(inp, span, ExpectedConstruct::DuplicateVariableMutability)?;
        } else {
          mutability = Some(Spanned::new(span, VariableMutability::Immutable));
        }
      }
      SolKind::Override => {
        let ov = override_specifier(inp)?;
        if override_spec.is_some() {
          emit_syntax(inp, ov.span(), ExpectedConstruct::DuplicateOverride)?;
        } else {
          override_spec = Some(ov);
        }
      }
      SolKind::Identifier if at_contextual(inp, b"transient")? => {
        // Contextual `transient` is a storage location unless immediately followed by `;` or `=`
        // (in which case `transient` is the variable's own identifier name).
        let [_, second] = inp.kinds::<2>()?;
        if matches!(
          second,
          None | Some(CombinedKind::Sol(SolKind::Semicolon | SolKind::Assign))
        ) {
          break;
        }
        let span = inp.take();
        if location.is_some() {
          emit_syntax(inp, span, ExpectedConstruct::DuplicateDataLocation)?;
        } else {
          location = Some(Spanned::new(span, DataLocation::Transient));
        }
      }
      _ => break,
    }
  }

  let name = identifier(inp)?;
  let initializer = if inp.eat(sol_kind(SolKind::Assign))?.is_some() {
    Some(expression(inp)?)
  } else {
    None
  };
  inp.expect(sol_kind(SolKind::Semicolon))?;

  Ok(StateVariableDeclaration::new(
    inp.since(start),
    ty,
    visibility,
    mutability,
    location,
    override_spec,
    name,
    initializer,
  ))
}

/// Parses a `modifier` definition (`modifier onlyOwner() virtual override { _; }`).
pub fn modifier_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ModifierDefinition<C::Text, SimpleSpan, C::Alloc>, C> {
  let kw = inp.expect(sol_kind(SolKind::Modifier))?;
  let start = kw.start();
  let name = identifier(inp)?;
  let parameters = if peek_sol(inp)? == Some(SolKind::LParen) {
    Some(parameter_list(inp, true)?)
  } else {
    None
  };

  let mut virtual_kw = None;
  let mut override_spec: Option<OverrideSpecifier<C::Text, SimpleSpan, C::Alloc>> = None;
  loop {
    match peek_sol(inp)? {
      Some(SolKind::Virtual) => {
        let span = inp.take();
        if virtual_kw.is_some() {
          emit_syntax(inp, span, ExpectedConstruct::DuplicateVirtual)?;
        } else {
          virtual_kw = Some(span);
        }
      }
      Some(SolKind::Override) => {
        let ov = override_specifier(inp)?;
        if override_spec.is_some() {
          emit_syntax(inp, ov.span(), ExpectedConstruct::DuplicateOverride)?;
        } else {
          override_spec = Some(ov);
        }
      }
      _ => break,
    }
  }

  let body = match peek_sol(inp)? {
    Some(SolKind::Semicolon) => {
      inp.take();
      None
    }
    Some(SolKind::LBrace) => Some(modifier_block(inp)?),
    _ => return Err(syntax_err(inp, ExpectedConstruct::ModifierBody)?),
  };

  Ok(ModifierDefinition::new(
    inp.since(start),
    name,
    parameters,
    virtual_kw,
    override_spec,
    body,
  ))
}

fn function_name<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Identifier<C::Text, SimpleSpan>, C> {
  // Solidity 0.8 permits `function fallback(...)` and `function receive(...)` (with a warning).
  if matches!(peek_sol(inp)?, Some(SolKind::Fallback | SolKind::Receive)) {
    let span = inp.take();
    let text = inp.text(&span);
    return Ok(Identifier::from_parts(span, text));
  }
  identifier(inp)
}

/// Parses a `function`, `constructor`, `fallback`, or `receive` definition.
pub fn function_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, FunctionDefinition<C::Text, SimpleSpan, C::Alloc>, C> {
  let (start, kind, name) = match peek_sol(inp)? {
    Some(SolKind::Function) => {
      let kw = inp.take();
      let name = Some(function_name(inp)?);
      (kw.start(), FunctionKind::Function, name)
    }
    Some(SolKind::Constructor) => (inp.take().start(), FunctionKind::Constructor, None),
    Some(SolKind::Fallback) => (inp.take().start(), FunctionKind::Fallback, None),
    Some(SolKind::Receive) => (inp.take().start(), FunctionKind::Receive, None),
    _ => return Err(syntax_err(inp, ExpectedConstruct::ContractItem)?),
  };

  let parameters = parameter_list(inp, true)?;

  let mut visibility: Option<Spanned<Visibility, SimpleSpan>> = None;
  let mut mutability: Option<Spanned<StateMutability, SimpleSpan>> = None;
  let mut virtual_kw: Option<SimpleSpan> = None;
  let mut override_spec: Option<OverrideSpecifier<C::Text, SimpleSpan, C::Alloc>> = None;
  let mut modifiers = Vec::new_in(inp.alloc());

  loop {
    let Some(k) = peek_sol(inp)? else {
      break;
    };
    if let Some(vis) = as_visibility(k) {
      let span = inp.take();
      if visibility.is_some() {
        emit_syntax(inp, span, ExpectedConstruct::DuplicateVisibility)?;
      } else {
        visibility = Some(Spanned::new(span, vis));
      }
    } else if let Some(m) = as_state_mutability(k) {
      let span = inp.take();
      if mutability.is_some() {
        emit_syntax(inp, span, ExpectedConstruct::DuplicateStateMutability)?;
      } else {
        mutability = Some(Spanned::new(span, m));
      }
    } else if k == SolKind::Virtual {
      let span = inp.take();
      if virtual_kw.is_some() {
        emit_syntax(inp, span, ExpectedConstruct::DuplicateVirtual)?;
      } else {
        virtual_kw = Some(span);
      }
    } else if k == SolKind::Override {
      let ov = override_specifier(inp)?;
      if override_spec.is_some() {
        emit_syntax(inp, ov.span(), ExpectedConstruct::DuplicateOverride)?;
      } else {
        override_spec = Some(ov);
      }
    } else if k == SolKind::Identifier {
      let inv = modifier_invocation(inp)?;
      inp.push_into(&mut modifiers, inv)?;
    } else {
      break;
    }
  }

  let returns = if inp.eat(sol_kind(SolKind::Returns))?.is_some() {
    Some(parameter_list(inp, false)?)
  } else {
    None
  };

  let body = match peek_sol(inp)? {
    Some(SolKind::Semicolon) => {
      inp.take();
      None
    }
    Some(SolKind::LBrace) => Some(block_inner(inp, false, false)?),
    _ => return Err(syntax_err(inp, ExpectedConstruct::FunctionBody)?),
  };

  Ok(FunctionDefinition::new(
    inp.since(start),
    kind,
    name,
    parameters,
    visibility,
    mutability,
    virtual_kw,
    override_spec,
    modifiers,
    returns,
    body,
  ))
}

// ── Contracts & source units ────────────────────────────────────────────────────────────────────

fn inheritance_specifier<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, InheritanceSpecifier<C::Text, SimpleSpan, C::Alloc>, C> {
  let base = identifier_path(inp)?;
  let start = base.span().start();
  let arguments = if peek_sol(inp)? == Some(SolKind::LParen) {
    Some(call_arguments(inp)?)
  } else {
    None
  };
  Ok(InheritanceSpecifier::new(inp.since(start), base, arguments))
}

/// Parses a single declaration item inside a `contract`, `interface`, or `library`.
pub fn contract_item<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ContractItem<C::Text, SimpleSpan, C::Alloc>, C> {
  let Some(kind) = peek_sol(inp)? else {
    return Err(syntax_err(inp, ExpectedConstruct::ContractItem)?);
  };

  match kind {
    SolKind::Using => using_directive(inp).map(ContractItem::Using),
    SolKind::Struct => struct_definition(inp).map(ContractItem::Struct),
    SolKind::Enum => enum_definition(inp).map(ContractItem::Enum),
    SolKind::Type => {
      user_defined_value_type_definition(inp).map(ContractItem::UserDefinedValueType)
    }
    SolKind::Event => event_definition(inp).map(ContractItem::Event),
    SolKind::Modifier => modifier_definition(inp).map(ContractItem::Modifier),
    SolKind::Constructor | SolKind::Fallback | SolKind::Receive => {
      function_definition(inp).map(ContractItem::Function)
    }
    SolKind::Function => {
      let [_, second] = inp.kinds::<2>()?;
      if second == Some(sol_kind(SolKind::LParen)) {
        state_variable_declaration(inp).map(ContractItem::StateVariable)
      } else {
        function_definition(inp).map(ContractItem::Function)
      }
    }
    SolKind::Identifier if at_error_definition(inp)? => {
      error_definition(inp).map(ContractItem::Error)
    }
    k if is_type_name_start(k) => state_variable_declaration(inp).map(ContractItem::StateVariable),
    _ => Err(syntax_err(inp, ExpectedConstruct::ContractItem)?),
  }
}

/// Parses an `[abstract] contract`, `interface`, or `library` definition.
pub fn contract_definition<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ContractDefinition<C::Text, SimpleSpan, C::Alloc>, C> {
  let abstract_kw = inp.eat(sol_kind(SolKind::Abstract))?;
  let start = match abstract_kw {
    Some(sp) => sp.start(),
    None => inp.here()?,
  };

  let kind = if abstract_kw.is_some() {
    inp.expect(sol_kind(SolKind::Contract))?;
    ContractKind::Contract
  } else {
    match peek_sol(inp)? {
      Some(SolKind::Contract) => {
        inp.take();
        ContractKind::Contract
      }
      Some(SolKind::Interface) => {
        inp.take();
        ContractKind::Interface
      }
      Some(SolKind::Library) => {
        inp.take();
        ContractKind::Library
      }
      _ => return Err(syntax_err(inp, ExpectedConstruct::ContractKeyword)?),
    }
  };

  let name = identifier(inp)?;

  let mut bases = Vec::new_in(inp.alloc());
  let mut saw_is = false;
  let mut storage_layout = None;

  // `is Base1, Base2` and `layout at <expr>` may appear in either order in Solidity >= 0.8.29.
  loop {
    match peek_sol(inp)? {
      Some(SolKind::Is) => {
        let is_span = inp.take();
        if saw_is {
          emit_syntax(inp, is_span, ExpectedConstruct::DuplicateInheritance)?;
        }
        saw_is = true;
        let first = inheritance_specifier(inp)?;
        inp.push_into(&mut bases, first)?;
        // list-without-end: contract inheritance list ends where no `,` follows (before `layout` or `{`).
        while inp.eat(sol_kind(SolKind::Comma))?.is_some() {
          let next = inheritance_specifier(inp)?;
          inp.push_into(&mut bases, next)?;
        }
      }
      Some(SolKind::Identifier) if at_contextual(inp, b"layout")? => {
        let layout_span = inp.take();
        if storage_layout.is_some() {
          emit_syntax(inp, layout_span, ExpectedConstruct::DuplicateStorageLayout)?;
        }
        expect_contextual(inp, b"at", ExpectedConstruct::AtKeyword)?;
        storage_layout = Some(expression(inp)?);
      }
      _ => break,
    }
  }

  let items = paryul::combinator::enclosed::<C, SolBraceOf<'inp, C>, _>(inp, contract_item)?;
  Ok(ContractDefinition::new(
    inp.since(start),
    abstract_kw,
    kind,
    name,
    bases,
    storage_layout,
    items.data,
  ))
}

/// Parses a single top-level item in a Solidity source unit.
pub fn source_unit_item<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, SourceUnitItem<C::Text, SimpleSpan, C::Alloc>, C> {
  let Some(kind) = peek_sol(inp)? else {
    return Err(syntax_err(inp, ExpectedConstruct::SourceUnitItem)?);
  };

  match kind {
    SolKind::Pragma => pragma_directive(inp).map(SourceUnitItem::Pragma),
    SolKind::Import => import_directive(inp).map(SourceUnitItem::Import),
    SolKind::Using => using_directive(inp).map(SourceUnitItem::Using),
    SolKind::Abstract | SolKind::Contract | SolKind::Interface | SolKind::Library => {
      contract_definition(inp).map(SourceUnitItem::Contract)
    }
    SolKind::Struct => struct_definition(inp).map(SourceUnitItem::Struct),
    SolKind::Enum => enum_definition(inp).map(SourceUnitItem::Enum),
    SolKind::Type => {
      user_defined_value_type_definition(inp).map(SourceUnitItem::UserDefinedValueType)
    }
    SolKind::Event => event_definition(inp).map(SourceUnitItem::Event),
    SolKind::Function => {
      let [_, second] = inp.kinds::<2>()?;
      if second == Some(sol_kind(SolKind::LParen)) {
        let ty = type_name(inp)?;
        state_variable_declaration_with_type(inp, ty, true).map(SourceUnitItem::ConstantVariable)
      } else {
        function_definition(inp).map(SourceUnitItem::Function)
      }
    }
    SolKind::Identifier if at_error_definition(inp)? => {
      error_definition(inp).map(SourceUnitItem::Error)
    }
    k if is_type_name_start(k) => {
      let ty = type_name(inp)?;
      state_variable_declaration_with_type(inp, ty, true).map(SourceUnitItem::ConstantVariable)
    }
    _ => Err(syntax_err(inp, ExpectedConstruct::SourceUnitItem)?),
  }
}

/// Parses a complete Solidity source unit until end of input, allocating into `C::Alloc`.
pub fn source_unit<'inp, C: SolContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, SourceUnit<C::Text, SimpleSpan, C::Alloc>, C> {
  let start = inp.here()?;
  let mut items = Vec::new_in(inp.alloc());
  while !inp.is_end()? {
    let before = inp.offset();
    match source_unit_item(inp) {
      Ok(item) => inp.push_into(&mut items, item)?,
      Err(Failure::Halt(halt)) => return Err(Failure::Halt(halt)),
      Err(Failure::Error(err)) => {
        let err_span = head_or_eof_span(inp)?;
        inp.emit(err_span, err)?;
        if inp.offset() == before && !inp.is_end()? {
          inp.take();
        }
      }
    }
  }
  Ok(SourceUnit::new(inp.since(start), items))
}
