//! Yul grammar productions parameterized by a single [`YulContext`] bound.

use std::vec::Vec;

use lexsol::{
  tk::{
    Failure, Input, PResult, ParseAttempt,
    input::{Kind, Tok},
    problem::{
      Between, Leading, MissingElementOf, MissingSeparator, MissingSeparatorOf, Trailing,
      UnclosedOf, UnexpectedEndOf, UnexpectedSeparator, UnexpectedSeparatorOf, UnexpectedTokenOf,
    },
    punct::{Pair, Punct},
  },
  types::{
    LitNumber,
    keywords::{Break, Continue, Leave},
  },
  yul::{Lit, syntactic::TokenKind as YulTokenKind},
};
use tokora::{
  SimpleSpan,
  error::{MissingSyntax, MissingToken, Unclosed, UnexpectedToken},
  span::Spanned,
  types::Ident,
  utils::{CowStr, Expected},
};

#[cfg(feature = "evm")]
use crate::error::{InvalidPathSegment, InvalidPathSegmentData};
use crate::{
  ast::{
    Assignment, Block, DefaultCase, Expression, ForStatement, FunctionCall, FunctionDefinition,
    FunctionDefinitionArguments, FunctionDefinitionReturnParameters, FunctionName, IfStatement,
    MultipleTargetsAssignment, MultipleVariablesDeclaration, Path, PathSegment,
    SingleTargetAssignment, SingleVariableDeclaration, Statement, SwitchCase, SwitchStatement,
    VariableDeclaration, VariableName,
  },
  combinator::enclosed,
  context::{YulContext, YulToken},
  error::{
    ExpectedConstruct, InvalidFunctionName, InvalidIdentifierData, InvalidVariableName, SyntaxError,
  },
};

type PathOf<'inp, C> =
  Path<<C as YulContext<'inp>>::Text, SimpleSpan, <C as lexsol::tk::Context<'inp>>::Alloc>;
type ExprOf<'inp, C> =
  Expression<<C as YulContext<'inp>>::Text, SimpleSpan, <C as lexsol::tk::Context<'inp>>::Alloc>;
type StmtOf<'inp, C> =
  Statement<<C as YulContext<'inp>>::Text, SimpleSpan, <C as lexsol::tk::Context<'inp>>::Alloc>;
type ExprVec<'inp, C> = Vec<ExprOf<'inp, C>, <C as lexsol::tk::Context<'inp>>::Alloc>;
type StmtVec<'inp, C> = Vec<StmtOf<'inp, C>, <C as lexsol::tk::Context<'inp>>::Alloc>;
type VarNameVec<'inp, C> = Vec<
  VariableName<<C as YulContext<'inp>>::Text, SimpleSpan>,
  <C as lexsol::tk::Context<'inp>>::Alloc,
>;
type PathVec<'inp, C> = Vec<PathOf<'inp, C>, <C as lexsol::tk::Context<'inp>>::Alloc>;

// ── Kind & error helpers ────────────────────────────────────────────────────────────────────────

#[inline(always)]
fn yul_kind<'inp, C: YulContext<'inp>>(kind: YulTokenKind) -> Kind<'inp, C> {
  <Tok<'inp, C> as YulToken<'inp>>::kind_of(kind)
}

#[inline(always)]
fn as_yul<'inp, C: YulContext<'inp>>(kind: Kind<'inp, C>) -> Option<YulTokenKind> {
  <Tok<'inp, C> as YulToken<'inp>>::as_yul_kind(kind)
}

#[inline(always)]
fn peek_yul<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Option<YulTokenKind>, C> {
  Ok(inp.peek()?.and_then(as_yul::<C>))
}

#[inline]
fn head_or_eof_span<'inp, C: YulContext<'inp>>(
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
fn syntax_err<'inp, C: YulContext<'inp>>(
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
fn emit_syntax<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  span: SimpleSpan,
  expected: ExpectedConstruct,
) -> PResult<'inp, (), C> {
  inp.problem(span, SyntaxError::new(span, expected))
}

#[cold]
#[inline(never)]
fn emit_trailing_sep<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  span: SimpleSpan,
  sep_name: &'static str,
  tok: Tok<'inp, C>,
) -> PResult<'inp, (), C> {
  let ut = UnexpectedToken::of(span).with_found(tok);
  let problem = UnexpectedSeparator::<_, _, _, Trailing, _>::new(CowStr::from_static(sep_name), ut);
  inp.problem::<UnexpectedSeparatorOf<'inp, C, Trailing>>(span, problem)
}

#[cold]
#[inline(never)]
fn emit_leading_sep<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  span: SimpleSpan,
  sep_name: &'static str,
  tok: Tok<'inp, C>,
) -> PResult<'inp, (), C> {
  let ut = UnexpectedToken::of(span).with_found(tok);
  let problem = UnexpectedSeparator::<_, _, _, Leading, _>::new(CowStr::from_static(sep_name), ut);
  inp.problem::<UnexpectedSeparatorOf<'inp, C, Leading>>(span, problem)
}

#[cold]
#[inline(never)]
fn emit_missing_sep<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  at: usize,
  sep_name: &'static str,
  sep_kind: YulTokenKind,
) -> PResult<'inp, (), C> {
  let mt = MissingToken::of(at).with_expected(Expected::one(yul_kind::<C>(sep_kind)));
  let problem = MissingSeparator::<_, _, Between, _>::new(CowStr::from_static(sep_name), mt);
  inp.problem::<MissingSeparatorOf<'inp, C, Between>>(SimpleSpan::new(at, at), problem)
}

#[cold]
#[inline(never)]
fn emit_missing_elem<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  at: usize,
) -> PResult<'inp, (), C> {
  let problem = MissingSyntax::of(at);
  inp.problem::<MissingElementOf<'inp, C>>(SimpleSpan::new(at, at), problem)
}

#[cold]
#[inline(never)]
fn emit_expected_kind<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  wanted: YulTokenKind,
) -> PResult<'inp, (), C> {
  let expected = yul_kind::<C>(wanted);
  match inp.unexpected_head(expected)? {
    Some(tok_err) => {
      let span = tok_err.span();
      inp.problem::<UnexpectedTokenOf<'inp, C>>(span, tok_err)
    }
    None => {
      let end_err = inp.unexpected_end(expected);
      let at = end_err.offset();
      inp.problem::<UnexpectedEndOf<'inp, C>>(SimpleSpan::new(at, at), end_err)
    }
  }
}

/// Checks whether a token kind is a semi-identifier disallowed as a variable or function name.
#[inline]
fn invalid_ident_data(kind: YulTokenKind) -> Option<InvalidIdentifierData> {
  match kind {
    #[cfg(feature = "evm")]
    YulTokenKind::EvmBuiltin(b) => Some(InvalidIdentifierData::EvmBuiltinFunction(b)),
    YulTokenKind::Leave => Some(InvalidIdentifierData::Keyword("leave")),
    YulTokenKind::Continue => Some(InvalidIdentifierData::Keyword("continue")),
    YulTokenKind::Break => Some(InvalidIdentifierData::Keyword("break")),
    YulTokenKind::Switch => Some(InvalidIdentifierData::Keyword("switch")),
    YulTokenKind::Case => Some(InvalidIdentifierData::Keyword("case")),
    YulTokenKind::Default => Some(InvalidIdentifierData::Keyword("default")),
    YulTokenKind::Function => Some(InvalidIdentifierData::Keyword("function")),
    YulTokenKind::Let => Some(InvalidIdentifierData::Keyword("let")),
    YulTokenKind::If => Some(InvalidIdentifierData::Keyword("if")),
    YulTokenKind::For => Some(InvalidIdentifierData::Keyword("for")),
    YulTokenKind::Lit(Lit::Boolean(b)) => Some(InvalidIdentifierData::LitBool(b)),
    YulTokenKind::Lit(Lit::Number(LitNumber::Decimal(d))) => {
      Some(InvalidIdentifierData::LitDecimal(d))
    }
    YulTokenKind::Lit(Lit::Number(LitNumber::Hexadecimal(h))) => {
      Some(InvalidIdentifierData::LitHexadecimal(h))
    }
    _ => None,
  }
}

/// Checks whether a token kind can start a Yul expression.
#[inline]
const fn is_expr_start(kind: YulTokenKind) -> bool {
  match kind {
    YulTokenKind::Identifier | YulTokenKind::Lit(_) => true,
    #[cfg(feature = "evm")]
    YulTokenKind::EvmBuiltin(_) => true,
    _ => false,
  }
}

// ── Paths ───────────────────────────────────────────────────────────────────────────────────────

/// Finishes parsing a Yul path after its leading segment has already been consumed.
///
/// Following segments after `.` accept both ordinary identifiers and EVM built-in names (such as
/// `x.address` or `x.offset`). A trailing `.` with no following segment emits
/// `UnexpectedTrailingSeparator`.
fn parse_path_after_lead<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  first: PathSegment<C::Text, SimpleSpan>,
) -> PResult<'inp, Path<C::Text, SimpleSpan, C::Alloc>, C> {
  let start = first.span().start();
  let mut segments = Vec::new_in(inp.alloc());
  inp.push_into(&mut segments, first)?;

  while let Some(YulTokenKind::Dot) = peek_yul(inp)? {
    let dot_tok = inp.next()?.expect("peeked dot");
    match peek_yul(inp)? {
      Some(YulTokenKind::Identifier) => {
        let span = inp.take();
        let text = inp.text(&span);
        inp.push_into(&mut segments, PathSegment::new(Ident::new(span, text)))?;
      }
      #[cfg(feature = "evm")]
      Some(YulTokenKind::EvmBuiltin(_)) => {
        let span = inp.take();
        let text = inp.text(&span);
        inp.push_into(&mut segments, PathSegment::new(Ident::new(span, text)))?;
      }
      _ => {
        emit_trailing_sep(inp, dot_tok.span, ".", dot_tok.data)?;
        break;
      }
    }
  }

  Ok(Path::new(inp.since(start), segments))
}

/// Parses a Yul path (`x` or `x.slot` or `a.b.c`), declining if the next token cannot start one.
///
/// Under `feature = "evm"`, a leading EVM built-in token is not a valid leading path segment and
/// declines here; callers that know a path is expected in context (such as [`try_expression`] and
/// assignments) diagnose `InvalidPathSegment`.
pub fn try_path<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<PathOf<'inp, C>>, C> {
  match peek_yul(inp)? {
    Some(YulTokenKind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      let first = PathSegment::new(Ident::new(span, text));
      parse_path_after_lead(inp, first).map(ParseAttempt::Accept)
    }
    _ => Ok(ParseAttempt::Decline),
  }
}

/// Parses a mandatory Yul path.
///
/// If an EVM built-in stands in the leading position, emits [`InvalidPathSegment`] and continues
/// parsing any following `.segment`s under a recovering emitter.
pub fn path<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Path<C::Text, SimpleSpan, C::Alloc>, C> {
  match peek_yul(inp)? {
    Some(YulTokenKind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      parse_path_after_lead(inp, PathSegment::new(Ident::new(span, text)))
    }
    #[cfg(feature = "evm")]
    Some(YulTokenKind::EvmBuiltin(builtin)) => {
      let span = inp.take();
      let text = inp.text(&span);
      inp.problem(
        span,
        InvalidPathSegment::new(span, InvalidPathSegmentData::EvmBuiltinFunction(builtin)),
      )?;
      parse_path_after_lead(inp, PathSegment::new(Ident::new(span, text)))
    }
    _ => Err(syntax_err(inp, ExpectedConstruct::Path)?),
  }
}

// ── Function calls & expressions ────────────────────────────────────────────────────────────────

/// Parses the parenthesized argument list `(expr, ...)` after `name` has already been consumed.
fn parse_function_call_after_name<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  name: FunctionName<C::Text, SimpleSpan>,
) -> PResult<'inp, FunctionCall<C::Text, SimpleSpan, C::Alloc>, C> {
  let start = name.span().start();
  let args = inp.descend(|inp| parse_call_args(inp))?;
  Ok(FunctionCall::new(inp.since(start), name, args))
}

fn parse_call_args<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ExprVec<'inp, C>, C> {
  type ParenPair<'a, Cx> = <Tok<'a, Cx> as YulToken<'a>>::ParenPair;

  let open_kind =
    <<ParenPair<'inp, C> as Pair<'inp, Tok<'inp, C>>>::Open as Punct<'inp, Tok<'inp, C>>>::kind();
  let open = match inp.peek()? {
    Some(k) if ParenPair::<'inp, C>::is_open(&k) => inp.take(),
    _ => return Err(inp.unexpected(open_kind)),
  };

  let mut args = Vec::new_in(inp.alloc());
  let mut need_sep = false;

  loop {
    match inp.peek()? {
      None => {
        let problem = Unclosed::of(
          open,
          ParenPair::<'inp, C>::KIND,
          ParenPair::<'inp, C>::name(),
        );
        inp.problem::<UnclosedOf<'inp, C>>(open, problem)?;
        break;
      }
      Some(k) if ParenPair::<'inp, C>::is_close(&k) => {
        inp.take();
        break;
      }
      Some(k) => match as_yul::<C>(k) {
        Some(YulTokenKind::Comma) => {
          let comma = inp.next()?.expect("peeked comma");
          if args.is_empty() && !need_sep {
            emit_leading_sep(inp, comma.span, ",", comma.data)?;
          } else if !need_sep {
            emit_missing_elem(inp, comma.span.start())?;
          } else {
            // Normal separator after an argument — check for trailing `,` before `)` or EOF.
            match inp.peek()? {
              None => {
                emit_trailing_sep(inp, comma.span, ",", comma.data)?;
                let problem = Unclosed::of(
                  open,
                  ParenPair::<'inp, C>::KIND,
                  ParenPair::<'inp, C>::name(),
                );
                inp.problem::<UnclosedOf<'inp, C>>(open, problem)?;
                break;
              }
              Some(nk) if ParenPair::<'inp, C>::is_close(&nk) => {
                emit_trailing_sep(inp, comma.span, ",", comma.data)?;
                inp.take();
                break;
              }
              _ => {
                need_sep = false;
              }
            }
          }
        }
        Some(yk) if is_expr_start(yk) => {
          if need_sep {
            let at = inp.here()?;
            emit_missing_sep(inp, at, ",", YulTokenKind::Comma)?;
          }
          match try_expression(inp)? {
            ParseAttempt::Accept(expr) => {
              inp.push_into(&mut args, expr)?;
              need_sep = true;
            }
            ParseAttempt::Decline => {
              let span = head_or_eof_span(inp)?;
              emit_syntax(inp, span, ExpectedConstruct::Expression)?;
              inp.take();
            }
          }
        }
        _ => {
          let span = head_or_eof_span(inp)?;
          emit_syntax(inp, span, ExpectedConstruct::Expression)?;
          inp.take();
        }
      },
    }
  }

  Ok(args)
}

/// Parses a Yul function call (`add(1, 2)` or `foo()`).
pub fn function_call<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, FunctionCall<C::Text, SimpleSpan, C::Alloc>, C> {
  let name = match peek_yul(inp)? {
    Some(YulTokenKind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      FunctionName::new(Ident::new(span, text))
    }
    #[cfg(feature = "evm")]
    Some(YulTokenKind::EvmBuiltin(_)) => {
      let span = inp.take();
      let text = inp.text(&span);
      FunctionName::new(Ident::new(span, text))
    }
    _ => return Err(syntax_err(inp, ExpectedConstruct::FunctionCall)?),
  };

  parse_function_call_after_name(inp, name)
}

/// Parses a Yul expression (`literal`, `path`, or `function_call`) in a single pass with zero
/// backtracking, declining if the next token cannot start an expression.
///
/// Matches the one-pass disambiguation rule:
/// - `Lit` -> `Expression::Literal`
/// - `Identifier` followed by `(` -> `Expression::FunctionCall`
/// - `Identifier` followed by `.` -> `Expression::Path` (allowing EVM built-ins in following
///   segments; trailing `.` emits `UnexpectedTrailingSeparator`)
/// - `Identifier` otherwise -> single-segment `Expression::Path`
/// - `EvmBuiltin` (under `evm`) followed by `(` -> `Expression::FunctionCall`
/// - `EvmBuiltin` otherwise -> emits `InvalidPathSegment(EvmBuiltinFunction)` (recovering as a
///   path under a recovering emitter)
pub fn try_expression<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ParseAttempt<ExprOf<'inp, C>>, C> {
  match peek_yul(inp)? {
    Some(YulTokenKind::Lit(lit_unit)) => {
      let span = inp.take();
      let text = inp.text(&span);
      let lit = lit_unit.map(|()| text);
      Ok(ParseAttempt::Accept(Expression::Literal(Spanned::new(
        span, lit,
      ))))
    }
    Some(YulTokenKind::Identifier) => {
      let lead_span = inp.take();
      let lead_text = inp.text(&lead_span);
      let lead_ident = Ident::new(lead_span, lead_text);
      match peek_yul(inp)? {
        Some(YulTokenKind::LParen) => {
          let call = parse_function_call_after_name(inp, FunctionName::new(lead_ident))?;
          Ok(ParseAttempt::Accept(Expression::FunctionCall(call)))
        }
        Some(YulTokenKind::Dot) => {
          let p = parse_path_after_lead(inp, PathSegment::new(lead_ident))?;
          Ok(ParseAttempt::Accept(Expression::Path(p)))
        }
        _ => {
          let mut segments = Vec::new_in(inp.alloc());
          inp.push_into(&mut segments, PathSegment::new(lead_ident))?;
          Ok(ParseAttempt::Accept(Expression::Path(Path::new(
            lead_span, segments,
          ))))
        }
      }
    }
    #[cfg(feature = "evm")]
    Some(YulTokenKind::EvmBuiltin(builtin)) => {
      let lead_span = inp.take();
      let lead_text = inp.text(&lead_span);
      let lead_ident = Ident::new(lead_span, lead_text);
      match peek_yul(inp)? {
        Some(YulTokenKind::LParen) => {
          let call = parse_function_call_after_name(inp, FunctionName::new(lead_ident))?;
          Ok(ParseAttempt::Accept(Expression::FunctionCall(call)))
        }
        Some(YulTokenKind::Dot) => {
          inp.problem(
            lead_span,
            InvalidPathSegment::new(
              lead_span,
              InvalidPathSegmentData::EvmBuiltinFunction(builtin),
            ),
          )?;
          let p = parse_path_after_lead(inp, PathSegment::new(lead_ident))?;
          Ok(ParseAttempt::Accept(Expression::Path(p)))
        }
        _ => {
          inp.problem(
            lead_span,
            InvalidPathSegment::new(
              lead_span,
              InvalidPathSegmentData::EvmBuiltinFunction(builtin),
            ),
          )?;
          let mut segments = Vec::new_in(inp.alloc());
          inp.push_into(&mut segments, PathSegment::new(lead_ident))?;
          Ok(ParseAttempt::Accept(Expression::Path(Path::new(
            lead_span, segments,
          ))))
        }
      }
    }
    _ => Ok(ParseAttempt::Decline),
  }
}

/// Parses a mandatory Yul expression.
pub fn expression<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Expression<C::Text, SimpleSpan, C::Alloc>, C> {
  match try_expression(inp)? {
    ParseAttempt::Accept(expr) => Ok(expr),
    ParseAttempt::Decline => Err(syntax_err(inp, ExpectedConstruct::Expression)?),
  }
}

// ── Identifier helpers for declarations & function definitions ──────────────────────────────────

fn parse_variable_name<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, VariableName<C::Text, SimpleSpan>, C> {
  match peek_yul(inp)? {
    Some(YulTokenKind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      Ok(VariableName::new(Ident::new(span, text)))
    }
    Some(other) => {
      if let Some(data) = invalid_ident_data(other) {
        let span = inp.take();
        let text = inp.text(&span);
        inp.problem(span, InvalidVariableName::new(span, data))?;
        Ok(VariableName::new(Ident::new(span, text)))
      } else {
        Err(syntax_err(inp, ExpectedConstruct::VariableName)?)
      }
    }
    None => Err(syntax_err(inp, ExpectedConstruct::VariableName)?),
  }
}

fn parse_function_name<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, FunctionName<C::Text, SimpleSpan>, C> {
  match peek_yul(inp)? {
    Some(YulTokenKind::Identifier) => {
      let span = inp.take();
      let text = inp.text(&span);
      Ok(FunctionName::new(Ident::new(span, text)))
    }
    Some(other) => {
      if let Some(data) = invalid_ident_data(other) {
        let span = inp.take();
        let text = inp.text(&span);
        inp.problem(span, InvalidFunctionName::new(span, data))?;
        Ok(FunctionName::new(Ident::new(span, text)))
      } else {
        Err(syntax_err(inp, ExpectedConstruct::FunctionName)?)
      }
    }
    None => Err(syntax_err(inp, ExpectedConstruct::FunctionName)?),
  }
}

// ── Variable declaration ────────────────────────────────────────────────────────────────────────

/// Parses a Yul `let` variable declaration (`let x`, `let x := expr`, `let a, b := foo()`).
pub fn variable_declaration<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, VariableDeclaration<C::Text, SimpleSpan, C::Alloc>, C> {
  let let_span = inp.expect(yul_kind::<C>(YulTokenKind::Let))?;
  let start = let_span.start();

  let mut first = Some(parse_variable_name(inp)?);
  let mut rest: Option<VarNameVec<'inp, C>> = None;

  while let Some(YulTokenKind::Comma) = peek_yul(inp)? {
    let comma = inp.next()?.expect("peeked comma");
    match peek_yul(inp)? {
      Some(YulTokenKind::ColonAssign | YulTokenKind::RBrace) | None => {
        emit_trailing_sep(inp, comma.span, ",", comma.data)?;
        break;
      }
      Some(YulTokenKind::Comma) => {
        emit_missing_elem(inp, comma.span.end())?;
        continue;
      }
      _ => {
        let next_name = parse_variable_name(inp)?;
        match &mut rest {
          Some(vec) => inp.push_into(vec, next_name)?,
          None => {
            let mut vec = Vec::new_in(inp.alloc());
            inp.push_into(&mut vec, first.take().expect("first name present"))?;
            inp.push_into(&mut vec, next_name)?;
            rest = Some(vec);
          }
        }
      }
    }
  }

  let has_assign = inp.eat(yul_kind::<C>(YulTokenKind::ColonAssign))?.is_some();

  match rest {
    None => {
      let value = if has_assign {
        match try_expression(inp)? {
          ParseAttempt::Accept(expr) => Some(expr),
          ParseAttempt::Decline => {
            let span = head_or_eof_span(inp)?;
            emit_syntax(inp, span, ExpectedConstruct::Expression)?;
            None
          }
        }
      } else {
        None
      };
      Ok(VariableDeclaration::Single(SingleVariableDeclaration::new(
        inp.since(start),
        first.expect("first name present"),
        value,
      )))
    }
    Some(names) => {
      let value = if has_assign {
        match peek_yul(inp)? {
          Some(YulTokenKind::Identifier) => {
            let call = function_call(inp)?;
            Some(call)
          }
          #[cfg(feature = "evm")]
          Some(YulTokenKind::EvmBuiltin(_)) => {
            let call = function_call(inp)?;
            Some(call)
          }
          _ => {
            let span = head_or_eof_span(inp)?;
            emit_syntax(inp, span, ExpectedConstruct::FunctionCall)?;
            None
          }
        }
      } else {
        None
      };
      Ok(VariableDeclaration::Multiple(
        MultipleVariablesDeclaration::new(inp.since(start), names, value),
      ))
    }
  }
}

// ── Assignment ──────────────────────────────────────────────────────────────────────────────────

fn parse_assignment_after_first<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  first_path: Path<C::Text, SimpleSpan, C::Alloc>,
) -> PResult<'inp, Assignment<C::Text, SimpleSpan, C::Alloc>, C> {
  let start = first_path.span().start();
  let mut first = Some(first_path);
  let mut rest: Option<PathVec<'inp, C>> = None;

  while let Some(YulTokenKind::Comma) = peek_yul(inp)? {
    let comma = inp.next()?.expect("peeked comma");
    match peek_yul(inp)? {
      Some(YulTokenKind::ColonAssign | YulTokenKind::RBrace) | None => {
        emit_trailing_sep(inp, comma.span, ",", comma.data)?;
        break;
      }
      Some(YulTokenKind::Comma) => {
        emit_missing_elem(inp, comma.span.end())?;
        continue;
      }
      _ => {
        let next_path = path(inp)?;
        match &mut rest {
          Some(vec) => inp.push_into(vec, next_path)?,
          None => {
            let mut vec = Vec::new_in(inp.alloc());
            inp.push_into(&mut vec, first.take().expect("first path present"))?;
            inp.push_into(&mut vec, next_path)?;
            rest = Some(vec);
          }
        }
      }
    }
  }

  let has_assign = if inp.eat(yul_kind::<C>(YulTokenKind::ColonAssign))?.is_some() {
    true
  } else {
    emit_expected_kind(inp, YulTokenKind::ColonAssign)?;
    false
  };

  match rest {
    None => {
      let first = first.expect("first path present");
      if !has_assign {
        return Ok(Assignment::Single(SingleTargetAssignment::new_partial(
          inp.since(start),
          first,
        )));
      }
      match try_expression(inp)? {
        ParseAttempt::Accept(expr) => Ok(Assignment::Single(SingleTargetAssignment::new(
          inp.since(start),
          first,
          expr,
        ))),
        ParseAttempt::Decline => {
          let span = head_or_eof_span(inp)?;
          emit_syntax(inp, span, ExpectedConstruct::Expression)?;
          Ok(Assignment::Single(SingleTargetAssignment::new_partial(
            inp.since(start),
            first,
          )))
        }
      }
    }
    Some(paths) => {
      if !has_assign {
        return Ok(Assignment::Multiple(
          MultipleTargetsAssignment::new_partial(inp.since(start), paths),
        ));
      }
      match peek_yul(inp)? {
        Some(YulTokenKind::Identifier) => {
          let call = function_call(inp)?;
          Ok(Assignment::Multiple(MultipleTargetsAssignment::new(
            inp.since(start),
            paths,
            call,
          )))
        }
        #[cfg(feature = "evm")]
        Some(YulTokenKind::EvmBuiltin(_)) => {
          let call = function_call(inp)?;
          Ok(Assignment::Multiple(MultipleTargetsAssignment::new(
            inp.since(start),
            paths,
            call,
          )))
        }
        _ => {
          let span = head_or_eof_span(inp)?;
          emit_syntax(inp, span, ExpectedConstruct::FunctionCall)?;
          Ok(Assignment::Multiple(
            MultipleTargetsAssignment::new_partial(inp.since(start), paths),
          ))
        }
      }
    }
  }
}

// ── Control flow & function definitions ─────────────────────────────────────────────────────────

/// Parses a Yul `if` statement (`if cond { ... }`).
pub fn if_statement<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, IfStatement<C::Text, SimpleSpan, C::Alloc>, C> {
  let if_span = inp.expect(yul_kind::<C>(YulTokenKind::If))?;
  let condition = expression(inp)?;
  let body = block(inp)?;
  Ok(IfStatement::new(
    inp.since(if_span.start()),
    condition,
    body,
  ))
}

/// Parses a Yul `for` loop (`for { init } cond { post } { body }`).
pub fn for_statement<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, ForStatement<C::Text, SimpleSpan, C::Alloc>, C> {
  let for_span = inp.expect(yul_kind::<C>(YulTokenKind::For))?;
  let init = block(inp)?;
  let condition = expression(inp)?;
  let post = block(inp)?;
  let body = block(inp)?;
  Ok(ForStatement::new(
    inp.since(for_span.start()),
    init,
    condition,
    post,
    body,
  ))
}

/// Parses a Yul `switch` statement (`switch expr case 0 { ... } default { ... }`).
pub fn switch_statement<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, SwitchStatement<C::Text, SimpleSpan, C::Alloc>, C> {
  let switch_span = inp.expect(yul_kind::<C>(YulTokenKind::Switch))?;
  let start = switch_span.start();
  let expr = expression(inp)?;

  let mut cases = Vec::new_in(inp.alloc());
  let mut default: Option<DefaultCase<C::Text, SimpleSpan, C::Alloc>> = None;

  loop {
    match peek_yul(inp)? {
      Some(YulTokenKind::Case) => {
        let case_span = inp.take();
        if default.is_some() {
          emit_syntax(inp, case_span, ExpectedConstruct::CaseAfterDefault)?;
        }
        let lit = match peek_yul(inp)? {
          Some(YulTokenKind::Lit(lit_unit)) => {
            let span = inp.take();
            let text = inp.text(&span);
            Spanned::new(span, lit_unit.map(|()| text))
          }
          _ => return Err(syntax_err(inp, ExpectedConstruct::Literal)?),
        };
        let body = block(inp)?;
        let arm = SwitchCase::new(inp.since(case_span.start()), lit, body);
        inp.push_into(&mut cases, arm)?;
      }
      Some(YulTokenKind::Default) => {
        let def_span = inp.take();
        let body = block(inp)?;
        let arm = DefaultCase::new(inp.since(def_span.start()), body);
        if default.is_some() {
          emit_syntax(inp, def_span, ExpectedConstruct::DuplicateDefault)?;
        } else {
          default = Some(arm);
        }
      }
      _ => break,
    }
  }

  if cases.is_empty() && default.is_none() {
    let span = head_or_eof_span(inp)?;
    emit_syntax(inp, span, ExpectedConstruct::SwitchArm)?;
  }

  Ok(SwitchStatement::new(inp.since(start), expr, cases, default))
}

fn parse_function_def_args<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, FunctionDefinitionArguments<C::Text, SimpleSpan, C::Alloc>, C> {
  type ParenPair<'a, Cx> = <Tok<'a, Cx> as YulToken<'a>>::ParenPair;

  let open_kind =
    <<ParenPair<'inp, C> as Pair<'inp, Tok<'inp, C>>>::Open as Punct<'inp, Tok<'inp, C>>>::kind();
  let start = inp.here()?;
  let open = match inp.peek()? {
    Some(k) if ParenPair::<'inp, C>::is_open(&k) => inp.take(),
    _ => return Err(inp.unexpected(open_kind)),
  };

  let mut params = Vec::new_in(inp.alloc());
  let mut need_sep = false;

  loop {
    match inp.peek()? {
      None => {
        let problem = Unclosed::of(
          open,
          ParenPair::<'inp, C>::KIND,
          ParenPair::<'inp, C>::name(),
        );
        inp.problem::<UnclosedOf<'inp, C>>(open, problem)?;
        break;
      }
      Some(k) if ParenPair::<'inp, C>::is_close(&k) => {
        inp.take();
        break;
      }
      Some(k) => match as_yul::<C>(k) {
        Some(YulTokenKind::Comma) => {
          let comma = inp.next()?.expect("peeked comma");
          if params.is_empty() && !need_sep {
            emit_leading_sep(inp, comma.span, ",", comma.data)?;
          } else if !need_sep {
            emit_missing_elem(inp, comma.span.start())?;
          } else {
            match inp.peek()? {
              None => {
                emit_trailing_sep(inp, comma.span, ",", comma.data)?;
                let problem = Unclosed::of(
                  open,
                  ParenPair::<'inp, C>::KIND,
                  ParenPair::<'inp, C>::name(),
                );
                inp.problem::<UnclosedOf<'inp, C>>(open, problem)?;
                break;
              }
              Some(nk) if ParenPair::<'inp, C>::is_close(&nk) => {
                emit_trailing_sep(inp, comma.span, ",", comma.data)?;
                inp.take();
                break;
              }
              _ => {
                need_sep = false;
              }
            }
          }
        }
        Some(YulTokenKind::Identifier) => {
          if need_sep {
            let at = inp.here()?;
            emit_missing_sep(inp, at, ",", YulTokenKind::Comma)?;
          }
          let span = inp.take();
          let text = inp.text(&span);
          inp.push_into(&mut params, VariableName::new(Ident::new(span, text)))?;
          need_sep = true;
        }
        Some(other) => {
          if let Some(data) = invalid_ident_data(other) {
            if need_sep {
              let at = inp.here()?;
              emit_missing_sep(inp, at, ",", YulTokenKind::Comma)?;
            }
            let span = inp.take();
            let text = inp.text(&span);
            inp.problem(span, InvalidVariableName::new(span, data))?;
            inp.push_into(&mut params, VariableName::new(Ident::new(span, text)))?;
            need_sep = true;
          } else {
            let span = head_or_eof_span(inp)?;
            emit_syntax(inp, span, ExpectedConstruct::VariableName)?;
            inp.take();
          }
        }
        None => {
          let span = head_or_eof_span(inp)?;
          emit_syntax(inp, span, ExpectedConstruct::VariableName)?;
          inp.take();
        }
      },
    }
  }

  Ok(FunctionDefinitionArguments::new(inp.since(start), params))
}

fn parse_function_def_returns<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
  arrow_start: usize,
) -> PResult<'inp, FunctionDefinitionReturnParameters<C::Text, SimpleSpan, C::Alloc>, C> {
  let mut returns = Vec::new_in(inp.alloc());
  let first = parse_variable_name(inp)?;
  inp.push_into(&mut returns, first)?;

  while let Some(YulTokenKind::Comma) = peek_yul(inp)? {
    let comma = inp.next()?.expect("peeked comma");
    match peek_yul(inp)? {
      Some(YulTokenKind::LBrace | YulTokenKind::RBrace) | None => {
        emit_trailing_sep(inp, comma.span, ",", comma.data)?;
        break;
      }
      Some(YulTokenKind::Comma) => {
        emit_missing_elem(inp, comma.span.end())?;
        continue;
      }
      _ => {
        let next_ret = parse_variable_name(inp)?;
        inp.push_into(&mut returns, next_ret)?;
      }
    }
  }

  Ok(FunctionDefinitionReturnParameters::new(
    inp.since(arrow_start),
    returns,
  ))
}

/// Parses a Yul function definition (`function f(a, b) -> r { ... }`).
pub fn function_definition<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, FunctionDefinition<C::Text, SimpleSpan, C::Alloc>, C> {
  let fn_span = inp.expect(yul_kind::<C>(YulTokenKind::Function))?;
  let start = fn_span.start();

  let name = parse_function_name(inp)?;
  let arguments = parse_function_def_args(inp)?;

  let return_parameters = match inp.eat(yul_kind::<C>(YulTokenKind::ThinArrow))? {
    Some(arrow_span) => Some(parse_function_def_returns(inp, arrow_span.start())?),
    None => None,
  };

  let body = block(inp)?;
  Ok(FunctionDefinition::new(
    inp.since(start),
    name,
    arguments,
    return_parameters,
    body,
  ))
}

// ── Blocks, statements & top-level programs ─────────────────────────────────────────────────────

/// Parses a Yul block (`{ stmt* }`), enforcing recursion depth via [`Input::descend`].
pub fn block<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Block<C::Text, SimpleSpan, C::Alloc>, C> {
  type BracePair<'a, Cx> = <Tok<'a, Cx> as YulToken<'a>>::BracePair;

  let spanned = inp.descend(|inp| enclosed::<C, BracePair<'inp, C>, _>(inp, statement))?;
  Ok(Block::new(spanned.span, spanned.data))
}

/// Parses a single Yul statement.
///
/// Larger compound forms (`For`, `Switch`, `FunctionDefinition`) are allocated via [`Input::boxed`]
/// in `C::Alloc`, stopping with `Halt::Memory` on exhaustion rather than touching the global heap.
pub fn statement<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, Statement<C::Text, SimpleSpan, C::Alloc>, C> {
  match peek_yul(inp)? {
    Some(YulTokenKind::LBrace) => block(inp).map(Statement::Block),
    Some(YulTokenKind::Let) => variable_declaration(inp).map(Statement::VariableDeclaration),
    Some(YulTokenKind::If) => if_statement(inp).map(Statement::If),
    Some(YulTokenKind::For) => {
      let stmt = for_statement(inp)?;
      Ok(Statement::For(inp.boxed(stmt)?))
    }
    Some(YulTokenKind::Switch) => {
      let stmt = switch_statement(inp)?;
      Ok(Statement::Switch(inp.boxed(stmt)?))
    }
    Some(YulTokenKind::Function) => {
      let stmt = function_definition(inp)?;
      Ok(Statement::FunctionDefinition(inp.boxed(stmt)?))
    }
    Some(YulTokenKind::Leave) => {
      let span = inp.take();
      Ok(Statement::Leave(Leave::new(span)))
    }
    Some(YulTokenKind::Break) => {
      let span = inp.take();
      Ok(Statement::Break(Break::new(span)))
    }
    Some(YulTokenKind::Continue) => {
      let span = inp.take();
      Ok(Statement::Continue(Continue::new(span)))
    }
    Some(YulTokenKind::Identifier) => {
      let lead_span = inp.take();
      let lead_text = inp.text(&lead_span);
      let lead_ident = Ident::new(lead_span, lead_text);
      if peek_yul(inp)? == Some(YulTokenKind::LParen) {
        parse_function_call_after_name(inp, FunctionName::new(lead_ident))
          .map(Statement::FunctionCall)
      } else {
        let first_path = parse_path_after_lead(inp, PathSegment::new(lead_ident))?;
        parse_assignment_after_first(inp, first_path).map(Statement::Assignment)
      }
    }
    #[cfg(feature = "evm")]
    Some(YulTokenKind::EvmBuiltin(builtin)) => {
      let lead_span = inp.take();
      let lead_text = inp.text(&lead_span);
      let lead_ident = Ident::new(lead_span, lead_text);
      if peek_yul(inp)? == Some(YulTokenKind::LParen) {
        parse_function_call_after_name(inp, FunctionName::new(lead_ident))
          .map(Statement::FunctionCall)
      } else {
        inp.problem(
          lead_span,
          InvalidPathSegment::new(
            lead_span,
            InvalidPathSegmentData::EvmBuiltinFunction(builtin),
          ),
        )?;
        let first_path = parse_path_after_lead(inp, PathSegment::new(lead_ident))?;
        parse_assignment_after_first(inp, first_path).map(Statement::Assignment)
      }
    }
    _ => Err(syntax_err(inp, ExpectedConstruct::Statement)?),
  }
}

/// Parses a sequence of Yul statements until end of input, allocating into `C::Alloc`.
pub fn program<'inp, C: YulContext<'inp>>(
  inp: &mut Input<'inp, C>,
) -> PResult<'inp, StmtVec<'inp, C>, C> {
  let mut stmts = Vec::new_in(inp.alloc());
  while !inp.is_end()? {
    let before = inp.offset();
    match statement(inp) {
      Ok(stmt) => inp.push_into(&mut stmts, stmt)?,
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
  Ok(stmts)
}
