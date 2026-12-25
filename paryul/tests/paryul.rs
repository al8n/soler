#![cfg(any(feature = "std", feature = "alloc"))]

extern crate alloc;

use alloc::{format, string::ToString, vec::Vec};

use lexsol::tk::{Failure, Halt, Input, Limits, Parts, Verbose, parse::parse_in};
#[cfg(feature = "evm")]
use paryul::error::InvalidPathSegmentData;
use paryul::{
  YulFatalContext, YulVerboseContext,
  ast::{
    Assignment, Block, Expression, FunctionCall, FunctionName, Path, PathSegment, Statement,
    VariableDeclaration,
  },
  error::{Error, ExpectedConstruct, InvalidIdentifierData},
  parse_block, parse_block_in, parse_expression, parse_program, parse_program_in, parse_statement,
};
use tokora::{SimpleSpan, types::Ident};

#[test]
fn parses_all_yul_statements_and_expressions() {
  let src = r#"{
    let x := 1
    let y
    let a, b := foo(1, 0xff, true, false, "hi", hex"deadbeef")
    let c, d
    x := add(x, y)
    a, b := bar(x.slot, x.offset)
    if eq(x, 1) {
      leave
    }
    for { let i := 0 } lt(i, 10) { i := add(i, 1) } {
      if iszero(i) { continue }
      break
    }
    switch x
    case 0 { mstore(0, 1) }
    case 0x01 { mstore(0, 2) }
    default { revert(0, 0) }
    function helper(p, q) -> r1, r2 {
      r1 := add(p, q)
      r2 := sub(p, q)
    }
    {
      nop()
    }
  }"#;

  let block = parse_block(src).expect("valid Yul block");
  assert_eq!(block.statements().len(), 11);
  assert!(block.statements()[0].is_variable_declaration());
  assert!(block.statements()[1].is_variable_declaration());
  assert!(block.statements()[2].is_variable_declaration());
  assert!(block.statements()[3].is_variable_declaration());
  assert!(block.statements()[4].is_assignment());
  assert!(block.statements()[5].is_assignment());
  assert!(block.statements()[6].is_if());
  assert!(block.statements()[7].is_for());
  assert!(block.statements()[8].is_switch());
  assert!(block.statements()[9].is_function_definition());
  assert!(block.statements()[10].is_block());

  // Display round-trip reparses to an equivalent structure.
  let printed = block.to_string();
  let reparsed = parse_block(printed.as_str()).expect("printed block must reparse");
  assert_eq!(reparsed.statements().len(), block.statements().len());
  assert_eq!(reparsed.to_string(), printed);
}

#[test]
fn expression_and_path_rules_match_owner_design() {
  // Single-segment path
  let expr = parse_expression("foo").expect("path");
  let p = expr.unwrap_path_ref();
  assert_eq!(p.span(), SimpleSpan::new(0, 3));
  assert_eq!(p.segments().len(), 1);
  assert_eq!(p.segments()[0].source_ref(), &"foo");

  // Multi-segment path with ordinary identifiers
  let expr = parse_expression("a.b.c").expect("multi path");
  let p = expr.unwrap_path_ref();
  assert_eq!(p.span(), SimpleSpan::new(0, 5));
  assert_eq!(p.segments().len(), 3);
  assert_eq!(p.to_string(), "a.b.c");

  // Function call with ordinary identifier
  let expr = parse_expression("foo(1, bar(2))").expect("call");
  let call = expr.unwrap_function_call_ref();
  assert_eq!(call.name().source_ref(), &"foo");
  assert_eq!(call.arguments().len(), 2);
  assert_eq!(call.to_string(), "foo(1, bar(2))");

  // Trailing dot emits UnexpectedTrailingSeparator
  let err = parse_expression("x.").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::UnexpectedTrailingSeparator(_))
  ));

  // Under Verbose, trailing dot recovers with the leading segment.
  let parts = Parts::new_in(Verbose::new_in(std::alloc::Global), std::alloc::Global);
  let (res, parts) = parse_in::<YulVerboseContext<'_, str>, _>(paryul::expression, "x.", parts);
  let expr = res.expect("recovers trailing dot");
  assert_eq!(expr.unwrap_path_ref().segments().len(), 1);
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 1);
  assert!(errs[0].1.is_unexpected_trailing_separator());

  // Literals
  assert!(parse_expression("42").expect("dec").is_literal());
  assert!(parse_expression("0x1a").expect("hex").is_literal());
  assert!(parse_expression("true").expect("bool").is_literal());
  assert!(parse_expression("\"abc\"").expect("str").is_literal());
  assert!(
    parse_expression("hex\"abcd\"")
      .expect("hex str")
      .is_literal()
  );
}

#[cfg(feature = "evm")]
#[test]
fn evm_builtin_in_call_and_following_path_segment_vs_leading_path_segment() {
  // Valid: EVM built-in as function call target
  let call = parse_expression("add(1, mload(0))").expect("evm call");
  assert_eq!(call.unwrap_function_call_ref().name().source_ref(), &"add");

  // Valid: EVM built-in as FOLLOWING path segment (e.g. x.address, x.offset)
  let path = parse_expression("x.address.offset").expect("following evm segment");
  let p = path.unwrap_path_ref();
  assert_eq!(p.segments().len(), 3);
  assert_eq!(p.segments()[0].source_ref(), &"x");
  assert_eq!(p.segments()[1].source_ref(), &"address");
  assert_eq!(p.segments()[2].source_ref(), &"offset");

  // Invalid: EVM built-in as LEADING path segment (bare)
  let err = parse_expression("add").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::InvalidPathSegment(ref e))
      if matches!(e.data(), InvalidPathSegmentData::EvmBuiltinFunction(_))
  ));

  // Invalid: EVM built-in as LEADING path segment before `.`
  let err = parse_expression("add.slot").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::InvalidPathSegment(ref e))
      if matches!(e.data(), InvalidPathSegmentData::EvmBuiltinFunction(_))
  ));

  // Under Verbose, `add.slot` records InvalidPathSegment once and recovers `Path(["add", "slot"])`.
  let parts = Parts::new_in(Verbose::new_in(std::alloc::Global), std::alloc::Global);
  let (res, parts) =
    parse_in::<YulVerboseContext<'_, str>, _>(paryul::expression, "add.slot", parts);
  let p = res.expect("recovers").unwrap_path();
  assert_eq!(p.segments().len(), 2);
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 1);
  assert!(errs[0].1.is_invalid_path_segment());

  // Version-gated built-in `mcopy`: valid Yul function name on London, invalid on default Osaka.
  let mcopy_src = "{ function mcopy(a, b) -> c { c := a } }";
  let london = lexsol::State::yul().with_evm_version(lexsol::EvmVersion::London);
  let mut inp =
    Input::<YulFatalContext<'_, str>>::with(mcopy_src, london, lexsol::tk::Fatal, Limits::DEFAULT);
  let b = paryul::block(&mut inp).expect("mcopy is an identifier on London");
  assert_eq!(b.statements().len(), 1);

  let err = parse_block(mcopy_src).unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::InvalidFunctionName(ref e))
      if matches!(e.data(), InvalidIdentifierData::EvmBuiltinFunction(lexsol::yul::EvmBuiltinFunction::MCOPY))
  ));
}

#[test]
fn variable_declarations_and_assignments_edge_cases() {
  // Multi-target assignment requires function call on RHS
  let stmt = parse_statement("a, b.slot := foo(1)").expect("multi assign");
  assert!(matches!(
    stmt,
    Statement::Assignment(Assignment::Multiple(_))
  ));

  let err = parse_statement("a, b := 42").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::Syntax(ref s)) if s.expected() == ExpectedConstruct::FunctionCall
  ));

  // Multi-variable declaration requires function call on RHS
  let stmt = parse_statement("let a, b := foo()").expect("multi let");
  assert!(matches!(
    stmt,
    Statement::VariableDeclaration(VariableDeclaration::Multiple(_))
  ));

  let err = parse_statement("let a, b := 1").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::Syntax(ref s)) if s.expected() == ExpectedConstruct::FunctionCall
  ));

  // Semi-identifier recovery under Verbose for `let if := 1` and `function for() {}`
  let (res, parts) = parse_block_in("{ let if := 1 function for() {} }", std::alloc::Global);
  let block = res.expect("recovers semi-identifiers");
  assert_eq!(block.statements().len(), 2);
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 2);
  assert!(matches!(
    errs[0].1,
    Error::InvalidVariableName(e) if matches!(e.data(), InvalidIdentifierData::Keyword("if"))
  ));
  assert!(matches!(
    errs[1].1,
    Error::InvalidFunctionName(e) if matches!(e.data(), InvalidIdentifierData::Keyword("for"))
  ));
}

#[test]
fn switch_and_delimiter_error_diagnostics() {
  // Switch with only default is valid
  let stmt = parse_statement("switch x default { leave }").expect("default-only switch");
  assert!(stmt.is_switch());

  // Switch with no arms
  let err = parse_statement("switch x").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::Syntax(ref s)) if s.expected() == ExpectedConstruct::SwitchArm
  ));

  // Duplicate default and case after default under Verbose
  let (res, parts) = parse_block_in(
    "{ switch x default { } default { } case 1 { } }",
    std::alloc::Global,
  );
  assert!(res.is_ok());
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 2);
  assert!(matches!(
    errs[0].1,
    Error::Syntax(s) if s.expected() == ExpectedConstruct::DuplicateDefault
  ));
  assert!(matches!(
    errs[1].1,
    Error::Syntax(s) if s.expected() == ExpectedConstruct::CaseAfterDefault
  ));

  // Unclosed block reports Unclosed at `{`
  let err = parse_block("{ let x := 1").unwrap_err();
  assert!(
    matches!(err, Failure::Error(Error::Unclosed(ref u)) if u.span() == SimpleSpan::new(0, 1))
  );

  // Unclosed function call reports Unclosed at `(`
  let err = parse_expression("foo(1, 2").unwrap_err();
  assert!(
    matches!(err, Failure::Error(Error::Unclosed(ref u)) if u.span() == SimpleSpan::new(3, 4))
  );

  // Leading, trailing, consecutive, and missing commas in call args under Verbose
  let (res, parts) = parse_block_in("{ f(, 1, , 2 3,) }", std::alloc::Global);
  let block = res.expect("recovers call arg list");
  assert_eq!(block.statements().len(), 1);
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 4);
  assert!(errs[0].1.is_unexpected_leading_separator());
  assert!(errs[1].1.is_missing_element());
  assert!(errs[2].1.is_missing_separator());
  assert!(errs[3].1.is_unexpected_trailing_separator());

  // Same separator recovery on function parameter lists via tokora Repetition
  let (res, parts) = parse_block_in("{ function f(, a, , b c,) {} }", std::alloc::Global);
  let block = res.expect("recovers param list");
  assert_eq!(block.statements().len(), 1);
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 4);
  assert!(errs[0].1.is_unexpected_leading_separator());
  assert!(errs[1].1.is_missing_element());
  assert!(errs[2].1.is_missing_separator());
  assert!(errs[3].1.is_unexpected_trailing_separator());

  // Non-expression token recovery inside call arguments via tokora Repetition
  let (res, parts) = parse_block_in("{ f(1, let, 2) }", std::alloc::Global);
  let block = res.expect("recovers bad arg token");
  assert_eq!(block.statements().len(), 1);
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 1);
  assert!(matches!(
    errs[0].1,
    Error::Syntax(s) if s.expected() == ExpectedConstruct::Expression
  ));
}

#[test]
#[ignore = "next pin: tokora reports trailing separator before unclosed delimiter"]
fn trailing_comma_before_eof_reports_trailing_separator_first() {
  let err = parse_expression("f(1,").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::UnexpectedTrailingSeparator(_))
  ));

  let parts = Parts::new_in(Verbose::new_in(std::alloc::Global), std::alloc::Global);
  let (res, parts) = parse_in::<YulVerboseContext<'_, str>, _>(paryul::expression, "f(1,", parts);
  assert!(res.is_ok());
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 2);
  assert!(errs[0].1.is_unexpected_trailing_separator());
  assert!(errs[1].1.is_unclosed());
}

#[test]
#[ignore = "next pin: tokora reports missing separator before element diagnostic"]
fn missing_comma_before_invalid_param_reports_missing_separator_first() {
  let (res, parts) = parse_block_in("{ function f(a if) {} }", std::alloc::Global);
  assert!(res.is_ok());
  let errs: Vec<_> = parts.emitter.errors().collect();
  assert_eq!(errs.len(), 2);
  assert!(errs[0].1.is_missing_separator());
  assert!(errs[1].1.is_invalid_variable_name());
}

#[test]
fn limits_depth_budget_and_incomplete_halt_cleanly() {
  // Depth limit on nested blocks
  let deep = "{ { { { } } } }";
  let limits = Limits::DEFAULT.with_levels(2);
  let mut inp =
    Input::<YulFatalContext<'_, str>>::with(deep, lexsol::State::yul(), lexsol::tk::Fatal, limits);
  let err = paryul::block(&mut inp).unwrap_err();
  assert!(matches!(err, Failure::Halt(Halt::Depth { .. })));

  // Depth limit on nested function calls
  let deep_call = "f(f(f(1)))";
  let mut inp = Input::<YulFatalContext<'_, str>>::with(
    deep_call,
    lexsol::State::yul(),
    lexsol::tk::Fatal,
    limits,
  );
  let err = paryul::expression(&mut inp).unwrap_err();
  assert!(matches!(err, Failure::Halt(Halt::Depth { .. })));

  // Item budget limit
  let budget_limits = Limits::DEFAULT.with_items(3);
  let mut inp = Input::<YulFatalContext<'_, str>>::with(
    "{ let x := 1 let y := 2 }",
    lexsol::State::yul(),
    lexsol::tk::Fatal,
    budget_limits,
  );
  let err = paryul::block(&mut inp).unwrap_err();
  assert!(matches!(err, Failure::Halt(Halt::Budget { .. })));

  // Non-final partial prefix stops with Halt::Incomplete
  let partial_limits = Limits::DEFAULT.with_is_final(false);
  let mut inp = Input::<YulFatalContext<'_, str>>::with(
    "{ let x := 1",
    lexsol::State::yul(),
    lexsol::tk::Fatal,
    partial_limits,
  );
  let err = paryul::block(&mut inp).unwrap_err();
  assert!(matches!(err, Failure::Halt(Halt::Incomplete { .. })));
}

#[test]
fn supports_all_source_text_backings() {
  let src = "{ let x := add(1, 2) }";

  // &str
  let b_str = parse_block(src).expect("str");
  assert_eq!(b_str.to_string(), src);

  // &[u8]
  let b_bytes = parse_block(src.as_bytes()).expect("bytes");
  assert_eq!(b_bytes.statements().len(), 1);

  // Program parsing
  let prog = parse_program("let x := 1 x := 2").expect("program");
  assert_eq!(prog.len(), 2);
  let (prog_v, parts) = parse_program_in("let x := 1 x := 2", std::alloc::Global);
  assert_eq!(prog_v.expect("program_in").len(), 2);
  assert_eq!(parts.emitter.errors().count(), 0);

  #[cfg(feature = "bytes_1")]
  {
    let buf = bytes_1::Bytes::from_static(src.as_bytes());
    let b = parse_block(&buf).expect("bytes_1");
    assert_eq!(b.statements().len(), 1);
  }

  #[cfg(feature = "hipstr_0_8")]
  {
    let hs = hipstr_0_8::HipStr::borrowed(src);
    let b = parse_block(&hs).expect("hipstr");
    assert_eq!(b.to_string(), src);

    let hb = hipstr_0_8::HipByt::borrowed(src.as_bytes());
    let b2 = parse_block(&hb).expect("hipbyt");
    assert_eq!(b2.statements().len(), 1);
  }

  #[cfg(feature = "packvec_0_2")]
  {
    let uv: packvec_0_2::Utf8Vec = packvec_0_2::Utf8Vec::copy_from_str(src);
    let b = parse_block(&uv).expect("packvec utf8");
    assert_eq!(b.to_string(), src);

    let bv: packvec_0_2::Vec<u8> = packvec_0_2::Vec::copy_from_slice(src.as_bytes());
    let b2 = parse_block(&bv).expect("packvec bytes");
    assert_eq!(b2.statements().len(), 1);
  }
}

#[cfg(feature = "solidity")]
#[test]
fn single_input_solidity_assembly_mode_switch_roundtrip() {
  use lexsol::{
    State,
    sol::syntactic::TokenKind as SolKind,
    syntactic::{Token, TokenKind},
  };
  use paryul::SolYulFatalContext;

  let src = r#"function f(uint256 a) returns (uint256 r) {
    assembly {
      let x := add(a, 1)
      for { let i := 0 } lt(i, 3) { i := add(i, 1) } {
        x := mul(x, 2)
      }
      r := x
    }
    return r;
  }"#;

  let mut inp = Input::<SolYulFatalContext<'_, str>>::new(src, lexsol::tk::Fatal);

  // Advance Solidity tokens until the `assembly` keyword.
  let mut saw_assembly = false;
  while let Some(tok) = inp.next().expect("solidity lex") {
    if matches!(
      tok.data,
      Token::Sol(lexsol::sol::syntactic::Token::Assembly)
    ) {
      saw_assembly = true;
      break;
    }
  }
  assert!(saw_assembly);

  // Switch the SAME Input into Yul assembly mode and parse the Yul block with paryul::block!
  inp.set_state(inp.state().enter_assembly());
  let yul_block = paryul::block(&mut inp).expect("yul assembly block");
  assert_eq!(yul_block.statements().len(), 3);
  assert!(yul_block.statements()[0].is_variable_declaration());
  assert!(yul_block.statements()[1].is_for());
  assert!(yul_block.statements()[2].is_assignment());

  // The closing `}` of the outermost assembly block automatically returned `State` to Solidity!
  assert_eq!(inp.state(), &State::solidity());

  // Verify the very next tokens are Solidity `return r ; }`.
  let rest: Vec<TokenKind> =
    core::iter::from_fn(|| inp.next().expect("sol tail").map(|t| t.data.kind())).collect();
  assert_eq!(
    rest,
    alloc::vec![
      TokenKind::Sol(SolKind::Return),
      TokenKind::Sol(SolKind::Identifier),
      TokenKind::Sol(SolKind::Semicolon),
      TokenKind::Sol(SolKind::RBrace),
    ]
  );
}

#[test]
fn deep_trees_compare_display_debug_and_drop_without_stack_overflow() {
  // Miri is slower at 50k nodes; run 50k natively and 500 under Miri.
  const DEPTH: usize = if cfg!(miri) { 500 } else { 50_000 };

  let make_deep_block = || {
    let mut b: Block<&str> = Block::new(SimpleSpan::new(0, 2), Vec::new());
    for _ in 0..DEPTH {
      let stmts = alloc::vec![Statement::Block(b)];
      b = Block::new(SimpleSpan::new(0, 2), stmts);
    }
    b
  };

  let make_deep_call = || {
    let mut expr = Expression::Path(Path::new(
      SimpleSpan::new(0, 1),
      alloc::vec![PathSegment::new(Ident::new(SimpleSpan::new(0, 1), "x"))],
    ));
    for _ in 0..DEPTH {
      let args = alloc::vec![expr];
      expr = Expression::FunctionCall(FunctionCall::new(
        SimpleSpan::new(0, 4),
        FunctionName::new(Ident::new(SimpleSpan::new(0, 1), "f")),
        args,
      ));
    }
    expr
  };

  let b1 = make_deep_block();
  let b2 = make_deep_block();
  assert_eq!(b1, b2);
  let s = format!("{b1}");
  assert!(s.len() > DEPTH * 2);
  let d = format!("{b1:?}");
  assert!(d.len() > DEPTH * 10);
  drop(b1);
  drop(b2);

  let e1 = make_deep_call();
  let e2 = make_deep_call();
  assert_eq!(e1, e2);
  let s = format!("{e1}");
  assert!(s.len() > DEPTH * 2);
  let d = format!("{e1:?}");
  assert!(d.len() > DEPTH * 10);
  drop(e1);
  drop(e2);
}
