#![cfg(any(feature = "std", feature = "alloc"))]

extern crate alloc;

use alloc::{alloc::Global, format, string::ToString, vec::Vec};

use lexsol::{
  EvmVersion, State,
  sol::ReservedKeyword,
  tk::{Failure, Fatal, Halt, Input, Limits, Parts, Verbose, parse::parse_in},
};
use parsol::{
  DEFAULT_MAX_DEPTH, SolFatalContext, SolVerboseContext,
  ast::{
    ArrayTypeName, AssignOp, BinaryExpression, BinaryOp, Block, BreakStatement, CallArguments,
    CommentKind, ContractKind, DataLocation, ElementaryType, ElementaryTypeKind, Expression,
    FunctionKind, Identifier, NewExpression, PostfixOp, StateMutability, Statement, TypeName,
    UnaryOp, UserDefinedOperator, VariableDeclarationTarget, VariableMutability, Visibility,
    comments_in, leading_natspec,
  },
  error::{Error, ExpectedConstruct},
  parse_block, parse_block_in, parse_expression, parse_program, parse_source_unit,
  parse_source_unit_in, parse_statement, parse_statement_in, parse_type_name,
};
use tokora::{SimpleSpan, span::Spanned};

#[test]
fn parses_literals_and_string_concatenation() {
  // Booleans
  let t = parse_expression("true").expect("true");
  assert!(t.unwrap_literal_ref().unwrap_bool_ref().value().is_true());
  let f = parse_expression("false").expect("false");
  assert!(f.unwrap_literal_ref().unwrap_bool_ref().value().is_false());

  // Numbers with and without denominations
  let num = parse_expression("1_000.5e2 ether").expect("rational with denom");
  let n = num.unwrap_literal_ref().unwrap_number_ref();
  assert_eq!(n.value().data().source_ref(), &"1_000.5e2");
  assert!(n.denomination().is_some());
  assert_eq!(num.to_string(), "1_000.5e2 ether");

  let hex = parse_expression("0xff").expect("hex");
  assert!(
    hex
      .unwrap_literal_ref()
      .unwrap_number_ref()
      .value()
      .data()
      .is_hexadecimal()
  );

  let days = parse_expression("30 days").expect("days");
  assert_eq!(days.to_string(), "30 days");

  // Consecutive string literal concatenation per family
  let reg = parse_expression(r#""hello " "" 'world'"#).expect("regular concat");
  let s = reg.unwrap_literal_ref().unwrap_string_ref();
  assert_eq!(s.parts().len(), 3);

  let hex_str = parse_expression(r#"hex"aa" hex'bb'"#).expect("hex concat");
  assert_eq!(
    hex_str
      .unwrap_literal_ref()
      .unwrap_string_ref()
      .parts()
      .len(),
    2
  );

  let uni = parse_expression(r#"unicode"a" unicode'b'"#).expect("unicode concat");
  assert_eq!(
    uni.unwrap_literal_ref().unwrap_string_ref().parts().len(),
    2
  );

  // Different string families must NOT merge into one literal.
  let mut inp = Input::<SolFatalContext<'_, str>>::new(r#""a" hex"bb""#, Fatal);
  let first = parsol::literal(&mut inp).expect("first string");
  assert_eq!(first.unwrap_string_ref().parts().len(), 1);
  let second = parsol::literal(&mut inp).expect("second hex string");
  assert_eq!(second.unwrap_string_ref().parts().len(), 1);
  assert!(inp.is_end().expect("eof"));
}

#[test]
fn parses_contextual_keywords_and_rejects_reserved_and_throw() {
  for kw in [
    "from",
    "error",
    "revert",
    "global",
    "transient",
    "layout",
    "at",
    "leave",
    "_",
  ] {
    let expr = parse_expression(kw).expect("contextual keyword is a valid identifier");
    assert_eq!(expr.unwrap_identifier_ref().source_ref(), &kw);
  }

  for (kw, expected) in [
    ("var", ReservedKeyword::Var),
    ("let", ReservedKeyword::Let),
    ("switch", ReservedKeyword::Switch),
    ("case", ReservedKeyword::Case),
    ("default", ReservedKeyword::Default),
    ("after", ReservedKeyword::After),
    ("alias", ReservedKeyword::Alias),
    ("byte", ReservedKeyword::Byte),
    ("in", ReservedKeyword::In),
    ("final", ReservedKeyword::Final),
    ("static", ReservedKeyword::Static),
    ("typeof", ReservedKeyword::Typeof),
  ] {
    let err = parse_expression(kw).unwrap_err();
    match err {
      Failure::Error(Error::Syntax(s)) => {
        assert_eq!(s.expected(), ExpectedConstruct::ReservedKeyword(expected));
      }
      other => panic!("expected ReservedKeyword({expected:?}) for {kw}, got {other:?}"),
    }
  }

  let err = parse_statement("uint256 throw = 1;").unwrap_err();
  match err {
    Failure::Error(Error::Syntax(s)) => {
      assert_eq!(s.expected(), ExpectedConstruct::ThrowAsIdentifier);
    }
    other => panic!("expected ThrowAsIdentifier, got {other:?}"),
  }
}

#[test]
fn parses_types_and_parameter_lists() {
  let addr_pay = parse_type_name("address payable").expect("address payable");
  assert_eq!(
    addr_pay.unwrap_elementary_ref().kind(),
    &ElementaryTypeKind::AddressPayable
  );
  assert_eq!(addr_pay.to_string(), "address payable");

  let arr = parse_type_name("A.B[2][][3]").expect("multi-dim array");
  assert_eq!(arr.to_string(), "A.B[2][][3]");

  let map = parse_type_name("mapping(address owner => mapping(uint256 id => bool ok) inner)")
    .expect("named nested mapping");
  let m = map.unwrap_mapping_ref();
  assert_eq!(m.key_name().expect("key name").source_ref(), &"owner");
  assert_eq!(m.value_name().expect("value name").source_ref(), &"inner");
  assert_eq!(
    map.to_string(),
    "mapping(address owner => mapping(uint256 id => bool ok) inner)"
  );

  let fty = parse_type_name(
    "function(uint256 memory x, address payable) external view returns (bool, bytes memory)",
  )
  .expect("function type");
  let f = fty.unwrap_function_ref();
  assert_eq!(f.parameters().len(), 2);
  assert_eq!(
    f.parameters()[0].location().expect("loc").data(),
    &DataLocation::Memory
  );
  assert_eq!(f.visibility().expect("vis").data(), &Visibility::External);
  assert_eq!(f.mutability().expect("mut").data(), &StateMutability::View);
  assert_eq!(f.returns().expect("returns").len(), 2);
  assert_eq!(
    fty.to_string(),
    "function(uint256 memory x, address payable) external view returns (bool, bytes memory)"
  );

  // State mutability on non-address elementary type emits StateMutabilityOnlyOnAddress.
  let err = parse_type_name("uint256 payable").unwrap_err();
  match err {
    Failure::Error(Error::Syntax(s)) => {
      assert_eq!(
        s.expected(),
        ExpectedConstruct::StateMutabilityOnlyOnAddress
      );
    }
    other => panic!("expected StateMutabilityOnlyOnAddress, got {other:?}"),
  }

  // Empty `returns ()` is rejected by `at_least(1)` -> `TooFew`.
  let err = parse_type_name("function() returns ()").unwrap_err();
  assert!(matches!(err, Failure::Error(Error::TooFew(_))));

  // Trailing comma in parameter list is rejected.
  let err = parse_type_name("function(uint a,)").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::UnexpectedTrailingSeparator(_))
  ));

  // Verbose recovery inside parameter list skips unexpected token and keeps valid parameter.
  let parts = Parts::new_in(Verbose::new_in(Global), Global);
  let (res, parts) =
    parse_in::<SolVerboseContext<'_, str>, _>(parsol::type_name, "function(123, uint a)", parts);
  let recovered = res.expect("recovers parameter list");
  assert_eq!(recovered.unwrap_function_ref().parameters().len(), 1);
  assert_eq!(parts.emitter.errors().count(), 1);
}

#[test]
fn operator_precedence_and_associativity_match_solc_0_8_39() {
  // solc v0.8.39 AST:
  //   BinaryOperation("**", lhs: UnaryOperation("-", Identifier("a")), rhs: Identifier("b"))
  let e = parse_expression("-a ** b").expect("-a ** b");
  let bin = e.unwrap_binary_ref();
  assert_eq!(*bin.op().data(), BinaryOp::Exp);
  let neg = bin.lhs().unwrap_unary_ref();
  assert_eq!(*neg.op().data(), UnaryOp::Neg);
  assert_eq!(neg.operand().unwrap_identifier_ref().source_ref(), &"a");
  assert_eq!(bin.rhs().unwrap_identifier_ref().source_ref(), &"b");

  // solc v0.8.39 AST:
  //   BinaryOperation("**", lhs: Identifier("a"), rhs: UnaryOperation("-", Identifier("b")))
  let e = parse_expression("a ** -b").expect("a ** -b");
  let bin = e.unwrap_binary_ref();
  assert_eq!(*bin.op().data(), BinaryOp::Exp);
  assert_eq!(bin.lhs().unwrap_identifier_ref().source_ref(), &"a");
  let neg = bin.rhs().unwrap_unary_ref();
  assert_eq!(*neg.op().data(), UnaryOp::Neg);
  assert_eq!(neg.operand().unwrap_identifier_ref().source_ref(), &"b");

  // solc v0.8.39 AST (right-associative `**`):
  //   BinaryOperation("**", lhs: Identifier("a"),
  //     rhs: BinaryOperation("**", lhs: Identifier("b"), rhs: Identifier("c")))
  let e = parse_expression("a ** b ** c").expect("right-assoc exp");
  let bin = e.unwrap_binary_ref();
  assert_eq!(*bin.op().data(), BinaryOp::Exp);
  assert_eq!(bin.lhs().unwrap_identifier_ref().source_ref(), &"a");
  let rhs = bin.rhs().unwrap_binary_ref();
  assert_eq!(*rhs.op().data(), BinaryOp::Exp);
  assert_eq!(rhs.lhs().unwrap_identifier_ref().source_ref(), &"b");
  assert_eq!(rhs.rhs().unwrap_identifier_ref().source_ref(), &"c");

  // `a ** -b ** c` == `a ** ((-b) ** c)`.
  let e = parse_expression("a ** -b ** c").expect("a ** -b ** c");
  let outer = e.unwrap_binary_ref();
  assert_eq!(*outer.op().data(), BinaryOp::Exp);
  let inner = outer.rhs().unwrap_binary_ref();
  assert_eq!(*inner.op().data(), BinaryOp::Exp);
  assert_eq!(*inner.lhs().unwrap_unary_ref().op().data(), UnaryOp::Neg);

  // `-x++` == `-(x++)` and `++x++` == `++(x++)`.
  let e = parse_expression("-x++").expect("-x++");
  let u = e.unwrap_unary_ref();
  assert_eq!(*u.op().data(), UnaryOp::Neg);
  assert_eq!(
    *u.operand().unwrap_postfix_ref().op().data(),
    PostfixOp::Inc
  );

  let e = parse_expression("++x++").expect("++x++");
  let u = e.unwrap_unary_ref();
  assert_eq!(*u.op().data(), UnaryOp::Inc);
  assert_eq!(
    *u.operand().unwrap_postfix_ref().op().data(),
    PostfixOp::Inc
  );

  // Arithmetic, shifts, bitwise, comparisons, logical left-associativity.
  let e = parse_expression("a + b * c").expect("a + b * c");
  assert_eq!(*e.unwrap_binary_ref().op().data(), BinaryOp::Add);
  assert_eq!(
    *e.unwrap_binary_ref().rhs().unwrap_binary_ref().op().data(),
    BinaryOp::Mul
  );

  let e = parse_expression("a - b - c").expect("left-assoc sub");
  assert_eq!(*e.unwrap_binary_ref().op().data(), BinaryOp::Sub);
  assert_eq!(
    *e.unwrap_binary_ref().lhs().unwrap_binary_ref().op().data(),
    BinaryOp::Sub
  );

  let e = parse_expression("a << 1 + 2").expect("add > shift");
  assert_eq!(*e.unwrap_binary_ref().op().data(), BinaryOp::Shl);
  assert_eq!(
    *e.unwrap_binary_ref().rhs().unwrap_binary_ref().op().data(),
    BinaryOp::Add
  );

  let e = parse_expression("a & b == c").expect("bitand > eq");
  assert_eq!(*e.unwrap_binary_ref().op().data(), BinaryOp::Eq);
  assert_eq!(
    *e.unwrap_binary_ref().lhs().unwrap_binary_ref().op().data(),
    BinaryOp::BitAnd
  );

  let e = parse_expression("a == b && c != d || e").expect("logical ladder");
  assert_eq!(*e.unwrap_binary_ref().op().data(), BinaryOp::Or);
  assert_eq!(
    *e.unwrap_binary_ref().lhs().unwrap_binary_ref().op().data(),
    BinaryOp::And
  );

  // solc v0.8.39 AST (conditional `?:` and assignments share the lowest right-associative level):
  //   Assignment("=", lhs: Identifier("a"),
  //     rhs: Conditional(cond: Identifier("b"), true: Identifier("c"), false: Identifier("d")))
  let e = parse_expression("a = b ? c : d").expect("assign of cond");
  let assign = e.unwrap_assign_ref();
  assert_eq!(*assign.op().data(), AssignOp::Assign);
  assert_eq!(assign.lhs().unwrap_identifier_ref().source_ref(), &"a");
  let cond = assign.rhs().unwrap_conditional_ref();
  assert_eq!(cond.condition().unwrap_identifier_ref().source_ref(), &"b");
  assert_eq!(
    cond.then_branch().unwrap_identifier_ref().source_ref(),
    &"c"
  );
  assert_eq!(
    cond.else_branch().unwrap_identifier_ref().source_ref(),
    &"d"
  );

  // solc v0.8.39 AST:
  //   Conditional(cond: Identifier("a"), true: Identifier("b"),
  //     false: Assignment("=", lhs: Identifier("c"), rhs: Identifier("d")))
  let e = parse_expression("a ? b : c = d").expect("cond else assign");
  let c = e.unwrap_conditional_ref();
  assert_eq!(c.condition().unwrap_identifier_ref().source_ref(), &"a");
  assert_eq!(c.then_branch().unwrap_identifier_ref().source_ref(), &"b");
  let else_assign = c.else_branch().unwrap_assign_ref();
  assert_eq!(*else_assign.op().data(), AssignOp::Assign);
  assert_eq!(else_assign.lhs().unwrap_identifier_ref().source_ref(), &"c");
  assert_eq!(else_assign.rhs().unwrap_identifier_ref().source_ref(), &"d");

  let e = parse_expression("a ? b = x : c = y").expect("cond both assign");
  let c = e.unwrap_conditional_ref();
  assert!(c.then_branch().is_assign());
  assert!(c.else_branch().is_assign());

  let e = parse_expression("a ? b ? c : d : e").expect("nested cond");
  assert!(e.unwrap_conditional_ref().then_branch().is_conditional());

  let e = parse_expression("a = b += c *= d").expect("right-assoc assign");
  assert_eq!(*e.unwrap_assign_ref().op().data(), AssignOp::Assign);
  let r1 = e.unwrap_assign_ref().rhs().unwrap_assign_ref();
  assert_eq!(*r1.op().data(), AssignOp::AddAssign);
  let r2 = r1.rhs().unwrap_assign_ref();
  assert_eq!(*r2.op().data(), AssignOp::MulAssign);

  // Unary `+` is disallowed in Solidity 0.8.
  let err = parse_expression("+1").unwrap_err();
  match err {
    Failure::Error(Error::Syntax(s)) => {
      assert_eq!(s.expected(), ExpectedConstruct::UnaryPlusDisallowed);
    }
    other => panic!("expected UnaryPlusDisallowed, got {other:?}"),
  }

  // Chaining postfix `++`/`--` or attaching LHS postfixes after `++` is rejected.
  assert!(parse_expression("x++++").is_err());
  assert!(parse_expression("x++[0]").is_err());
  assert!(parse_expression("(x++)[0]").is_ok());
}

#[test]
fn parses_postfix_calls_options_slices_tuples_arrays_new_payable_type() {
  let e = parse_expression("foo{value: 1 ether, gas: 5000}(x, y)").expect("call options + call");
  let call = e.unwrap_call_ref();
  let opts = call.callee().unwrap_call_options_ref();
  assert_eq!(opts.options().len(), 2);
  assert_eq!(opts.options()[0].name().source_ref(), &"value");
  assert_eq!(opts.options()[1].name().source_ref(), &"gas");
  match call.arguments() {
    CallArguments::Positional(p) => assert_eq!(p.args().len(), 2),
    other => panic!("expected positional args, got {other:?}"),
  }

  let named = parse_expression("f({a: 1, b: 2})").expect("named args");
  match named.unwrap_call_ref().arguments() {
    CallArguments::Named(n) => {
      assert_eq!(n.args().len(), 2);
      assert_eq!(n.args()[0].name().source_ref(), &"a");
    }
    other => panic!("expected named args, got {other:?}"),
  }
  assert!(parse_expression("f({})").is_ok());

  let member_addr = parse_expression("fnRef.address").expect("member .address");
  assert_eq!(
    member_addr.unwrap_member_access_ref().member().source_ref(),
    &"address"
  );

  for (src, has_start, has_end) in [
    ("arr[1:2]", true, true),
    ("arr[:2]", false, true),
    ("arr[1:]", true, false),
    ("arr[:]", false, false),
  ] {
    let slice = parse_expression(src).expect(src);
    let r = slice.unwrap_index_range_access_ref();
    assert_eq!(r.start().is_some(), has_start, "{src}");
    assert_eq!(r.end().is_some(), has_end, "{src}");
  }

  let new_arr = parse_expression("new uint256[](n)").expect("new array");
  assert!(new_arr.unwrap_call_ref().callee().is_new());

  let pay = parse_expression("payable(msg.sender)").expect("payable(x)");
  assert_eq!(
    pay
      .unwrap_call_ref()
      .callee()
      .unwrap_elementary_type_ref()
      .kind(),
    &ElementaryTypeKind::AddressPayable
  );
  assert!(parse_expression("payable").is_err());

  let ty_max = parse_expression("type(uint256).max").expect("type(uint256).max");
  let ma = ty_max.unwrap_member_access_ref();
  assert_eq!(ma.member().source_ref(), &"max");
  assert_eq!(
    ma.object()
      .unwrap_call_ref()
      .callee()
      .unwrap_identifier_ref()
      .source_ref(),
    &"type"
  );

  assert_eq!(
    parse_expression("()")
      .unwrap()
      .unwrap_tuple_ref()
      .elements()
      .len(),
    0
  );
  assert_eq!(
    parse_expression("(a)")
      .unwrap()
      .unwrap_tuple_ref()
      .elements()
      .len(),
    1
  );
  let t2 = parse_expression("(a,)").unwrap();
  let t2_elems = t2.unwrap_tuple_ref().elements();
  assert_eq!(t2_elems.len(), 2);
  assert!(t2_elems[0].is_some() && t2_elems[1].is_none());

  let t3 = parse_expression("(, a, , b)").unwrap();
  let t3_elems = t3.unwrap_tuple_ref().elements();
  assert_eq!(t3_elems.len(), 4);
  assert!(
    t3_elems[0].is_none()
      && t3_elems[1].is_some()
      && t3_elems[2].is_none()
      && t3_elems[3].is_some()
  );

  assert_eq!(
    parse_expression("[]")
      .unwrap()
      .unwrap_inline_array_ref()
      .elements()
      .len(),
    0
  );
  assert_eq!(
    parse_expression("[1, 2, 3]")
      .unwrap()
      .unwrap_inline_array_ref()
      .elements()
      .len(),
    3
  );
  assert!(matches!(
    parse_expression("[1, , 2]").unwrap_err(),
    Failure::Error(Error::MissingElement(_))
  ));
  assert!(matches!(
    parse_expression("[, 1]").unwrap_err(),
    Failure::Error(Error::UnexpectedLeadingSeparator(_))
  ));
  assert!(matches!(
    parse_expression("[1,]").unwrap_err(),
    Failure::Error(Error::UnexpectedTrailingSeparator(_))
  ));
}

#[test]
fn parses_all_statements_try_catch_emit_revert_and_modifier_placeholder() {
  let src = r#"{
    uint256 x = 1;
    unchecked {
      x += 2;
    }
    if (x > 1) {
      x--;
    } else {
      x++;
    }
    while (x > 0) {
      x--;
      continue;
    }
    do {
      break;
    } while (false);
    for (uint256 i = 0; i < 3; i++) {
      x += i;
    }
    for (;;) break;
    emit Transfer(from, to, x);
    revert CustomError(x);
    revert("plain call");
    throw;
    try token.transfer{gas: 5000}(to, x) returns (bool ok) {
      return ok;
    } catch Error(string memory reason) {
      revert Wrapped(reason);
    } catch Error() {
      return;
    } catch (bytes memory raw) {
      emit Failed(raw);
    } catch {
      return;
    }
  }"#;

  let block = parse_block(src).expect("full statement block");
  assert_eq!(block.statements().len(), 12);
  assert!(block.statements()[0].is_variable_declaration());
  assert!(block.statements()[1].unwrap_block_ref().is_unchecked());
  assert!(block.statements()[2].is_if());
  assert!(block.statements()[3].is_while());
  assert!(block.statements()[4].is_do_while());
  assert!(block.statements()[5].is_for());
  assert!(block.statements()[6].is_for());
  assert!(block.statements()[7].is_emit());
  assert!(block.statements()[8].is_revert());
  assert!(block.statements()[9].is_expression());
  assert!(block.statements()[10].is_throw());
  let try_stmt = block.statements()[11].unwrap_try_ref();
  assert!(try_stmt.returns().is_some());
  assert_eq!(try_stmt.catches().len(), 4);
  assert!(try_stmt.catches()[0].error_name().is_some());
  assert!(
    try_stmt.catches()[1]
      .parameters()
      .expect("Error()")
      .is_empty()
  );
  assert!(try_stmt.catches()[2].error_name().is_none());
  assert!(try_stmt.catches()[3].parameters().is_none());

  // Display round-trip reparses identically.
  let printed = block.to_string();
  let reparsed = parse_block(printed.as_str()).expect("printed Solidity block must reparse");
  assert_eq!(reparsed.to_string(), printed);

  // `unchecked` is disallowed directly as a single-statement `if` body.
  let err = parse_statement("if (c) unchecked { x++; }").unwrap_err();
  match err {
    Failure::Error(Error::Syntax(s)) => {
      assert_eq!(s.expected(), ExpectedConstruct::UncheckedOnlyInBlock);
    }
    other => panic!("expected UncheckedOnlyInBlock, got {other:?}"),
  }

  // `try` without any `catch` fails with `CatchClause`; `catch ()` fails with `TooFew`.
  assert!(matches!(
    parse_statement("try f() { }").unwrap_err(),
    Failure::Error(Error::Syntax(s)) if s.expected() == ExpectedConstruct::CatchClause
  ));
  assert!(matches!(
    parse_statement("try f() {} catch () {}").unwrap_err(),
    Failure::Error(Error::TooFew(_))
  ));

  // Modifier placeholder `_;` vs ordinary expression statement outside modifier.
  let outside = parse_statement("_;").expect("outside modifier");
  assert!(outside.is_expression());
  let outside_assign = parse_statement("_ = 2;").expect("_ assignment");
  assert!(outside_assign.is_expression());

  let mut inp = Input::<SolFatalContext<'_, str>>::new("{ _; _ = 2; }", Fatal);
  let mblock = parsol::modifier_block(&mut inp).expect("modifier block");
  assert_eq!(mblock.statements().len(), 2);
  assert!(mblock.statements()[0].is_placeholder());
  assert!(mblock.statements()[1].is_expression());

  // Contextual `revert` as a user-defined type in a variable declaration vs `revert Err()`.
  let rev_decl = parse_statement("revert x = y;").expect("revert as type name");
  assert!(rev_decl.is_variable_declaration());
  let rev_stmt = parse_statement("revert Lib.Err(1);").expect("revert custom error");
  assert!(rev_stmt.is_revert());

  // `address payable` inside expression contexts such as `abi.decode`.
  let decode = parse_expression("abi.decode(data, (address payable, address payable[]))")
    .expect("address payable in abi.decode");
  assert!(decode.is_call());
}

#[test]
fn single_pass_index_accessed_path_disambiguation() {
  // Variable declaration with dotted path and multi-dimensional array indices.
  let decl = parse_statement("a.b[0][1] memory x = y;").expect("decl");
  let vd = decl.unwrap_variable_declaration_ref();
  let single = vd.target().unwrap_single_ref();
  assert_eq!(single.name().source_ref(), &"x");
  assert_eq!(single.ty().to_string(), "a.b[0][1]");
  assert_eq!(
    single.location().expect("loc").data(),
    &DataLocation::Memory
  );
  assert!(vd.initializer().is_some());

  // Expression statement with identical dotted + indexed prefix.
  let expr = parse_statement("a.b[0][1] = 2;").expect("expr assign");
  let assign = expr
    .unwrap_expression_ref()
    .expression()
    .unwrap_assign_ref();
  assert_eq!(*assign.op().data(), AssignOp::Assign);
  assert_eq!(assign.lhs().to_string(), "a.b[0][1]");

  // Continuation with `.c(1)` and `++` after IndexAccessedPath.
  let call = parse_statement("a.b[0].c(1);").expect("iap + member call");
  assert!(call.unwrap_expression_ref().expression().is_call());
  let inc = parse_statement("a.b[0]++;").expect("iap + postfix ++");
  assert!(inc.unwrap_expression_ref().expression().is_postfix());

  // Tuple variable declaration vs tuple assignment with leading empty slots & IndexAccessedPath.
  let tdecl = parse_statement("(, a.b[0] memory x, , uint256 y) = f();").expect("tuple decl");
  let slots = match tdecl.unwrap_variable_declaration_ref().target() {
    VariableDeclarationTarget::Tuple(t) => t.declarations(),
    other => panic!("expected tuple target, got {other:?}"),
  };
  assert_eq!(slots.len(), 4);
  assert!(slots[0].is_none() && slots[1].is_some() && slots[2].is_none() && slots[3].is_some());

  let texpr = parse_statement("(, a.b[0], , y) = f();").expect("tuple expr assign");
  let lhs_tuple = texpr
    .unwrap_expression_ref()
    .expression()
    .unwrap_assign_ref()
    .lhs()
    .unwrap_tuple_ref();
  assert_eq!(lhs_tuple.elements().len(), 4);

  let paren_arith = parse_statement("(a.b[0] + 1) * 2;").expect("paren arith");
  assert_eq!(
    *paren_arith
      .unwrap_expression_ref()
      .expression()
      .unwrap_binary_ref()
      .op()
      .data(),
    BinaryOp::Mul
  );

  // `address payable[] memory addrs;`
  let ap_arr = parse_statement("address payable[] memory addrs;").expect("address payable[]");
  assert_eq!(
    ap_arr
      .unwrap_variable_declaration_ref()
      .target()
      .unwrap_single_ref()
      .ty()
      .to_string(),
    "address payable[]"
  );

  // Slice syntax in a declaration emits `ArrayLengthExpression`, while as expression it succeeds.
  let slice_expr = parse_statement("a.b[1:2];").expect("slice expr");
  assert!(
    slice_expr
      .unwrap_expression_ref()
      .expression()
      .is_index_range_access()
  );
  let err = parse_statement("a.b[1:2] x;").unwrap_err();
  assert!(matches!(
    err,
    Failure::Error(Error::Syntax(s)) if s.expected() == ExpectedConstruct::ArrayLengthExpression
  ));

  // `a.address;` is valid as a member expression, rejected as a type path `a.address x;`.
  let addr_expr = parse_statement("a.address;").expect("a.address;");
  assert!(
    addr_expr
      .unwrap_expression_ref()
      .expression()
      .is_member_access()
  );
  assert!(parse_statement("a.address x;").is_err());
}

#[test]
fn index_accessed_path_scales_linearly_on_nested_indices() {
  let n1: usize = if cfg!(miri) { 100 } else { 1_000 };
  let n2: usize = n1 * 2;

  let make_chain = |n: usize, tail: &str| {
    let mut s = alloc::string::String::with_capacity(1 + n * 3 + tail.len());
    s.push('a');
    for _ in 0..n {
      s.push_str("[0]");
    }
    s.push_str(tail);
    s
  };

  let decl_1 = make_chain(n1, " x;");
  let decl_2 = make_chain(n2, " x;");
  let expr_1 = make_chain(n1, " = 1;");
  let expr_2 = make_chain(n2, " = 1;");

  let measure = |src: &str| -> (Statement<&str>, usize) {
    let mut inp = Input::<SolFatalContext<'_, str>>::new(src, Fatal);
    let stmt = parsol::statement(&mut inp).expect("nested index statement");
    assert!(inp.is_end().expect("eof"));
    (stmt, inp.spent())
  };

  let (s_d1, spent_d1) = measure(&decl_1);
  let (s_d2, spent_d2) = measure(&decl_2);
  assert!(s_d1.is_variable_declaration());
  assert!(s_d2.is_variable_declaration());
  assert_eq!(
    spent_d2 - spent_d1,
    3 * (n2 - n1),
    "declaration index chain must read exactly 3 tokens per `[0]` with zero backtracking"
  );

  let (s_e1, spent_e1) = measure(&expr_1);
  let (s_e2, spent_e2) = measure(&expr_2);
  assert!(s_e1.is_expression());
  assert!(s_e2.is_expression());
  assert_eq!(
    spent_e2 - spent_e1,
    3 * (n2 - n1),
    "expression index chain must read exactly 3 tokens per `[0]` with zero backtracking"
  );

  // Tuple forms also stay strictly linear.
  let tdecl_2 = format!("(, {}) = f();", make_chain(n2, " x"));
  let texpr_2 = format!("(, {}) = f();", make_chain(n2, ""));
  let (s_td, spent_td) = measure(&tdecl_2);
  let (s_te, spent_te) = measure(&texpr_2);
  assert!(s_td.is_variable_declaration());
  assert!(s_te.is_expression());
  assert!(spent_td < 4 * n2 + 32, "tuple decl spent={spent_td}");
  assert!(spent_te < 4 * n2 + 32, "tuple expr spent={spent_te}");
}

#[test]
fn inline_assembly_shares_one_input_and_one_tree() {
  let src = r#"{
    uint256 x = 1;
    assembly {
      let y := add(x, 2)
      if y {
        mstore(0, y)
      }
    }
    assembly "evmasm" ("memory-safe") {
      function f(a) -> b {
        b := a
      }
      let z := f(x)
    }
    x = x + 3;
    return x;
  }"#;

  let mut inp = Input::<SolFatalContext<'_, str>>::new(src, Fatal);
  let block = parsol::block(&mut inp).expect("Solidity + inline Yul block");
  assert_eq!(inp.state(), &State::solidity());
  assert!(inp.is_end().expect("eof"));

  assert_eq!(block.statements().len(), 5);
  assert!(block.statements()[0].is_variable_declaration());

  let asm1 = block.statements()[1].unwrap_inline_assembly_ref();
  assert!(asm1.dialect().is_none());
  assert!(asm1.flags().is_empty());
  assert_eq!(asm1.body().statements().len(), 2);

  let asm2 = block.statements()[2].unwrap_inline_assembly_ref();
  assert_eq!(
    asm2.dialect().expect("dialect").data().source_ref(),
    &"\"evmasm\""
  );
  assert_eq!(asm2.flags().len(), 1);
  assert_eq!(asm2.flags()[0].data().source_ref(), &"\"memory-safe\"");
  assert_eq!(asm2.body().statements().len(), 2);

  assert!(block.statements()[3].is_expression());
  assert!(block.statements()[4].is_return());

  // Display round-trip reparses both Solidity and embedded Yul identically.
  let printed = block.to_string();
  let reparsed = parse_block(printed.as_str()).expect("round-trip with assembly");
  assert_eq!(reparsed.to_string(), printed);

  // Unsupported dialect, empty flags, non-string flags.
  assert!(matches!(
    parse_statement(r#"assembly "other" {}"#).unwrap_err(),
    Failure::Error(Error::Syntax(s)) if s.expected() == ExpectedConstruct::UnsupportedAssemblyDialect
  ));
  assert!(matches!(
    parse_statement("assembly () {}").unwrap_err(),
    Failure::Error(Error::TooFew(_))
  ));
  assert!(matches!(
    parse_statement("assembly (123) {}").unwrap_err(),
    Failure::Error(Error::Syntax(s)) if s.expected() == ExpectedConstruct::AssemblyFlag
  ));

  // Embedded Yul diagnostics surface directly on `parsol::Error`.
  #[cfg(feature = "evm")]
  {
    let err = parse_statement("assembly { let add := 1 }").unwrap_err();
    assert!(matches!(
      err,
      Failure::Error(Error::YulInvalidVariableName(_))
    ));
  }

  // Recovering from an error inside a block after a malformed `assembly ;` restores Solidity mode.
  let (res, parts) = parse_block_in("{ assembly ; uint256 z = 1; }", Global);
  let b = res.expect("recovers block");
  assert_eq!(b.statements().len(), 1);
  assert!(b.statements()[0].is_variable_declaration());
  assert!(parts.emitter.errors().count() >= 1);
}

#[test]
fn inline_assembly_preserves_evm_version_on_entry_and_exit() {
  // On London (`< Cancun`), `mcopy` is not yet an EVM built-in and is a valid Yul function name.
  let src = r#"{
    assembly {
      function mcopy(a, b) -> c {
        c := a
      }
      let r := mcopy(1, 2)
    }
    return 1;
  }"#;

  let london = State::solidity().with_evm_version(EvmVersion::London);
  let mut inp = Input::<SolFatalContext<'_, str>>::with(src, london, Fatal, Limits::DEFAULT);
  let block = parsol::block(&mut inp).expect("London inline assembly accepts function mcopy");
  assert_eq!(inp.state(), &london);
  assert!(inp.is_end().expect("eof"));
  assert_eq!(block.statements().len(), 2);
  let asm = block.statements()[0].unwrap_inline_assembly_ref();
  assert_eq!(asm.body().statements().len(), 2);
  assert!(block.statements()[1].is_return());

  // Unclosed assembly recovery also restores Solidity mode with London preserved.
  let mut unclosed_inp = Input::<SolVerboseContext<'_, str>>::with(
    "assembly { let x := 1",
    london,
    Verbose::new_in(Global),
    Limits::DEFAULT,
  );
  let _ = parsol::inline_assembly(&mut unclosed_inp);
  assert_eq!(unclosed_inp.state(), &london);

  // Under the default Osaka EVM version (`>= Cancun`), `mcopy` is a reserved EVM built-in.
  #[cfg(feature = "evm")]
  {
    let err = parse_block(src).unwrap_err();
    assert!(matches!(
      err,
      Failure::Error(Error::YulInvalidFunctionName(_))
    ));
  }
}

#[test]
fn natspec_and_comments_reachability_zero_alloc() {
  let src = concat!(
    "{\n",
    "  /// detached old doc\n",
    "\n",
    "  /// first attached line\n",
    "  /// second attached line\n",
    "  uint256 a = 1;\n",
    "  //// not natspec (four slashes)\n",
    "  /** block natspec */\n",
    "  uint256 b = 2;\n",
    "  /**/ /*** not natspec */\n",
    "  uint256 c = 3;\n",
    "}\n",
  );

  let block = parse_block(src).expect("commented block");
  assert_eq!(block.statements().len(), 3);
  let s0 = block.statements()[0].span();
  let s1 = block.statements()[1].span();
  let s2 = block.statements()[2].span();

  // Leading NatSpec before statement 0 skips the blank-line-separated detached doc.
  let ns0: Vec<_> = leading_natspec(src, 1, s0.start()).collect();
  assert_eq!(ns0.len(), 2);
  assert_eq!(ns0[0].kind(), CommentKind::NatSpecLine);
  assert_eq!(*ns0[0].raw_ref(), "/// first attached line");
  assert_eq!(*ns0[1].raw_ref(), "/// second attached line");

  // All comments in gap between s0 and s1 include `////` (Line) and `/** ... */` (NatSpecBlock).
  let gap01: Vec<_> = comments_in(src, SimpleSpan::new(s0.end() + 1, s1.start())).collect();
  assert_eq!(gap01.len(), 2);
  assert_eq!(gap01[0].kind(), CommentKind::Line);
  assert_eq!(gap01[1].kind(), CommentKind::NatSpecBlock);

  // Leading NatSpec before s1 yields only `/** block natspec */`.
  let ns1: Vec<_> = leading_natspec(src, s0.end() + 1, s1.start()).collect();
  assert_eq!(ns1.len(), 1);
  assert_eq!(*ns1[0].raw_ref(), "/** block natspec */");

  // `/**/` and `/*** ... */` are regular block comments, NOT NatSpec.
  let ns2: Vec<_> = leading_natspec(src, s1.end() + 1, s2.start()).collect();
  assert!(ns2.is_empty());
  let gap12: Vec<_> = comments_in(src, SimpleSpan::new(s1.end() + 1, s2.start())).collect();
  assert_eq!(gap12.len(), 2);
  assert_eq!(gap12[0].kind(), CommentKind::Block);
  assert_eq!(gap12[1].kind(), CommentKind::Block);

  // Works identically over `&[u8]`.
  let ns0_bytes: Vec<_> = leading_natspec(src.as_bytes(), 1, s0.start()).collect();
  assert_eq!(ns0_bytes.len(), 2);
  assert_eq!(
    *ns0_bytes[0].raw_ref(),
    b"/// first attached line".as_slice()
  );
}

#[test]
fn supports_all_source_text_backings() {
  let src = "{ uint256 x = 1; assembly { let y := x } return x; }";

  let b_str = parse_block(src).expect("str");
  assert_eq!(b_str.to_string(), src);

  let b_bytes = parse_block(src.as_bytes()).expect("&[u8]");
  assert_eq!(b_bytes.statements().len(), 3);

  #[cfg(feature = "bytes_1")]
  {
    let b = bytes_1::Bytes::from_static(src.as_bytes());
    let parsed = parse_block(&b).expect("bytes::Bytes");
    assert_eq!(parsed.statements().len(), 3);
  }

  #[cfg(feature = "hipstr_0_8")]
  {
    let hs = hipstr_0_8::HipStr::borrowed(src);
    let parsed = parse_block(&hs).expect("HipStr");
    assert_eq!(parsed.to_string(), src);

    let hb = hipstr_0_8::HipByt::borrowed(src.as_bytes());
    let parsed2 = parse_block(&hb).expect("HipByt");
    assert_eq!(parsed2.statements().len(), 3);
  }

  #[cfg(feature = "packvec_0_2")]
  {
    let uv: packvec_0_2::Utf8Vec = packvec_0_2::Utf8Vec::copy_from_str(src);
    let parsed = parse_block(&uv).expect("packvec Utf8Vec");
    assert_eq!(parsed.to_string(), src);

    let bv: packvec_0_2::Vec<u8> = packvec_0_2::Vec::copy_from_slice(src.as_bytes());
    let parsed2 = parse_block(&bv).expect("packvec Vec<u8>");
    assert_eq!(parsed2.statements().len(), 3);
  }
}

#[test]
fn deep_trees_compare_format_and_drop_without_stack_overflow() {
  const DEPTH: usize = if cfg!(miri) { 400 } else { 50_000 };
  let span = SimpleSpan::new(0, 1);

  // 1) Deeply nested `Block`s.
  let make_deep_block = || {
    let mut b: Block<&str> = Block::new(
      span,
      false,
      alloc::vec![Statement::Break(BreakStatement::new(span))],
    );
    for _ in 0..DEPTH {
      b = Block::new(span, false, alloc::vec![Statement::Block(b)]);
    }
    b
  };
  let b1 = make_deep_block();
  let b2 = make_deep_block();
  assert_eq!(b1, b2);
  assert!(format!("{b1}").len() > DEPTH * 2);
  assert!(format!("{b1:?}").len() > DEPTH * 10);
  drop(b1);
  drop(b2);

  // 2) Deeply nested `BinaryExpression`s.
  let make_deep_expr = || {
    let mut e: Expression<&str> = Expression::Identifier(Identifier::from_parts(span, "x"));
    for _ in 0..DEPTH {
      let leaf = Expression::Identifier(Identifier::from_parts(span, "y"));
      e = Expression::Binary(BinaryExpression::new(
        span,
        alloc::boxed::Box::new(leaf),
        Spanned::new(span, BinaryOp::Add),
        alloc::boxed::Box::new(e),
      ));
    }
    e
  };
  let e1 = make_deep_expr();
  let e2 = make_deep_expr();
  assert_eq!(e1, e2);
  assert!(format!("{e1}").len() > DEPTH * 3);
  assert!(format!("{e1:?}").len() > DEPTH * 10);
  drop(e1);
  drop(e2);

  // 3) Deeply alternating `Expression::New` <-> `TypeName::Array` (cross-type cycle!).
  let make_deep_new_array = || {
    let mut e: Expression<&str> = Expression::Identifier(Identifier::from_parts(span, "n"));
    for _ in 0..DEPTH {
      let base = TypeName::Elementary(ElementaryType::new(span, ElementaryTypeKind::Bool));
      let arr = TypeName::Array(ArrayTypeName::new(
        span,
        alloc::boxed::Box::new(base),
        Some(alloc::boxed::Box::new(e)),
      ));
      e = Expression::New(NewExpression::new(span, alloc::boxed::Box::new(arr)));
    }
    e
  };
  let n1 = make_deep_new_array();
  let n2 = make_deep_new_array();
  assert_eq!(n1, n2);
  assert!(format!("{n1}").len() > DEPTH * 8);
  assert!(format!("{n1:?}").len() > DEPTH * 10);
  drop(n1);
  drop(n2);
}

#[test]
fn limits_and_incomplete_streaming_stop_cleanly() {
  // Depth limit trips `Halt::Depth`.
  let deep_parens = "((((((((((1))))))))))";
  let mut inp = Input::<SolFatalContext<'_, str>>::with(
    deep_parens,
    State::solidity(),
    Fatal,
    Limits::DEFAULT.with_levels(4),
  );
  assert!(matches!(
    parsol::expression(&mut inp),
    Err(Failure::Halt(Halt::Depth { .. }))
  ));

  // Item budget trips `Halt::Budget`.
  let mut inp = Input::<SolFatalContext<'_, str>>::with(
    "1 + 2 + 3 + 4 + 5",
    State::solidity(),
    Fatal,
    Limits::DEFAULT.with_items(4),
  );
  assert!(matches!(
    parsol::expression(&mut inp),
    Err(Failure::Halt(Halt::Budget { .. }))
  ));

  // Incomplete streaming source stops with `Halt::Incomplete` in both Solidity and `assembly`.
  let mut inp = Input::<SolFatalContext<'_, str>>::with(
    "a + ",
    State::solidity(),
    Fatal,
    Limits::DEFAULT.with_is_final(false),
  );
  assert!(matches!(
    parsol::expression(&mut inp),
    Err(Failure::Halt(Halt::Incomplete { .. }))
  ));

  let mut inp = Input::<SolFatalContext<'_, str>>::with(
    "assembly { let x := ",
    State::solidity(),
    Fatal,
    Limits::DEFAULT.with_is_final(false),
  );
  assert!(matches!(
    parsol::statement(&mut inp),
    Err(Failure::Halt(Halt::Incomplete { .. }))
  ));
  assert!(inp.state().is_assembly());

  // Convenience `parse_statement_in` works with `Verbose`.
  let (res, parts) = parse_statement_in("uint256 x = 42;", Global);
  assert!(res.is_ok());
  assert_eq!(parts.emitter.errors().count(), 0);
}

#[test]
fn parses_full_source_unit_contracts_items_and_roundtrips() {
  let src = concat!(
    "pragma solidity ^0.8.28;\n",
    "pragma abicoder v2;\n",
    "import \"./a.sol\";\n",
    "import './b.sol' as B;\n",
    "import * as All from \"./c.sol\";\n",
    "import { Foo, Bar as Baz } from \"./d.sol\";\n",
    "type Wad is uint256;\n",
    "struct TopStruct { uint256 x; mapping(address => uint256) m; }\n",
    "enum TopEnum { A, B, C }\n",
    "event TopEvent(address indexed from, uint256 amount) anonymous;\n",
    "error TopError(uint256 code);\n",
    "uint256 constant TOP_CONST = 42;\n",
    "function addWad(Wad a, Wad b) pure returns (Wad) { return a; }\n",
    "using { addWad as + } for Wad global;\n",
    "using MathLib for *;\n",
    "interface IToken {\n",
    "  function transfer(address to, uint256 amount) external returns (bool);\n",
    "}\n",
    "library MathLib {\n",
    "  function inc(uint256 x) internal pure returns (uint256) { return x + 1; }\n",
    "}\n",
    "/// @title Vault\n",
    "abstract contract Vault is Ownable(msg.sender), ReentrancyGuard layout at 2 ** 16 {\n",
    "  using MathLib for uint256;\n",
    "  type Inner is bytes32;\n",
    "  struct Entry { uint256 val; }\n",
    "  enum State { Idle, Active }\n",
    "  event Deposited(address indexed who, uint256 value);\n",
    "  error Insufficient(uint256 have, uint256 want);\n",
    "  uint256 public immutable cap = 1000;\n",
    "  uint256 transient lock;\n",
    "  uint256 public transient = 1;\n",
    "  uint256 transient transient;\n",
    "  uint256 public override(BaseA, BaseB) total;\n",
    "  function() external public cb;\n",
    "  function() public localCb;\n",
    "  function() external internal extIntCb;\n",
    "  function() internal internal intIntCb;\n",
    "  function() external[] public cbs;\n",
    "  error public errVar;\n",
    "  constructor(uint256 _cap) payable Ownable(msg.sender) { cap = _cap; }\n",
    "  modifier onlyAuth virtual { _; _ = 1; }\n",
    "  modifier withParam(uint256 a) override(BaseA) virtual;\n",
    "  /// @notice Deposit funds\n",
    "  function deposit() external payable virtual override(IToken) onlyAuth returns (bool ok) {\n",
    "    assembly \"evmasm\" (\"memory-safe\") { let s := sload(0) }\n",
    "    return true;\n",
    "  }\n",
    "  function fallback() internal pure {}\n",
    "  function receive() internal pure {}\n",
    "  fallback(bytes calldata data) external payable returns (bytes memory out) { return data; }\n",
    "  receive() external payable {}\n",
    "}\n",
    "contract LayoutFirst layout at 0x100 is BaseA, BaseB {}\n",
  );

  let unit = parse_source_unit(src).expect("full Solidity source unit");
  let prog = parse_program(src).expect("parse_program alias");
  assert_eq!(unit, prog);
  assert_eq!(unit.items().len(), 19);

  // Verify pragma, imports, using, contract kinds, storage layout, transient, function vars.
  let p0 = unit.items()[0].unwrap_pragma_ref();
  assert_eq!(*p0.name().data(), "solidity");
  assert_eq!(*p0.value().expect("pragma value").data(), "^0.8.28");

  let using_op = unit.items()[13].unwrap_using_ref();
  assert!(using_op.is_global());
  let fns = using_op.kind().unwrap_functions_ref();
  assert_eq!(fns.len(), 1);
  assert_eq!(
    *fns[0].operator().expect("operator").data(),
    UserDefinedOperator::Add
  );

  let iface = unit.items()[15].unwrap_contract_ref();
  assert_eq!(iface.kind(), ContractKind::Interface);
  assert!(!iface.is_abstract());

  let lib = unit.items()[16].unwrap_contract_ref();
  assert_eq!(lib.kind(), ContractKind::Library);

  let vault = unit.items()[17].unwrap_contract_ref();
  assert!(vault.is_abstract());
  assert_eq!(vault.kind(), ContractKind::Contract);
  assert_eq!(vault.bases().len(), 2);
  assert!(vault.storage_layout().is_some());
  assert_eq!(vault.items().len(), 25);

  // NatSpec leading comment reaches `Vault` cleanly.
  let vault_ns: Vec<_> = leading_natspec(src, lib.span().end(), vault.span().start()).collect();
  assert_eq!(vault_ns.len(), 1);
  assert_eq!(*vault_ns[0].raw_ref(), "/// @title Vault");

  // State variable specifiers: immutable, transient, variable named `transient`, double `transient`.
  let cap_var = vault.items()[6].unwrap_state_variable_ref();
  assert_eq!(
    cap_var.mutability().expect("immutable").data(),
    &VariableMutability::Immutable
  );
  let lock_var = vault.items()[7].unwrap_state_variable_ref();
  assert_eq!(
    lock_var.location().expect("transient").data(),
    &DataLocation::Transient
  );
  assert_eq!(lock_var.name().source_ref(), &"lock");

  let named_transient = vault.items()[8].unwrap_state_variable_ref();
  assert!(named_transient.location().is_none());
  assert_eq!(named_transient.name().source_ref(), &"transient");

  let double_transient = vault.items()[9].unwrap_state_variable_ref();
  assert_eq!(
    double_transient.location().expect("transient").data(),
    &DataLocation::Transient
  );
  assert_eq!(double_transient.name().source_ref(), &"transient");

  // `function() external public cb;`, `function() public localCb;`,
  // `function() external internal extIntCb;`, `function() internal internal intIntCb;`,
  // `function() external[] public cbs;`
  assert_eq!(
    vault.items()[11]
      .unwrap_state_variable_ref()
      .name()
      .source_ref(),
    &"cb"
  );
  assert_eq!(
    vault.items()[12]
      .unwrap_state_variable_ref()
      .visibility()
      .expect("vis")
      .data(),
    &Visibility::Public
  );
  assert_eq!(
    vault.items()[13]
      .unwrap_state_variable_ref()
      .visibility()
      .expect("vis")
      .data(),
    &Visibility::Internal
  );
  assert_eq!(
    vault.items()[14]
      .unwrap_state_variable_ref()
      .visibility()
      .expect("vis")
      .data(),
    &Visibility::Internal
  );
  assert!(
    vault.items()[15]
      .unwrap_state_variable_ref()
      .ty()
      .is_array()
  );

  // Contextual `error` as a state variable type (`error public errVar;`).
  assert_eq!(
    vault.items()[16]
      .unwrap_state_variable_ref()
      .name()
      .source_ref(),
    &"errVar"
  );

  // `constructor`, `fallback`, `receive`, `function fallback()`, `function receive()`.
  assert_eq!(
    vault.items()[17].unwrap_function_ref().kind(),
    FunctionKind::Constructor
  );
  assert_eq!(
    vault.items()[23].unwrap_function_ref().kind(),
    FunctionKind::Fallback
  );
  assert_eq!(
    vault.items()[24].unwrap_function_ref().kind(),
    FunctionKind::Receive
  );

  // `layout at` before `is`.
  let layout_first = unit.items()[18].unwrap_contract_ref();
  assert!(layout_first.storage_layout().is_some());
  assert_eq!(layout_first.bases().len(), 2);

  // Display round-trip reparses cleanly to identical printed form.
  let printed = unit.to_string();
  let reparsed = parse_source_unit(printed.as_str()).expect("printed source unit reparses");
  assert_eq!(reparsed.to_string(), printed);

  // Invalid `abstract interface`, unnamed legacy `function() {}`, and empty lists are rejected.
  assert!(parse_source_unit("abstract interface I {}").is_err());
  assert!(parse_source_unit("contract C { function() external {} }").is_err());
  assert!(parse_source_unit("import {} from \"a.sol\";").is_err());
  assert!(parse_source_unit("using {} for uint;").is_err());
  assert!(parse_source_unit("pragma ;").is_err());

  // Verbose recovery on top-level source units.
  let (res, parts) = parse_source_unit_in("pragma ; contract Good {}", Global);
  let recovered = res.expect("recovers source unit");
  assert_eq!(recovered.items().len(), 1);
  assert!(parts.emitter.errors().count() >= 1);
}

#[test]
fn iterative_else_if_chain_200_parses_compares_prints_and_drops_without_recursion() {
  const BRANCHES: usize = 200;
  let mut src = alloc::string::String::from("{ ");
  for i in 0..BRANCHES {
    if i > 0 {
      src.push_str(" else ");
    }
    src.push_str(&format!("if (x == {i}) y = {i};"));
  }
  src.push_str(" else y = 999; }");

  // Strict depth limit of 8 proves the 200-branch `else if` chain is iterative, not recursive.
  let limits = Limits::DEFAULT.with_levels(8);
  let mut inp1 = Input::<SolFatalContext<'_, str>>::with(&src, State::solidity(), Fatal, limits);
  let b1 = parsol::block(&mut inp1).expect("200-branch else-if chain parses within depth 8");
  assert!(inp1.is_end().expect("eof"));

  let mut inp2 = Input::<SolFatalContext<'_, str>>::with(&src, State::solidity(), Fatal, limits);
  let b2 = parsol::block(&mut inp2).expect("second parse");

  assert_eq!(b1, b2);
  let printed = b1.to_string();
  let dbg = format!("{b1:?}");
  assert!(printed.len() > BRANCHES * 10);
  assert!(dbg.len() > BRANCHES * 20);

  let mut inp3 =
    Input::<SolFatalContext<'_, str>>::with(&printed, State::solidity(), Fatal, limits);
  let reparsed = parsol::block(&mut inp3).expect("printed 200-branch else-if chain reparses");
  assert_eq!(reparsed.to_string(), printed);

  drop(b1);
  drop(b2);
  drop(reparsed);
}

#[test]
fn block_and_statement_count_one_level() {
  // 4 nested blocks consume exactly 4 descent levels (1 per `{ ... }`, not 2).
  let src = "{ { { { break; } } } }";
  let mut ok_inp = Input::<SolFatalContext<'_, str>>::with(
    src,
    State::solidity(),
    Fatal,
    Limits::DEFAULT.with_levels(4),
  );
  assert!(parsol::block(&mut ok_inp).is_ok());

  let mut deep_inp = Input::<SolFatalContext<'_, str>>::with(
    src,
    State::solidity(),
    Fatal,
    Limits::DEFAULT.with_levels(3),
  );
  assert!(matches!(
    parsol::block(&mut deep_inp),
    Err(Failure::Halt(Halt::Depth { .. }))
  ));

  // `parse_block` enforces `DEFAULT_MAX_DEPTH`.
  let mut at_limit = alloc::string::String::new();
  for _ in 0..DEFAULT_MAX_DEPTH {
    at_limit.push('{');
  }
  for _ in 0..DEFAULT_MAX_DEPTH {
    at_limit.push('}');
  }
  assert!(parse_block(at_limit.as_str()).is_ok());

  let over_limit = format!("{{{at_limit}}}");
  assert!(matches!(
    parse_block(over_limit.as_str()),
    Err(Failure::Halt(Halt::Depth { .. }))
  ));
}

#[cfg(all(feature = "std", not(miri)))]
#[test]
fn default_max_depth_has_2x_debug_margin_on_2mib_thread() {
  use lexsol::tk::{Answer, Emitter, KindOf, LexErrorOf, Lexer, ParserContext};

  struct StackProbe {
    min_sp: usize,
    max_sp: usize,
  }

  impl StackProbe {
    fn new() -> Self {
      Self {
        min_sp: usize::MAX,
        max_sp: 0,
      }
    }

    #[inline(never)]
    fn record(&mut self) {
      let local = 0u8;
      let addr = core::ptr::from_ref(&local).addr();
      if addr < self.min_sp {
        self.min_sp = addr;
      }
      if addr > self.max_sp {
        self.max_sp = addr;
      }
    }

    fn stack_span(&self) -> usize {
      self.max_sp.saturating_sub(self.min_sp)
    }
  }

  impl<'inp, L, E> Emitter<'inp, L, E> for StackProbe
  where
    L: Lexer<'inp>,
    E: From<LexErrorOf<'inp, L>>,
  {
    type Mark = ();

    fn mark(&mut self) {}
    fn rewind(&mut self, _: &L::Offset, (): ()) {}

    fn error(&mut self, _: L::Span, error: E) -> Answer<E> {
      self.record();
      Err(error.into())
    }

    fn lexer_error(&mut self, _: L::Span, error: LexErrorOf<'inp, L>) -> Answer<E> {
      self.record();
      Err(E::from(error).into())
    }

    fn token(&mut self, _: KindOf<'inp, L>, _: &L::Offset, _: &L::Offset) {
      self.record();
    }
  }

  type ProbeCx<'inp> = ParserContext<
    'inp,
    lexsol::syntactic::Lexer<str>,
    parsol::SolError<'inp, str>,
    StackProbe,
    (),
    Global,
  >;

  const THREAD_STACK: usize = 2 * 1024 * 1024;
  let handle = std::thread::Builder::new()
    .name("parsol-depth-2mib".into())
    .stack_size(THREAD_STACK)
    .spawn(|| {
      let make_blocks = |n: usize| -> alloc::string::String {
        let mut s = alloc::string::String::with_capacity(n * 2 + 6);
        for _ in 0..n {
          s.push('{');
        }
        s.push_str("break;");
        for _ in 0..n {
          s.push('}');
        }
        s
      };
      let make_parens = |n: usize| -> alloc::string::String {
        let mut s = alloc::string::String::with_capacity(n * 2 + 1);
        for _ in 0..n {
          s.push('(');
        }
        s.push('1');
        for _ in 0..n {
          s.push(')');
        }
        s
      };
      let make_assigns = |n: usize| -> alloc::string::String {
        let mut s = alloc::string::String::with_capacity(n * 4 + 1);
        for _ in 0..n {
          s.push_str("a = ");
        }
        s.push('1');
        s
      };
      let make_mappings = |n: usize| -> alloc::string::String {
        let mut s = alloc::string::String::with_capacity(n * 18 + 4);
        for _ in 0..n {
          s.push_str("mapping(uint => ");
        }
        s.push_str("uint");
        for _ in 0..n {
          s.push(')');
        }
        s
      };

      let double_depth = DEFAULT_MAX_DEPTH * 2;
      let probe_limits = Limits::DEFAULT.with_levels(double_depth + 4);

      let probe_blocks = |n: usize| -> usize {
        let s = make_blocks(n);
        let mut inp =
          Input::<ProbeCx<'_>>::with(&s, State::solidity(), StackProbe::new(), probe_limits);
        parsol::block(&mut inp).expect("nested blocks");
        inp.into_parts().emitter.stack_span()
      };
      let probe_parens = |n: usize| -> usize {
        let s = make_parens(n);
        let mut inp =
          Input::<ProbeCx<'_>>::with(&s, State::solidity(), StackProbe::new(), probe_limits);
        parsol::expression(&mut inp).expect("nested parens");
        inp.into_parts().emitter.stack_span()
      };
      let probe_assigns = |n: usize| -> usize {
        let s = make_assigns(n);
        let mut inp =
          Input::<ProbeCx<'_>>::with(&s, State::solidity(), StackProbe::new(), probe_limits);
        parsol::expression(&mut inp).expect("nested assigns");
        inp.into_parts().emitter.stack_span()
      };
      let probe_mappings = |n: usize| -> usize {
        let s = make_mappings(n);
        let mut inp =
          Input::<ProbeCx<'_>>::with(&s, State::solidity(), StackProbe::new(), probe_limits);
        parsol::type_name(&mut inp).expect("nested mappings");
        inp.into_parts().emitter.stack_span()
      };

      // Verify BOTH `DEFAULT_MAX_DEPTH` and `2 * DEFAULT_MAX_DEPTH` succeed on a 2 MiB thread
      // across all 4 recursive shapes, and print exact stack usage measurements.
      let b_lo = probe_blocks(16);
      let b_hi = probe_blocks(double_depth);
      let p_lo = probe_parens(16);
      let p_hi = probe_parens(double_depth);
      let a_lo = probe_assigns(16);
      let a_hi = probe_assigns(double_depth);
      let m_lo = probe_mappings(16);
      let m_hi = probe_mappings(double_depth);

      let delta = double_depth - 16;
      std::eprintln!(
        "parsol 2 MiB debug stack measurement (DEFAULT_MAX_DEPTH={DEFAULT_MAX_DEPTH}, 2x={double_depth}):\n\
         - blocks:   span@{double_depth}={b_hi} B (~{} B/level)\n\
         - parens:   span@{double_depth}={p_hi} B (~{} B/level)\n\
         - assigns:  span@{double_depth}={a_hi} B (~{} B/level)\n\
         - mappings: span@{double_depth}={m_hi} B (~{} B/level)",
        b_hi.saturating_sub(b_lo) / delta,
        p_hi.saturating_sub(p_lo) / delta,
        a_hi.saturating_sub(a_lo) / delta,
        m_hi.saturating_sub(m_lo) / delta,
      );

      let max_span = b_hi.max(p_hi).max(a_hi).max(m_hi);
      assert!(
        max_span < THREAD_STACK,
        "2x DEFAULT_MAX_DEPTH stack span {max_span} exceeded 2 MiB"
      );
    })
    .expect("spawn 2 MiB thread");

  handle
    .join()
    .expect("2 MiB depth headroom thread succeeded");
}
