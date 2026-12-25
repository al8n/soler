#![cfg(all(feature = "solidity", feature = "yul"))]

use lexsol::{
  EvmVersion, Language, State,
  error::{
    DecimalError, EscapeSequenceError, HexStringError, HexadecimalError, StringError,
    sol as sol_err, yul as yul_err,
  },
  lossless, sol, syntactic,
  tk::{Fatal, FatalContext, Input, Tokens, conformance::Harness, lexer::Lexer as _},
  types::LitStrDelimiterKind,
  yul,
};
use tokora::{SimpleSpan, lexer::Lexed};

// ── Conformance harness tests (run, run_cut, run_moved) ─────────────────────────────────────────

const YUL_CORPUS: &[&str] = &[
  "",
  "   \t\r\n\x0C  ",
  "// line comment",
  "// line comment\nlet x := 1",
  "/* block comment */ let x := 0x1a",
  "/* unclosed comment",
  "{ let x := add(1, 2) mstore(0, x) }",
  "function foo(a, b) -> r { for { let i := 0 } lt(i, 10) { i := add(i, 1) } { if eq(i, 5) { break } } switch a case 0 { r := 1 } default { leave } }",
  "\"hello \\n \\x41 \\u0041\" 'single \\' quote' hex\"dead_beef\" hex'00ff' hex\"\" hex''",
  "\"\" '' \"unclosed \"bad\\q\\x1\\u12\" hex\"_ab_\" hex\"a\" hex\"ab__cd\"",
  "0 1 42 0x0 0xdeadBEEF 0x 0x_1 0x1G 0X12 01 0012 1_000 123abc",
  ": - / @ €",
  "x.address y.offset z.number",
];

const SOL_CORPUS: &[&str] = &[
  "",
  "   \t\r\n\x0C  ",
  "// line comment",
  "// line comment\nuint256 x = 1;",
  "/* block */ contract C { function f() external payable returns (bytes32) { return 0xdead_beef; } }",
  "/* unclosed block",
  "0 1 1_000 0.5 .5 1.25e-10 1e+5 1.a 1e+x 1e+ 1. 0. 00 01 00.5 1__2 1_ 0x 0x_1 0x1_ 0x1__2 0x1G 0X12",
  "\"\" '' \"hello\\n\\x41\\u0041\" 'single' hex\"\" hex'' hex\"ab_cd\" unicode\"\" unicode'' unicode\"hi 🌍 \\u0041\" unicode'🦀'",
  "\"unclosed \"bad\\z\\x1\\u12\" unicode\"bad\\q\n\" hex\"_ab\" hex\"ab_\" hex\"ab__cd\" hex\"f\"",
  "a += b -= c *= d /= e %= f &= g |= h ^= i <<= j >>= k >>>= l; x == y != z <= w >= u && v || !~++--** => -> << >> >>>",
  "uint uint8 uint256 int int8 int256 bytes bytes1 bytes32 fixed fixed128x18 fixed0x1 fixed8x0 ufixed ufixed8x1 wei gwei ether seconds minutes hours days weeks years",
  "@ # ` €",
];

const ASSEMBLY_CORPUS: &[&str] = &[
  "{ let x := add(1, 2) } uint256 y = 1.5e-2;",
  "{ if eq(callvalue(), 0) { revert(0, 0) } } contract Done {}",
  "{ /* yul comment */ let s := hex\"dead_beef\" } /* sol comment */ string memory t = unicode\"🦀\";",
  "{ let x := 01 } uint256 after = 0x1_2;",
  "{ unclosed",
  "} uint256 stray = 1;",
];

#[test]
fn conformance_yul_syntactic_str_and_bytes() {
  for &text in YUL_CORPUS {
    let copy = String::from(text);
    let str_h = Harness::<yul::syntactic::Lexer<str>>::new();
    str_h.run(text);
    str_h.run_cut(text);
    str_h.run_moved(text, copy.as_str());

    let b = text.as_bytes();
    let b_copy = b.to_vec();
    let bytes_h = Harness::<yul::syntactic::Lexer<[u8]>>::new();
    bytes_h.run(b);
    bytes_h.run_cut(b);
    bytes_h.run_moved(b, b_copy.as_slice());
  }
}

#[test]
fn conformance_yul_lossless_str_and_bytes() {
  for &text in YUL_CORPUS {
    let copy = String::from(text);
    let str_h = Harness::<yul::lossless::Lexer<str>>::new();
    str_h.run(text);
    str_h.run_cut(text);
    str_h.run_moved(text, copy.as_str());

    let b = text.as_bytes();
    let b_copy = b.to_vec();
    let bytes_h = Harness::<yul::lossless::Lexer<[u8]>>::new();
    bytes_h.run(b);
    bytes_h.run_cut(b);
    bytes_h.run_moved(b, b_copy.as_slice());
  }
}

#[test]
fn conformance_sol_syntactic_str_and_bytes() {
  for &text in SOL_CORPUS {
    let copy = String::from(text);
    let str_h = Harness::<sol::syntactic::Lexer<str>>::new();
    str_h.run(text);
    str_h.run_cut(text);
    str_h.run_moved(text, copy.as_str());

    let b = text.as_bytes();
    let b_copy = b.to_vec();
    let bytes_h = Harness::<sol::syntactic::Lexer<[u8]>>::new();
    bytes_h.run(b);
    bytes_h.run_cut(b);
    bytes_h.run_moved(b, b_copy.as_slice());
  }
}

#[test]
fn conformance_sol_lossless_str_and_bytes() {
  for &text in SOL_CORPUS {
    let copy = String::from(text);
    let str_h = Harness::<sol::lossless::Lexer<str>>::new();
    str_h.run(text);
    str_h.run_cut(text);
    str_h.run_moved(text, copy.as_str());

    let b = text.as_bytes();
    let b_copy = b.to_vec();
    let bytes_h = Harness::<sol::lossless::Lexer<[u8]>>::new();
    bytes_h.run(b);
    bytes_h.run_cut(b);
    bytes_h.run_moved(b, b_copy.as_slice());
  }
}

#[test]
fn conformance_combined_mode_switching_syntactic_and_lossless() {
  for &text in SOL_CORPUS {
    let syn_sol = Harness::<syntactic::Lexer<str>>::starting_in(State::solidity());
    syn_sol.run(text);
    syn_sol.run_cut(text);
  }
  for &text in YUL_CORPUS {
    let syn_yul = Harness::<syntactic::Lexer<str>>::starting_in(State::yul());
    syn_yul.run(text);
    syn_yul.run_cut(text);
  }
  for &text in ASSEMBLY_CORPUS {
    let copy = String::from(text);
    let syn_asm = Harness::<syntactic::Lexer<str>>::starting_in(State::assembly());
    syn_asm.run(text);
    syn_asm.run_cut(text);
    syn_asm.run_moved(text, copy.as_str());

    let loss_asm = Harness::<lossless::Lexer<str>>::starting_in(State::assembly());
    loss_asm.run(text);
    loss_asm.run_cut(text);
    loss_asm.run_moved(text, copy.as_str());

    let b = text.as_bytes();
    let b_copy = b.to_vec();
    let syn_asm_b = Harness::<syntactic::Lexer<[u8]>>::starting_in(State::assembly());
    syn_asm_b.run(b);
    syn_asm_b.run_cut(b);
    syn_asm_b.run_moved(b, b_copy.as_slice());
  }
}

// ── Mid-input mode switching via `Input::set_state` ─────────────────────────────────────────────

#[test]
fn mid_input_set_state_assembly_roundtrip() {
  let src = r#"assembly "evmasm" { let x := add(1, 2) if x { mstore(0, x) } } uint256 y = 1.5e-2;"#;
  let mut inp =
    Input::<FatalContext<'_, syntactic::Lexer<str>, lexsol::error::Errors<char>>>::new(src, Fatal);

  // Solidity tokens before `{`.
  let kw = inp.next().unwrap().unwrap();
  assert_eq!(
    kw.data,
    syntactic::Token::Sol(sol::syntactic::Token::Assembly)
  );
  assert_eq!(inp.state().language(), Language::Solidity);

  let dialect = inp.next().unwrap().unwrap();
  assert!(matches!(
    dialect.data,
    syntactic::Token::Sol(sol::syntactic::Token::Lit(sol::Lit::String(
      sol::LitStr::Regular(_)
    )))
  ));

  // Peek Solidity `{`, then switch to Yul inline-assembly mode — `set_state` re-scans `{` as Yul!
  assert_eq!(
    inp.peek().unwrap(),
    Some(syntactic::TokenKind::Sol(sol::syntactic::TokenKind::LBrace))
  );
  inp.set_state(State::assembly());
  assert!(inp.state().is_assembly());
  assert_eq!(inp.state().assembly_depth(), 0);

  let open = inp.next().unwrap().unwrap();
  assert_eq!(
    open.data,
    syntactic::Token::Yul(yul::syntactic::Token::LBrace)
  );
  assert_eq!(inp.state().assembly_depth(), 1);

  // Consume Yul tokens until the matching outer `}` returns to Solidity mode.
  let mut yul_tokens = Vec::new();
  loop {
    let tok = inp.next().unwrap().unwrap().data;
    assert!(tok.is_yul());
    let done = inp.state().is_solidity();
    yul_tokens.push(tok);
    if done {
      break;
    }
  }
  assert_eq!(inp.state(), &State::solidity());
  assert_eq!(
    yul_tokens.last(),
    Some(&syntactic::Token::Yul(yul::syntactic::Token::RBrace))
  );

  // Immediately back in Solidity mode without another `set_state`!
  let mut sol_tail = Vec::new();
  while let Some(tok) = inp.next().unwrap() {
    sol_tail.push(tok.data);
  }
  assert_eq!(
    sol_tail,
    vec![
      syntactic::Token::Sol(sol::syntactic::Token::Uint(sol::Uint::U256)),
      syntactic::Token::Sol(sol::syntactic::Token::Identifier("y")),
      syntactic::Token::Sol(sol::syntactic::Token::Assign),
      syntactic::Token::Sol(sol::syntactic::Token::Lit(sol::Lit::lit_decimal("1.5e-2"))),
      syntactic::Token::Sol(sol::syntactic::Token::Semicolon),
    ]
  );
}

// ── Literals, keywords, EVM builtins, and error diagnostics ─────────────────────────────────────

#[test]
fn sol_literals_and_types() {
  let src = "0 42 1_000 0.5 .5 1.25e-10 1e+5 0x0 0xdead_BEEF true false \"\" '' \"hi\" 'lo' hex\"\" hex'' hex\"ab_cd\" unicode\"\" unicode'' unicode\"🌍\" wei gwei ether seconds minutes hours days weeks years bytes bytes1 bytes32 int int8 int256 uint uint8 uint256 fixed fixed128x18 ufixed ufixed8x1";
  let toks: Vec<_> = Tokens::<sol::syntactic::Lexer<str>>::new(src)
    .map(|item| item.into_data().unwrap_token())
    .collect();

  assert_eq!(
    toks[0],
    sol::syntactic::Token::Lit(sol::Lit::lit_decimal("0"))
  );
  assert_eq!(
    toks[1],
    sol::syntactic::Token::Lit(sol::Lit::lit_decimal("42"))
  );
  assert_eq!(
    toks[2],
    sol::syntactic::Token::Lit(sol::Lit::lit_decimal("1_000"))
  );
  assert_eq!(
    toks[3],
    sol::syntactic::Token::Lit(sol::Lit::lit_decimal("0.5"))
  );
  assert_eq!(
    toks[4],
    sol::syntactic::Token::Lit(sol::Lit::lit_decimal(".5"))
  );
  assert_eq!(
    toks[5],
    sol::syntactic::Token::Lit(sol::Lit::lit_decimal("1.25e-10"))
  );
  assert_eq!(
    toks[6],
    sol::syntactic::Token::Lit(sol::Lit::lit_decimal("1e+5"))
  );
  assert_eq!(
    toks[7],
    sol::syntactic::Token::Lit(sol::Lit::lit_hexadecimal("0x0"))
  );
  assert_eq!(
    toks[8],
    sol::syntactic::Token::Lit(sol::Lit::lit_hexadecimal("0xdead_BEEF"))
  );
  assert_eq!(
    toks[9],
    sol::syntactic::Token::Lit(sol::Lit::lit_true("true"))
  );
  assert_eq!(
    toks[10],
    sol::syntactic::Token::Lit(sol::Lit::lit_false("false"))
  );
  assert_eq!(
    toks[11],
    sol::syntactic::Token::Lit(sol::Lit::lit_empty_double_quoted_string("\"\""))
  );
  assert_eq!(
    toks[12],
    sol::syntactic::Token::Lit(sol::Lit::lit_empty_single_quoted_string("''"))
  );
  assert_eq!(
    toks[13],
    sol::syntactic::Token::Lit(sol::Lit::lit_double_quoted_regular_string("\"hi\""))
  );
  assert_eq!(
    toks[14],
    sol::syntactic::Token::Lit(sol::Lit::lit_single_quoted_regular_string("'lo'"))
  );
  assert_eq!(
    toks[15],
    sol::syntactic::Token::Lit(sol::Lit::lit_double_quoted_hex_string("hex\"\""))
  );
  assert_eq!(
    toks[16],
    sol::syntactic::Token::Lit(sol::Lit::lit_single_quoted_hex_string("hex''"))
  );
  assert_eq!(
    toks[17],
    sol::syntactic::Token::Lit(sol::Lit::lit_double_quoted_hex_string("hex\"ab_cd\""))
  );
  assert_eq!(
    toks[18],
    sol::syntactic::Token::Lit(sol::Lit::lit_double_quoted_unicode_string("unicode\"\""))
  );
  assert_eq!(
    toks[19],
    sol::syntactic::Token::Lit(sol::Lit::lit_single_quoted_unicode_string("unicode''"))
  );
  assert_eq!(
    toks[20],
    sol::syntactic::Token::Lit(sol::Lit::lit_double_quoted_unicode_string("unicode\"🌍\""))
  );
  assert_eq!(
    toks[21],
    sol::syntactic::Token::Denomination(sol::Denomination::Wei)
  );
  assert_eq!(
    toks[29],
    sol::syntactic::Token::Denomination(sol::Denomination::Years)
  );
  assert_eq!(toks[30], sol::syntactic::Token::Bytes);
  assert_eq!(
    toks[31],
    sol::syntactic::Token::FixedBytes(sol::FixedBytes::BYTES1)
  );
  assert_eq!(
    toks[32],
    sol::syntactic::Token::FixedBytes(sol::FixedBytes::BYTES32)
  );
  assert_eq!(toks[33], sol::syntactic::Token::Int(sol::Int::I256));
  assert_eq!(toks[34], sol::syntactic::Token::Int(sol::Int::I8));
  assert_eq!(toks[35], sol::syntactic::Token::Int(sol::Int::I256));
  assert_eq!(toks[36], sol::syntactic::Token::Uint(sol::Uint::U256));
  assert_eq!(toks[37], sol::syntactic::Token::Uint(sol::Uint::U8));
  assert_eq!(toks[38], sol::syntactic::Token::Uint(sol::Uint::U256));
  assert_eq!(toks[39], sol::syntactic::Token::Fixed("fixed"));
  assert_eq!(toks[40], sol::syntactic::Token::Fixed("fixed128x18"));
  assert_eq!(toks[41], sol::syntactic::Token::UFixed("ufixed"));
  assert_eq!(toks[42], sol::syntactic::Token::UFixed("ufixed8x1"));
}

#[test]
fn yul_errors_and_bytes_leading_zero_no_panic() {
  // Leading zero on `[u8]` previously panicked in 358ebac (`Some(0)` vs `Some(b'0')`).
  let items: Vec<_> = Tokens::<yul::syntactic::Lexer<[u8]>>::new(b"01 0012").collect();
  assert_eq!(items.len(), 2);
  let e0 = items[0].data().unwrap_error_ref();
  assert!(matches!(
    e0.front(),
    Some(yul_err::Error::Decimal(DecimalError::LeadingZeros(_)))
  ));
  let e1 = items[1].data().unwrap_error_ref();
  assert!(matches!(
    e1.front(),
    Some(yul_err::Error::Decimal(DecimalError::LeadingZeros(_)))
  ));

  // Empty strings in Yul produce `EmptyStringError`.
  let empty: Vec<_> = Tokens::<yul::syntactic::Lexer<str>>::new("\"\" ''").collect();
  assert_eq!(empty.len(), 2);
  assert_eq!(
    empty[0].data().unwrap_error_ref().front(),
    Some(&yul_err::Error::empty_double_quote(SimpleSpan::new(0, 2)))
  );
  assert_eq!(
    empty[1].data().unwrap_error_ref().front(),
    Some(&yul_err::Error::empty_single_quote(SimpleSpan::new(3, 5)))
  );

  // Hex string trailing underscore, unpaired digit, consecutive underscores, leading underscore.
  let hex_errs: Vec<_> =
    Tokens::<yul::syntactic::Lexer<str>>::new("hex\"ab_\" hex\"f\" hex\"ab__cd\" hex\"_ab\"")
      .collect();
  assert_eq!(hex_errs.len(), 4);
  assert!(matches!(
    hex_errs[0].data().unwrap_error_ref().front(),
    Some(yul_err::Error::HexString(
      HexStringError::TrailingUnderscore(_)
    ))
  ));
  assert!(matches!(
    hex_errs[1].data().unwrap_error_ref().front(),
    Some(yul_err::Error::HexString(HexStringError::Unpaired(_)))
  ));
  assert!(matches!(
    hex_errs[2].data().unwrap_error_ref().front(),
    Some(yul_err::Error::HexString(
      HexStringError::ConsecutiveUnderscores(_)
    ))
  ));
  assert!(matches!(
    hex_errs[3].data().unwrap_error_ref().front(),
    Some(yul_err::Error::HexString(
      HexStringError::LeadingUnderscore(_)
    ))
  ));

  // Escape sequence errors in regular & unicode strings.
  let esc: Vec<_> =
    Tokens::<sol::syntactic::Lexer<str>>::new("\"\\o\" \"\\x1\" \"\\u12\" unicode\"\\z\"")
      .collect();
  assert_eq!(esc.len(), 4);
  assert!(matches!(
    esc[0].data().unwrap_error_ref().front(),
    Some(sol_err::Error::String(StringError::EscapeSequenceError(
      EscapeSequenceError::Unsupported(_)
    )))
  ));
  assert!(matches!(
    esc[1].data().unwrap_error_ref().front(),
    Some(sol_err::Error::String(StringError::EscapeSequenceError(
      EscapeSequenceError::Hexadecimal(_)
    )))
  ));
  assert!(matches!(
    esc[2].data().unwrap_error_ref().front(),
    Some(sol_err::Error::String(StringError::EscapeSequenceError(
      EscapeSequenceError::Unicode(_)
    )))
  ));
  assert!(matches!(
    esc[3].data().unwrap_error_ref().front(),
    Some(sol_err::Error::UnicodeString(
      sol_err::UnicodeStringError::EscapeSequenceError(EscapeSequenceError::Unsupported(_))
    ))
  ));

  // Bare `0x` is incomplete; `0x1G` is unexpected suffix; `0x1_2` in Yul is malformed.
  let hex_nums: Vec<_> = Tokens::<yul::syntactic::Lexer<str>>::new("0x 0x1G 0x1_2").collect();
  assert!(matches!(
    hex_nums[0].data().unwrap_error_ref().front(),
    Some(yul_err::Error::Hexadecimal(HexadecimalError::Incomplete(_)))
  ));
  assert!(matches!(
    hex_nums[1].data().unwrap_error_ref().front(),
    Some(yul_err::Error::Hexadecimal(
      HexadecimalError::UnexpectedSuffix(_)
    ))
  ));
  assert!(matches!(
    hex_nums[2].data().unwrap_error_ref().front(),
    Some(yul_err::Error::Hexadecimal(HexadecimalError::Malformed(_)))
  ));

  // Unclosed string delimiter reporting.
  let unclosed: Vec<_> = Tokens::<yul::syntactic::Lexer<str>>::new("'abc").collect();
  assert_eq!(
    unclosed[0].data().unwrap_error_ref().front(),
    Some(&yul_err::Error::String(StringError::unclosed(
      SimpleSpan::new(0, 4),
      LitStrDelimiterKind::Single,
    )))
  );
}

#[cfg(feature = "evm")]
#[test]
fn evm_builtin_as_str_has_no_extra_quotes() {
  const ALL: &[&str] = &[
    "stop",
    "add",
    "sub",
    "mul",
    "div",
    "sdiv",
    "mod",
    "smod",
    "exp",
    "not",
    "lt",
    "gt",
    "slt",
    "sgt",
    "eq",
    "iszero",
    "and",
    "or",
    "xor",
    "byte",
    "shl",
    "shr",
    "sar",
    "clz",
    "addmod",
    "mulmod",
    "signextend",
    "keccak256",
    "pop",
    "mload",
    "mstore",
    "mstore8",
    "sload",
    "sstore",
    "tload",
    "tstore",
    "msize",
    "gas",
    "address",
    "balance",
    "selfbalance",
    "caller",
    "callvalue",
    "calldataload",
    "calldatasize",
    "calldatacopy",
    "extcodesize",
    "extcodecopy",
    "returndatasize",
    "returndatacopy",
    "mcopy",
    "extcodehash",
    "create",
    "create2",
    "call",
    "callcode",
    "delegatecall",
    "staticcall",
    "return",
    "revert",
    "selfdestruct",
    "invalid",
    "log0",
    "log1",
    "log2",
    "log3",
    "log4",
    "chainid",
    "origin",
    "gasprice",
    "blockhash",
    "blobhash",
    "coinbase",
    "timestamp",
    "number",
    "difficulty",
    "prevrandao",
    "gaslimit",
    "basefee",
    "blobbasefee",
    "slotnum",
  ];
  assert_eq!(ALL.len(), 81);
  for &name in ALL {
    let builtin = yul::EvmBuiltinFunction::from_bytes(name.as_bytes())
      .unwrap_or_else(|| panic!("missing builtin {name}"));
    assert_eq!(builtin.as_str(), name);
    assert!(yul::EvmBuiltinFunction::<()>::is_builtin(name));
  }
  assert!(!yul::EvmBuiltinFunction::<()>::is_builtin("not_a_builtin"));
}

// ── Source backing integrations ─────────────────────────────────────────────────────────────────

#[cfg(feature = "bytes_1")]
#[test]
fn bytes_backing() {
  let src = bytes_1::Bytes::from_static(b"let x := add(1, 0xff)");
  let kinds: Vec<_> = Tokens::<yul::syntactic::Lexer<bytes_1::Bytes>>::new(&src)
    .map(|item| match item.into_data() {
      Lexed::Token(tok) => tok.kind(),
      Lexed::Error(e) => panic!("unexpected error: {e:?}"),
    })
    .collect();
  assert_eq!(
    kinds,
    vec![
      yul::syntactic::TokenKind::Let,
      yul::syntactic::TokenKind::Identifier,
      yul::syntactic::TokenKind::ColonAssign,
      #[cfg(feature = "evm")]
      yul::syntactic::TokenKind::EvmBuiltin(yul::EvmBuiltinFunction::ADD),
      #[cfg(not(feature = "evm"))]
      yul::syntactic::TokenKind::Identifier,
      yul::syntactic::TokenKind::LParen,
      yul::syntactic::TokenKind::Lit(yul::Lit::lit_decimal(())),
      yul::syntactic::TokenKind::Comma,
      yul::syntactic::TokenKind::Lit(yul::Lit::lit_hexadecimal(())),
      yul::syntactic::TokenKind::RParen,
    ]
  );
}

#[cfg(feature = "hipstr_0_8")]
#[test]
fn hipstr_and_hipbyt_backings() {
  let s = hipstr_0_8::HipStr::from("uint256 x = 1 ether;");
  let s_kinds: Vec<_> = Tokens::<sol::syntactic::Lexer<hipstr_0_8::HipStr<'_>>>::new(&s)
    .map(|item| item.into_data().unwrap_token().kind())
    .collect();
  assert_eq!(
    s_kinds,
    vec![
      sol::syntactic::TokenKind::Uint(sol::Uint::U256),
      sol::syntactic::TokenKind::Identifier,
      sol::syntactic::TokenKind::Assign,
      sol::syntactic::TokenKind::Lit(sol::Lit::lit_decimal(())),
      sol::syntactic::TokenKind::Denomination(sol::Denomination::Ether),
      sol::syntactic::TokenKind::Semicolon,
    ]
  );

  let b = hipstr_0_8::HipByt::from(b"let a := 1".as_slice());
  let b_kinds: Vec<_> = Tokens::<yul::syntactic::Lexer<hipstr_0_8::HipByt<'_>>>::new(&b)
    .map(|item| item.into_data().unwrap_token().kind())
    .collect();
  assert_eq!(
    b_kinds,
    vec![
      yul::syntactic::TokenKind::Let,
      yul::syntactic::TokenKind::Identifier,
      yul::syntactic::TokenKind::ColonAssign,
      yul::syntactic::TokenKind::Lit(yul::Lit::lit_decimal(())),
    ]
  );
}

#[cfg(feature = "packvec_0_2")]
#[test]
fn packvec_backings() {
  let utf8: packvec_0_2::Utf8Vec =
    packvec_0_2::Utf8Vec::copy_from_str("assembly { let x := 1 } uint256 y = 2;");
  let mut state = State::solidity();
  let mut at = 0usize;
  let mut aside = lexsol::tk::Aside::Empty;
  let scan =
    syntactic::Lexer::<packvec_0_2::Utf8Vec>::scan(&utf8, at, &mut state, &mut aside, &mut ());
  assert!(matches!(
    scan,
    lexsol::tk::Scan::Token {
      kind: syntactic::TokenKind::Sol(sol::syntactic::TokenKind::Assembly),
      ..
    }
  ));
  if let lexsol::tk::Scan::Token { end, .. } = scan {
    at = end;
  }
  state = State::assembly();
  let rest: Vec<_> = Tokens::<syntactic::Lexer<packvec_0_2::Utf8Vec>>::resume(&utf8, at, state)
    .map(|item| item.into_data().unwrap_token().kind())
    .collect();
  assert_eq!(
    rest,
    vec![
      syntactic::TokenKind::Yul(yul::syntactic::TokenKind::LBrace),
      syntactic::TokenKind::Yul(yul::syntactic::TokenKind::Let),
      syntactic::TokenKind::Yul(yul::syntactic::TokenKind::Identifier),
      syntactic::TokenKind::Yul(yul::syntactic::TokenKind::ColonAssign),
      syntactic::TokenKind::Yul(yul::syntactic::TokenKind::Lit(yul::Lit::lit_decimal(()))),
      syntactic::TokenKind::Yul(yul::syntactic::TokenKind::RBrace),
      syntactic::TokenKind::Sol(sol::syntactic::TokenKind::Uint(sol::Uint::U256)),
      syntactic::TokenKind::Sol(sol::syntactic::TokenKind::Identifier),
      syntactic::TokenKind::Sol(sol::syntactic::TokenKind::Assign),
      syntactic::TokenKind::Sol(sol::syntactic::TokenKind::Lit(sol::Lit::lit_decimal(()))),
      syntactic::TokenKind::Sol(sol::syntactic::TokenKind::Semicolon),
    ]
  );

  let raw: packvec_0_2::Vec<u8> = packvec_0_2::Vec::copy_from_slice(b"let x := 0xff");
  let raw_kinds: Vec<_> = Tokens::<yul::syntactic::Lexer<packvec_0_2::Vec<u8>>>::new(&raw)
    .map(|item| item.into_data().unwrap_token().kind())
    .collect();
  assert_eq!(
    raw_kinds,
    vec![
      yul::syntactic::TokenKind::Let,
      yul::syntactic::TokenKind::Identifier,
      yul::syntactic::TokenKind::ColonAssign,
      yul::syntactic::TokenKind::Lit(yul::Lit::lit_hexadecimal(())),
    ]
  );
}

#[cfg(feature = "rowan_0_17")]
#[test]
fn rowan_syntax_kind_roundtrip_without_unsafe() {
  use rowan_0_17::Language as _;

  for kind in [
    yul::syntactic::SyntaxKind::LBrace,
    yul::syntactic::SyntaxKind::Block,
    yul::syntactic::SyntaxKind::Identifier,
    #[cfg(feature = "evm")]
    yul::syntactic::SyntaxKind::add_EVM,
  ] {
    let raw = <yul::Yul<yul::syntactic::SyntaxKind>>::kind_to_raw(kind);
    assert_eq!(
      <yul::Yul<yul::syntactic::SyntaxKind>>::kind_from_raw(raw),
      kind
    );
  }
  assert_eq!(yul::syntactic::SyntaxKind::from_raw(u16::MAX), None);

  let sol_raw = <sol::Solidity<sol::lossless::SyntaxKind>>::kind_to_raw(
    sol::lossless::SyntaxKind::MultiLineComment,
  );
  assert_eq!(
    <sol::Solidity<sol::lossless::SyntaxKind>>::kind_from_raw(sol_raw),
    sol::lossless::SyntaxKind::MultiLineComment
  );
}

#[test]
fn state_size_and_evm_version_preservation_through_assembly() {
  assert_eq!(
    core::mem::size_of::<State>(),
    2 * core::mem::size_of::<usize>()
  );
  assert_eq!(EvmVersion::default(), EvmVersion::Osaka);
  assert_eq!(State::default(), State::solidity());
  assert_eq!(State::solidity().evm_version(), EvmVersion::Osaka);
  assert_eq!(State::yul().evm_version(), EvmVersion::Osaka);
  assert_eq!(State::assembly().evm_version(), EvmVersion::Osaka);
  assert!(EvmVersion::Homestead < EvmVersion::London);
  assert!(EvmVersion::London < EvmVersion::Paris);
  assert!(EvmVersion::Paris < EvmVersion::Cancun);
  assert!(EvmVersion::Cancun < EvmVersion::Osaka);
  assert!(EvmVersion::Osaka < EvmVersion::Amsterdam);
  assert_eq!(EvmVersion::Osaka.as_str(), "osaka");
  assert_eq!(EvmVersion::Amsterdam.to_string(), "amsterdam");

  // Entering and leaving `assembly { ... }` preserves `EvmVersion`.
  let src = "assembly { let x := 1 { let y := 2 } } uint256 z = 3;";
  let start_state = State::solidity().with_evm_version(EvmVersion::London);
  let mut inp = Input::<FatalContext<'_, syntactic::Lexer<str>, lexsol::error::Errors<char>>>::with(
    src,
    start_state,
    Fatal,
    lexsol::tk::Limits::DEFAULT,
  );

  let kw = inp.next().unwrap().unwrap();
  assert_eq!(
    kw.data,
    syntactic::Token::Sol(sol::syntactic::Token::Assembly)
  );
  let asm = inp.state().enter_assembly();
  assert!(asm.is_assembly());
  assert_eq!(asm.assembly_depth(), 0);
  assert_eq!(asm.evm_version(), EvmVersion::London);
  inp.set_state(asm);

  loop {
    let tok = inp.next().unwrap().unwrap().data;
    assert!(tok.is_yul());
    assert_eq!(inp.state().evm_version(), EvmVersion::London);
    if inp.state().is_solidity() {
      break;
    }
  }
  assert_eq!(inp.state(), &start_state);

  // Solidity's own tokens do not depend on `EvmVersion`.
  let sol_src = "uint256 basefee = prevrandao + mcopy + tload + tstore + clz + slotnum;";
  let hom_toks: Vec<_> = Tokens::<syntactic::Lexer<str>>::resume(
    sol_src,
    0,
    State::solidity().with_evm_version(EvmVersion::Homestead),
  )
  .map(|item| item.into_data().unwrap_token())
  .collect();
  let ams_toks: Vec<_> = Tokens::<syntactic::Lexer<str>>::resume(
    sol_src,
    0,
    State::solidity().with_evm_version(EvmVersion::Amsterdam),
  )
  .map(|item| item.into_data().unwrap_token())
  .collect();
  assert_eq!(hom_toks, ams_toks);
}

#[cfg(feature = "evm")]
#[test]
fn evm_version_gates_only_the_nine_solc_exception_builtins() {
  use yul::EvmBuiltinFunction;

  const GATED: &[(&str, EvmVersion, EvmVersion, EvmBuiltinFunction)] = &[
    (
      "basefee",
      EvmVersion::Berlin,
      EvmVersion::London,
      EvmBuiltinFunction::BASEFEE,
    ),
    (
      "prevrandao",
      EvmVersion::London,
      EvmVersion::Paris,
      EvmBuiltinFunction::PREVRANDAO,
    ),
    (
      "blobhash",
      EvmVersion::Shanghai,
      EvmVersion::Cancun,
      EvmBuiltinFunction::BLOBHASH,
    ),
    (
      "blobbasefee",
      EvmVersion::Shanghai,
      EvmVersion::Cancun,
      EvmBuiltinFunction::BLOBBASEFEE,
    ),
    (
      "mcopy",
      EvmVersion::Shanghai,
      EvmVersion::Cancun,
      EvmBuiltinFunction::MCOPY,
    ),
    (
      "tload",
      EvmVersion::Shanghai,
      EvmVersion::Cancun,
      EvmBuiltinFunction::TLOAD,
    ),
    (
      "tstore",
      EvmVersion::Shanghai,
      EvmVersion::Cancun,
      EvmBuiltinFunction::TSTORE,
    ),
    (
      "clz",
      EvmVersion::Prague,
      EvmVersion::Osaka,
      EvmBuiltinFunction::CLZ,
    ),
    (
      "slotnum",
      EvmVersion::Osaka,
      EvmVersion::Amsterdam,
      EvmBuiltinFunction::SLOTNUM,
    ),
  ];

  for &(word, before, at, builtin) in GATED {
    assert_eq!(builtin.min_evm_version(), at);
    assert!(!builtin.is_active_in(before));
    assert!(builtin.is_active_in(at));

    // Standalone Yul syntactic lexer: inactive -> Identifier, active -> EvmBuiltin.
    let syn_before: Vec<_> =
      Tokens::<yul::syntactic::Lexer<str>>::resume(word, 0, State::yul().with_evm_version(before))
        .map(|item| item.into_data().unwrap_token().kind())
        .collect();
    assert_eq!(syn_before, vec![yul::syntactic::TokenKind::Identifier]);

    let syn_at: Vec<_> =
      Tokens::<yul::syntactic::Lexer<str>>::resume(word, 0, State::yul().with_evm_version(at))
        .map(|item| item.into_data().unwrap_token().kind())
        .collect();
    assert_eq!(syn_at, vec![yul::syntactic::TokenKind::EvmBuiltin(builtin)]);

    // Standalone Yul lossless lexer agrees.
    let loss_before: Vec<_> =
      Tokens::<yul::lossless::Lexer<str>>::resume(word, 0, State::yul().with_evm_version(before))
        .map(|item| item.into_data().unwrap_token().kind())
        .collect();
    assert_eq!(loss_before, vec![yul::lossless::TokenKind::Identifier]);

    let loss_at: Vec<_> =
      Tokens::<yul::lossless::Lexer<str>>::resume(word, 0, State::yul().with_evm_version(at))
        .map(|item| item.into_data().unwrap_token().kind())
        .collect();
    assert_eq!(loss_at, vec![yul::lossless::TokenKind::EvmBuiltin(builtin)]);
  }

  // Default state is Osaka: `clz` is reserved, `slotnum` is an ordinary identifier.
  let default_toks: Vec<_> = Tokens::<yul::syntactic::Lexer<str>>::new("clz slotnum")
    .map(|item| item.into_data().unwrap_token().kind())
    .collect();
  assert_eq!(
    default_toks,
    vec![
      yul::syntactic::TokenKind::EvmBuiltin(EvmBuiltinFunction::CLZ),
      yul::syntactic::TokenKind::Identifier,
    ]
  );

  // Non-exception EVM built-ins (including `difficulty`, `chainid`, `shl`, `create2`) stay
  // reserved even on Homestead.
  let always_reserved: Vec<_> = Tokens::<yul::syntactic::Lexer<str>>::resume(
    "add difficulty chainid shl create2 selfbalance",
    0,
    State::yul().with_evm_version(EvmVersion::Homestead),
  )
  .map(|item| item.into_data().unwrap_token().kind())
  .collect();
  assert_eq!(
    always_reserved,
    vec![
      yul::syntactic::TokenKind::EvmBuiltin(EvmBuiltinFunction::ADD),
      yul::syntactic::TokenKind::EvmBuiltin(EvmBuiltinFunction::DIFFICULTY),
      yul::syntactic::TokenKind::EvmBuiltin(EvmBuiltinFunction::CHAINID),
      yul::syntactic::TokenKind::EvmBuiltin(EvmBuiltinFunction::SHL),
      yul::syntactic::TokenKind::EvmBuiltin(EvmBuiltinFunction::CREATE2),
      yul::syntactic::TokenKind::EvmBuiltin(EvmBuiltinFunction::SELFBALANCE),
    ]
  );
}
