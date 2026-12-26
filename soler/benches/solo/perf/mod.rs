//! Two-size (`lo`, `hi = 2 * lo`) performance regression workloads for `al8n/soler`.
//!
//! Shared by `peak_alloc` (exact peak live bytes) and `wall_clock` (wall clock + callgrind
//! instruction-count mode via `--list` and `--only <name> --size lo|hi --iterations <n>`).
//!
//! Every `include_str!` here uses a plain literal path so `ci/perf/sides.py instrument` can
//! derive and overlay the full instrument onto any merge-base automatically.

#![allow(dead_code)]

use std::{fmt::Write as _, hint::black_box, vec::Vec};

use lexsol::{
  State,
  sol::{lossless as sol_lossless, syntactic as sol_syntactic},
  syntactic as combined_syntactic,
  tk::{Fatal, FatalContext, Input, Limits, Tokens},
  yul::syntactic as yul_syntactic,
};

#[path = "../../support/arena.rs"]
mod arena;

use arena::Arena;

/// Reusable 16 MiB bump arena for caller-allocator benchmark rows.
const ARENA_CAPACITY: usize = 16 * 1024 * 1024;

/// A closure wrapping the measured region.
pub type Region<'a> = dyn FnMut(&mut dyn FnMut()) + 'a;

/// Workload family used in reports and attribution notes.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Family {
  /// Lexing alone (`lexsol`).
  Lex,
  /// Standalone Yul parsing (`paryul`).
  Yul,
  /// Solidity parsing (`parsol`).
  Sol,
  /// Combined Solidity + inline Yul `assembly {}` parsing (`parsol` + `paryul`).
  Assembly,
}

impl Family {
  pub const fn as_str(self) -> &'static str {
    match self {
      Self::Lex => "lex",
      Self::Yul => "yul",
      Self::Sol => "sol",
      Self::Assembly => "assembly",
    }
  }
}

/// One two-size workload (`hi == 2 * lo`).
pub struct Workload {
  pub name: &'static str,
  pub family: Family,
  pub lo: usize,
  pub hi: usize,
  pub run: fn(usize, &mut Region<'_>),
}

/// Every solo perf workload, in stable table order.
pub const WORKLOADS: &[Workload] = &[
  Workload {
    name: "lex_sol_syntactic",
    family: Family::Lex,
    lo: 2,
    hi: 4,
    run: lex_sol_syntactic,
  },
  Workload {
    name: "lex_sol_lossless",
    family: Family::Lex,
    lo: 2,
    hi: 4,
    run: lex_sol_lossless,
  },
  Workload {
    name: "lex_yul_syntactic",
    family: Family::Lex,
    lo: 16,
    hi: 32,
    run: lex_yul_syntactic,
  },
  Workload {
    name: "lex_combined_assembly",
    family: Family::Lex,
    lo: 16,
    hi: 32,
    run: lex_combined_assembly,
  },
  Workload {
    name: "yul_parse_global",
    family: Family::Yul,
    lo: 16,
    hi: 32,
    run: yul_parse_global,
  },
  Workload {
    name: "yul_parse_arena",
    family: Family::Yul,
    lo: 16,
    hi: 32,
    run: yul_parse_arena,
  },
  Workload {
    name: "sol_parse_contracts_global",
    family: Family::Sol,
    lo: 2,
    hi: 4,
    run: sol_parse_contracts_global,
  },
  Workload {
    name: "sol_parse_contracts_arena",
    family: Family::Sol,
    lo: 2,
    hi: 4,
    run: sol_parse_contracts_arena,
  },
  Workload {
    name: "sol_parse_expressions_global",
    family: Family::Sol,
    lo: 32,
    hi: 64,
    run: sol_parse_expressions_global,
  },
  Workload {
    name: "sol_parse_large_contract_global",
    family: Family::Sol,
    lo: 32,
    hi: 64,
    run: sol_parse_large_contract_global,
  },
  Workload {
    name: "assembly_parse_global",
    family: Family::Assembly,
    lo: 16,
    hi: 32,
    run: assembly_parse_global,
  },
  Workload {
    name: "assembly_parse_arena",
    family: Family::Assembly,
    lo: 16,
    hi: 32,
    run: assembly_parse_arena,
  },
];

/// Four MIT-licensed real-world Solidity contracts ordered so the first 2 are ~half the byte
/// size of all 4 (`65.4 KiB` vs `131.3 KiB`, ratio `~2.01x`).
const REAL_CONTRACTS: &[&str] = &[
  include_str!("../../comparative/texts/oz_erc20.sol"),
  include_str!("../../comparative/texts/solady_fixed_point_math.sol"),
  include_str!("../../comparative/texts/oz_governor.sol"),
  include_str!("../../comparative/texts/solady_safe_transfer.sol"),
];

// ── Synthetic scaled generators (outside every measured region) ─────────────────────────────────

fn make_yul_program(n: usize) -> String {
  let mut src = String::with_capacity(n * 320 + 128);
  src.push_str("{\n");
  for i in 0..n {
    let _ = writeln!(
      src,
      "  function f{i}(a, b) -> r1, r2 {{\n    let acc := add(a, {i})\n    for {{ let k := 0 }} lt(k, 4) {{ k := add(k, 1) }} {{\n      if eq(and(acc, 1), 0) {{ acc := xor(acc, shl(2, b)) }}\n      acc := addmod(acc, mul(k, 0x101), 0xffffffff)\n    }}\n    r1 := acc\n    r2 := xor(acc, b)\n  }}"
    );
  }
  src.push_str("  let sel := shr(224, calldataload(0))\n  switch sel\n");
  for i in 0..n {
    let _ = writeln!(
      src,
      "  case 0x{tag:08x} {{\n    let x, y := f{i}(calldataload(4), calldataload(36))\n    mstore(0x00, x)\n    mstore(0x20, y)\n    return(0x00, 0x40)\n  }}",
      tag = 0x1000_0000usize + i,
    );
  }
  src.push_str("  default { revert(0, 0) }\n}\n");
  src
}

fn make_expr_contract(n: usize) -> String {
  let mut src = String::with_capacity(n * 420 + 256);
  src.push_str("pragma solidity ^0.8.20;\ncontract ExprPerf {\n");
  for i in 0..n {
    let _ = writeln!(
      src,
      "  function eval{i}(uint256 a, uint256 b, uint256 c, bool flag) external pure returns (uint256) {{\n    uint256 x = ((a + b * {m}) ^ (c << 3)) + (a > b ? (a - b) * 7 : (b - a) + {i});\n    uint256 y = flag ? ((x & 0xff) | ((a ** 2) % (b | 1))) : (x >> 1) + (c * 3 - a / (b | 1));\n    return (x + y) * (a != c ? 3 : 5) + ((x ^ y) >> 2);\n  }}",
      m = (i % 9) + 2,
    );
  }
  src.push_str("}\n");
  src
}

fn make_large_contract(n: usize) -> String {
  let mut src = String::with_capacity(n * 520 + 512);
  src.push_str(
    "pragma solidity ^0.8.20;\ncontract LargePerf {\n  struct Entry { address owner; uint128 amount; uint64 ts; }\n  mapping(uint256 => Entry) public entries;\n  event Updated(address indexed actor, uint256 indexed id, uint256 amount);\n  error InvalidAmount(uint256 id, uint256 got);\n",
  );
  for i in 0..n {
    let _ = writeln!(src, "  uint256 public slot{i} = {};", i * 13 + 1);
  }
  for i in 0..n {
    let _ = writeln!(
      src,
      "  function step{i}(uint256 id, uint128 qty) external returns (uint256 total) {{\n    if (qty == 0) revert InvalidAmount(id, qty);\n    Entry storage e = entries[id];\n    uint256 base = slot{i} + uint256(qty);\n    for (uint256 j = 0; j < 4; ) {{\n      total += (base ^ (j << 2)) + (id & 0xff);\n      unchecked {{ ++j; }}\n    }}\n    e.owner = msg.sender;\n    e.amount = qty;\n    e.ts = uint64(block.timestamp);\n    slot{i} = total;\n    emit Updated(msg.sender, id, total);\n  }}"
    );
  }
  src.push_str("}\n");
  src
}

fn make_assembly_contract(n: usize) -> String {
  let mut src = String::with_capacity(n * 560 + 256);
  src.push_str("pragma solidity ^0.8.20;\nlibrary AssemblyPerf {\n");
  for i in 0..n {
    let _ = writeln!(
      src,
      "  function asmKernel{i}(uint256 x, uint256 y, bytes32 salt) internal pure returns (uint256 out) {{\n    assembly (\"memory-safe\") {{\n      function mix{i}(a, b) -> u, v {{\n        u := xor(add(a, b), shl(3, a))\n        v := addmod(u, mul(b, 0x10001), 0xffffffffffffffff)\n      }}\n      let acc := xor(x, salt)\n      for {{ let k := 0 }} lt(k, 6) {{ k := add(k, 1) }} {{\n        let p, q := mix{i}(acc, add(y, k))\n        switch and(p, 3)\n        case 0 {{ acc := add(p, q) }}\n        case 1 {{ acc := xor(p, shr(2, q)) }}\n        case 2 {{ acc := mul(or(p, 1), or(q, 1)) }}\n        default {{ acc := sub(p, q) }}\n      }}\n      mstore(0x00, acc)\n      mstore(0x20, y)\n      out := keccak256(0x00, 0x40)\n    }}\n  }}"
    );
  }
  src.push_str("}\n");
  src
}

// ── Workloads ───────────────────────────────────────────────────────────────────────────────────

fn lex_sol_syntactic(n: usize, region: &mut Region<'_>) {
  let sources = &REAL_CONTRACTS[..n];
  let count: usize = sources
    .iter()
    .map(|&s| Tokens::<sol_syntactic::Lexer<str>>::new(s).count())
    .sum();
  region(&mut || {
    let mut out = Vec::with_capacity(count);
    for &source in sources {
      for item in Tokens::<sol_syntactic::Lexer<str>>::new(source) {
        out.push(item.into_data().unwrap_token());
      }
    }
    black_box(&out);
  });
}

fn lex_sol_lossless(n: usize, region: &mut Region<'_>) {
  let sources = &REAL_CONTRACTS[..n];
  let count: usize = sources
    .iter()
    .map(|&s| Tokens::<sol_lossless::Lexer<str>>::new(s).count())
    .sum();
  region(&mut || {
    let mut out = Vec::with_capacity(count);
    for &source in sources {
      for item in Tokens::<sol_lossless::Lexer<str>>::new(source) {
        out.push(item.into_data().unwrap_token());
      }
    }
    black_box(&out);
  });
}

fn lex_yul_syntactic(n: usize, region: &mut Region<'_>) {
  let source = make_yul_program(n);
  let count = Tokens::<yul_syntactic::Lexer<str>>::new(source.as_str()).count();
  region(&mut || {
    let mut out = Vec::with_capacity(count);
    for item in Tokens::<yul_syntactic::Lexer<str>>::new(source.as_str()) {
      out.push(item.into_data().unwrap_token());
    }
    black_box(&out);
  });
}

fn count_combined_tokens<'a>(source: &'a str, out: &mut Vec<combined_syntactic::Token<&'a str>>) {
  let mut inp = Input::<
    FatalContext<'a, combined_syntactic::Lexer<str>, lexsol::error::Errors<char>>,
  >::with(source, State::solidity(), Fatal, Limits::DEFAULT);
  while let Some(spanned) = inp.next().expect("perf assembly corpus must lex cleanly") {
    let tok = spanned.into_data();
    let is_assembly_kw = matches!(
      tok,
      combined_syntactic::Token::Sol(sol_syntactic::Token::Assembly)
    );
    out.push(tok);
    if is_assembly_kw {
      // Advance past optional `("memory-safe")` flags until the opening `{`, then switch mode.
      while let Some(kind) = inp.peek().expect("valid assembly header") {
        if kind == combined_syntactic::TokenKind::Sol(sol_syntactic::TokenKind::LBrace) {
          let next_state = inp.state().enter_assembly();
          inp.set_state(next_state);
          break;
        }
        let header_tok = inp.next().expect("header token").expect("present");
        out.push(header_tok.into_data());
      }
    }
  }
}

fn lex_combined_assembly(n: usize, region: &mut Region<'_>) {
  let source = make_assembly_contract(n);
  let mut probe = Vec::new();
  count_combined_tokens(source.as_str(), &mut probe);
  let count = probe.len();
  drop(probe);
  region(&mut || {
    let mut out = Vec::with_capacity(count);
    count_combined_tokens(source.as_str(), &mut out);
    black_box(&out);
  });
}

fn yul_parse_global(n: usize, region: &mut Region<'_>) {
  let source = make_yul_program(n);
  region(&mut || {
    let block = paryul::parse_block(source.as_str()).expect("perf Yul corpus must parse");
    black_box(&block);
  });
}

fn yul_parse_arena(n: usize, region: &mut Region<'_>) {
  let source = make_yul_program(n);
  let mut arena = Arena::with_capacity(ARENA_CAPACITY);
  region(&mut || {
    arena.reset();
    let lent = &arena;
    let (parsed, parts) = paryul::parse_block_fatal_in(source.as_str(), lent);
    let block = parsed.expect("perf Yul corpus must parse in arena");
    black_box((&block, &parts));
  });
}

fn sol_parse_contracts_global(n: usize, region: &mut Region<'_>) {
  let sources = &REAL_CONTRACTS[..n];
  region(&mut || {
    let mut units = Vec::with_capacity(sources.len());
    for &source in sources {
      let unit = parsol::parse_source_unit(source).expect("perf Solidity corpus must parse");
      units.push(unit);
    }
    black_box(&units);
  });
}

fn sol_parse_contracts_arena(n: usize, region: &mut Region<'_>) {
  let sources = &REAL_CONTRACTS[..n];
  let mut arena = Arena::with_capacity(ARENA_CAPACITY);
  region(&mut || {
    arena.reset();
    let lent = &arena;
    let mut units = Vec::new_in(lent);
    for &source in sources {
      let (parsed, parts) = parsol::parse_source_unit_fatal_in(source, lent);
      let unit = parsed.expect("perf Solidity corpus must parse in arena");
      drop(parts);
      units.push(unit);
    }
    black_box(&units);
  });
}

fn sol_parse_expressions_global(n: usize, region: &mut Region<'_>) {
  let source = make_expr_contract(n);
  region(&mut || {
    let unit = parsol::parse_source_unit(source.as_str()).expect("perf expr corpus must parse");
    black_box(&unit);
  });
}

fn sol_parse_large_contract_global(n: usize, region: &mut Region<'_>) {
  let source = make_large_contract(n);
  region(&mut || {
    let unit =
      parsol::parse_source_unit(source.as_str()).expect("perf large contract corpus must parse");
    black_box(&unit);
  });
}

fn assembly_parse_global(n: usize, region: &mut Region<'_>) {
  let source = make_assembly_contract(n);
  region(&mut || {
    let unit = parsol::parse_source_unit(source.as_str()).expect("perf assembly corpus must parse");
    black_box(&unit);
  });
}

fn assembly_parse_arena(n: usize, region: &mut Region<'_>) {
  let source = make_assembly_contract(n);
  let mut arena = Arena::with_capacity(ARENA_CAPACITY);
  region(&mut || {
    arena.reset();
    let lent = &arena;
    let (parsed, parts) = parsol::parse_source_unit_fatal_in(source.as_str(), lent);
    let unit = parsed.expect("perf assembly corpus must parse in arena");
    black_box((&unit, &parts));
  });
}

// ── CLI, formatting, and JSON output (shared with ci/perf/compare.py and icount.py) ────────────

/// One measured workload at both of its sizes.
pub struct Reading {
  pub name: &'static str,
  pub family: Family,
  pub lo_size: usize,
  pub hi_size: usize,
  pub lo: f64,
  pub hi: f64,
}

impl Reading {
  pub fn ratio(&self) -> Option<f64> {
    if self.lo == 0.0 {
      None
    } else {
      Some(self.hi / self.lo)
    }
  }
}

/// Which size of a workload `--only` runs.
#[derive(Clone, Copy)]
pub enum Size {
  Lo,
  Hi,
}

impl Size {
  pub const fn as_str(self) -> &'static str {
    match self {
      Self::Lo => "lo",
      Self::Hi => "hi",
    }
  }

  pub const fn of(self, workload: &Workload) -> usize {
    match self {
      Self::Lo => workload.lo,
      Self::Hi => workload.hi,
    }
  }
}

/// Parsed command-line request for `peak_alloc` or `wall_clock`.
pub enum Request {
  Measure {
    json: Option<String>,
    rounds: Option<usize>,
  },
  List,
  Count {
    workload: &'static Workload,
    size: Size,
    iterations: u64,
  },
}

/// Parses CLI flags for `peak_alloc` (`rows = None`) or `wall_clock` (`rows = Some(...)`).
pub fn request(args: &[String], rows: Option<&[&'static Workload]>) -> Request {
  let counting = rows.is_some();
  let mut json = None;
  let mut rounds = None;
  let mut list = false;
  let mut only = None;
  let mut size = None;
  let mut iterations = None;
  let mut index = 0;
  while index < args.len() {
    let flag = args[index].as_str();
    match flag {
      "--json" => json = Some(value(args, &mut index, flag).to_owned()),
      "--rounds" => {
        rounds = Some(
          value(args, &mut index, flag)
            .parse::<usize>()
            .ok()
            .filter(|&n| n > 0)
            .unwrap_or_else(|| panic!("--rounds needs a positive integer")),
        );
      }
      "--bench" | "--nocapture" => {}
      "--list" if counting => list = true,
      "--only" if counting => only = Some(value(args, &mut index, flag)),
      "--size" if counting => {
        size = Some(match value(args, &mut index, flag) {
          "lo" => Size::Lo,
          "hi" => Size::Hi,
          other => panic!("--size takes `lo` or `hi`, not `{other}`"),
        });
      }
      "--iterations" if counting => {
        iterations = Some(
          value(args, &mut index, flag)
            .parse::<u64>()
            .ok()
            .filter(|&n| n > 0)
            .unwrap_or_else(|| panic!("--iterations needs a positive integer")),
        );
      }
      other => panic!("unrecognised argument: {other}"),
    }
    index += 1;
  }

  let measuring = json.is_some() || rounds.is_some();
  if list {
    assert!(
      !measuring && only.is_none() && size.is_none() && iterations.is_none(),
      "--list takes no other argument"
    );
    return Request::List;
  }
  let Some(name) = only else {
    assert!(
      size.is_none() && iterations.is_none(),
      "--size and --iterations belong to the count mode, which --only <name> selects"
    );
    return Request::Measure { json, rounds };
  };
  assert!(
    !measuring,
    "--only counts one workload; --json and --rounds belong to the measuring mode"
  );
  let workload = rows
    .into_iter()
    .flatten()
    .copied()
    .find(|workload| workload.name == name)
    .unwrap_or_else(|| panic!("--only: no workload is named `{name}`; --list names them"));
  Request::Count {
    workload,
    size: size.unwrap_or_else(|| panic!("--only needs --size lo|hi")),
    iterations: iterations.unwrap_or_else(|| panic!("--only needs --iterations <n>")),
  }
}

fn value<'a>(args: &'a [String], index: &mut usize, flag: &str) -> &'a str {
  *index += 1;
  match args.get(*index) {
    Some(value) => value.as_str(),
    None if flag == "--json" => panic!("--json needs a path"),
    None => panic!("{flag} needs a value"),
  }
}

pub fn json_destination(args: &[String]) -> Option<String> {
  match request(args, None) {
    Request::Measure { json, .. } => json,
    Request::List | Request::Count { .. } => {
      unreachable!("count mode flags are rejected when `rows` is `None`")
    }
  }
}

pub fn assert_doubling(workload: &Workload) {
  assert_eq!(
    workload.hi,
    workload.lo * 2,
    "`{}` declares sizes that are not a doubling",
    workload.name
  );
}

pub fn list(rows: &[&'static Workload]) {
  for &workload in rows {
    assert_doubling(workload);
    println!(
      "{} {} {} {}",
      workload.name,
      workload.family.as_str(),
      workload.lo,
      workload.hi
    );
  }
}

/// Performs one small warm-up parse so any one-time runtime setup happens outside measured windows.
pub fn warm_up() {
  let unit = parsol::parse_source_unit("pragma solidity ^0.8.20; contract Warm { uint256 x; }")
    .expect("warm-up Solidity contract must parse");
  let block = paryul::parse_block("{ let x := add(1, 2) }").expect("warm-up Yul block must parse");
  black_box((&unit, &block));
}

pub fn emit_json(instrument: &str, unit: &str, rounds: usize, readings: &[Reading]) -> String {
  let mut out = String::with_capacity(readings.len() * 160 + 128);
  let _ = writeln!(
    out,
    "{{\n  \"instrument\": \"{instrument}\",\n  \"unit\": \"{unit}\",\n  \"rounds\": {rounds},\n  \"workloads\": {{"
  );
  for (index, reading) in readings.iter().enumerate() {
    let comma = if index + 1 == readings.len() { "" } else { "," };
    let _ = writeln!(
      out,
      "    \"{name}\": {{ \"family\": \"{family}\", \"lo_size\": {lo_size}, \"hi_size\": {hi_size}, \"lo\": {lo:.6}, \"hi\": {hi:.6} }}{comma}",
      name = reading.name,
      family = reading.family.as_str(),
      lo_size = reading.lo_size,
      hi_size = reading.hi_size,
      lo = reading.lo,
      hi = reading.hi,
    );
  }
  out.push_str("  }\n}\n");
  out
}

pub fn print_table(unit: &str, readings: &[Reading]) {
  let width = readings.iter().map(|r| r.name.len()).max().unwrap_or(8);
  println!(
    "\n{:<width$}  {:>8}  {:>16}  {:>16}  {:>7}",
    "workload",
    "family",
    format!("lo ({unit})"),
    format!("hi ({unit})"),
    "hi/lo",
    width = width
  );
  println!("{}", "-".repeat(width + 56));
  for reading in readings {
    let ratio = match reading.ratio() {
      Some(value) => format!("{value:.3}"),
      None => "-".to_owned(),
    };
    println!(
      "{:<width$}  {:>8}  {:>16.0}  {:>16.0}  {:>7}",
      reading.name,
      reading.family.as_str(),
      reading.lo,
      reading.hi,
      ratio,
      width = width
    );
  }
  println!();
}
