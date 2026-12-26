//! Parsers and benchmark texts shared by `comparative_count` and `comparative_memory`.
//!
//! # What is measured
//!
//! Source text (`&str`) in, full AST (or token stream for `solidity_lex`) out, and its `drop`
//! included inside every timed and memory-counted region.
//!
//! # Capability disclosure table
//!
//! Nobody is faster by silently doing less. Every parser — `soler` included — is held to the same
//! table:
//!
//! | parser | version | result | positions | comments / NatSpec | strings & numbers | recursion / depth limits | checks beyond grammar | left for later / notes |
//! |---|---|---|---|---|---|---|---|---|
//! | `soler` (`parsol`) | workspace | typed AST borrowing `&str` (`Global` allocator) | byte spans (`SimpleSpan`) | skipped during parse (`attach_docs` available via lossless lexer) | validated, kept as `&str` slices (not unescaped, not converted) | 64 levels by default (`DEFAULT_LIMITS`) | Solidity + inline Yul `assembly {}` mode switch, EVM-version-gated Yul builtins (default Osaka) | string unescaping, numeric value conversion |
//! | `soler-arena` (`parsol`) | workspace | same typed AST allocated in caller's reusable bump `Arena` | byte spans (`SimpleSpan`) | same as `soler` | same as `soler` | 64 levels by default | same as `soler` | arena backing allocated once outside the measured region and reset per parse (`0` global heap bytes inside region) |
//! | `solar` (`solar-parse`) | `=0.3.1` | arena AST (`solar_ast::SourceUnit<'ast>`) with interned `Symbol`s | `Span` (`BytePos`) | doc comments parsed and attached into AST | strings unescaped & interned, numeric literals parsed | recursion & expression depth limits | Solidity + inline Yul `assembly {}` + standalone Yul objects/blocks | `Session` kept in thread-local (no per-parse `Session` setup or `SourceMap` copy); fresh `ast::Arena` allocated and dropped each parse; `Lexer::into_tokens()` materializes `Vec<Token>` |
//! | `solang-parser` | `=0.3.5` | owned parse tree (`pt::SourceUnit`) with `String` identifiers | `Loc::File(file_no, start, end)` | all comments collected into `Vec<Comment>` | strings & numbers kept as `String`s | LALRPOP stack (no explicit depth cap) | Solidity + inline Yul `assembly {}` (grammar through Solidity ~0.8.22; no standalone Yul entry point) | full comment vector allocated on every parse |
//! | `soler-lex` (`lexsol`) | workspace | streaming zero-copy `Tokens<sol::syntactic::Lexer<str>>` | byte spans (`SimpleSpan`) | skipped | validated as `&str` slices | stateless (`()`) | Solidity lexical rules (hex, rational, unicode, hex strings, units) | streaming `Iterator` (no `Vec<Token>` allocation) |
//! | `solar-lex` (`solar-parse`) | `=0.3.1` | `Vec<Token>` via `Lexer::new(&sess, src).into_tokens()` | `Span` (`BytePos`) | skipped (doc comments tokenized) | strings unescaped & interned into `Session` | none | Solidity lexical rules | eager `Vec<Token>` allocation + symbol interning |
//! | `solang-lex` (`solang-parser`) | `=0.3.5` | streaming `Lexer::new(src, 0, &mut comments, &mut errors)` | `(usize, Token, usize)` | comments pushed into `Vec<Comment>` | borrowed `&str` token slices | none | Solidity lexical rules + pragma semver mode | streaming `Iterator` with `Vec<Comment>` collection |
//! | `soler-yul` (`paryul`) | workspace | typed Yul AST borrowing `&str` (`Global` allocator) | byte spans (`SimpleSpan`) | skipped | validated, kept as `&str` slices | 32 levels by default (`Limits::DEFAULT`) | standalone Yul grammar + EVM builtins (default Osaka) | string unescaping, numeric conversion |
//! | `soler-yul-arena` (`paryul`) | workspace | same Yul AST in caller's reusable bump `Arena` | byte spans (`SimpleSpan`) | skipped | same as `soler-yul` | 32 levels by default | same as `soler-yul` | arena backing pre-allocated and reset per parse |
//! | `solar-yul` (`solar-parse`) | `=0.3.1` | arena Yul `Object<'ast>` via `parse_yul_file_object()` | `Span` (`BytePos`) | doc comments parsed | strings unescaped & interned | recursion limits | standalone Yul object/block grammar | thread-local `Session`; fresh `ast::Arena` per parse |
//!
//! # Excluded Rust Solidity parsers
//!
//! - `slang_solidity` (`1.3.x`, MIT): builds a versioned CST / Nomic compilation model rather than
//!   a like-for-like typed Solidity AST.
//! - `tree-sitter-solidity` (`1.2.13`, MIT): C FFI concrete syntax tree grammar, not a pure-Rust
//!   AST parser.

#![allow(dead_code)]

use std::{cell::RefCell, hint::black_box};

#[path = "../../support/arena.rs"]
mod arena;

use arena::Arena;

/// Reusable 8 MiB arena capacity for `soler-arena` and `soler-yul-arena` rows.
const ARENA_CAPACITY: usize = 8 * 1024 * 1024;

/// A benchmark source text.
pub struct Text {
  /// Stable name printed in every table.
  pub name: &'static str,
  /// UTF-8 source bytes.
  pub source: &'static str,
}

/// Structural result counts used for the `"What the results hold"` parity table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Counts {
  /// Top-level items (`SourceUnit` items, standalone Yul statements, or lexed tokens).
  pub items: usize,
  /// Contract body members (`ContractItem`s / `ContractPart`s), or `None` when not applicable.
  pub members: Option<usize>,
}

/// One parser subject within a comparison class.
pub struct Subject {
  /// Display name shown in tables.
  pub name: &'static str,
  /// Timed and memory-counted region: parse (or lex), drop the result, return `true` on accept.
  pub parse: fn(&str) -> bool,
  /// Parse once and report structural counts, or return the refusal reason.
  pub check: fn(&str) -> Result<Counts, String>,
}

/// One comparison class: its corpus texts and the parsers evaluated on them (`soler*` first).
pub struct Class {
  /// Class key used by `ci/perf/comparative.py`.
  pub name: &'static str,
  /// Corpus texts for this class.
  pub texts: &'static [Text],
  /// Subjects compared on `texts` (`soler` baseline first).
  pub subjects: &'static [Subject],
}

macro_rules! text {
  ($name:literal, $path:literal) => {
    Text {
      name: $name,
      source: include_str!($path),
    }
  };
}

/// Real-world MIT Solidity contracts and synthetic MIT/Apache-2.0 stress fixtures.
pub const SOLIDITY_TEXTS: &[Text] = &[
  text!("oz_erc20", "../texts/oz_erc20.sol"),
  text!("oz_governor", "../texts/oz_governor.sol"),
  text!("oz_math", "../texts/oz_math.sol"),
  text!("solady_erc20", "../texts/solady_erc20.sol"),
  text!(
    "solady_fixed_point_math",
    "../texts/solady_fixed_point_math.sol"
  ),
  text!("solady_safe_transfer", "../texts/solady_safe_transfer.sol"),
  text!("stress_deep_nesting", "../texts/stress_deep_nesting.sol"),
  text!(
    "stress_large_contract",
    "../texts/stress_large_contract.sol"
  ),
  text!(
    "stress_heavy_assembly",
    "../texts/stress_heavy_assembly.sol"
  ),
  text!("stress_long_literals", "../texts/stress_long_literals.sol"),
];

/// Standalone Yul corpus fixtures.
pub const YUL_TEXTS: &[Text] = &[
  text!("yul_erc20_transfer", "../texts/yul_erc20_transfer.yul"),
  text!("yul_large_dispatcher", "../texts/yul_large_dispatcher.yul"),
  text!("yul_deep_calls", "../texts/yul_deep_calls.yul"),
];

// ── soler adapters ──────────────────────────────────────────────────────────────────────────────

mod soler_sol {
  use parsol::ast::SourceUnitItem;

  use super::{ARENA_CAPACITY, Arena, Counts, RefCell, black_box};

  thread_local! {
    static ARENA: RefCell<Arena> = RefCell::new(Arena::with_capacity(ARENA_CAPACITY));
  }

  pub fn parse_global(source: &str) -> bool {
    let parsed = parsol::parse_source_unit(source);
    let ok = parsed.is_ok();
    drop(black_box(parsed));
    ok
  }

  pub fn check_global(source: &str) -> Result<Counts, String> {
    let unit = parsol::parse_source_unit(source).map_err(|err| format!("{err:?}"))?;
    let members = unit
      .items()
      .iter()
      .map(|item| match item {
        SourceUnitItem::Contract(contract) => contract.items().len(),
        _ => 0,
      })
      .sum();
    Ok(Counts {
      items: unit.items().len(),
      members: Some(members),
    })
  }

  pub fn parse_arena(source: &str) -> bool {
    ARENA.with(|cell| {
      let mut arena = cell.borrow_mut();
      arena.reset();
      let lent = &*arena;
      let (parsed, parts) = parsol::parse_source_unit_fatal_in(source, lent);
      let ok = parsed.is_ok();
      drop(black_box((parsed, parts)));
      ok
    })
  }

  pub fn check_arena(source: &str) -> Result<Counts, String> {
    ARENA.with(|cell| {
      let mut arena = cell.borrow_mut();
      arena.reset();
      let lent = &*arena;
      let (parsed, _parts) = parsol::parse_source_unit_fatal_in(source, lent);
      let unit = parsed.map_err(|err| format!("{err:?}"))?;
      let members = unit
        .items()
        .iter()
        .map(|item| match item {
          SourceUnitItem::Contract(contract) => contract.items().len(),
          _ => 0,
        })
        .sum();
      Ok(Counts {
        items: unit.items().len(),
        members: Some(members),
      })
    })
  }
}

mod soler_lex {
  use lexsol::{
    sol::syntactic::Lexer,
    tk::{Tokens, lexer::Lexed},
  };

  use super::{Counts, black_box};

  pub fn lex(source: &str) -> bool {
    let mut tokens = Tokens::<Lexer<str>>::new(source);
    let mut count = 0usize;
    for item in &mut tokens {
      match item.into_data() {
        Lexed::Token(tok) => {
          black_box(tok);
          count += 1;
        }
        Lexed::Error(_) => return false,
      }
    }
    black_box(count);
    tokens.halt().is_none()
  }

  pub fn check(source: &str) -> Result<Counts, String> {
    let mut tokens = Tokens::<Lexer<str>>::new(source);
    let mut count = 0usize;
    for item in &mut tokens {
      match item.into_data() {
        Lexed::Token(_) => count += 1,
        Lexed::Error(err) => return Err(format!("{err:?}")),
      }
    }
    if let Some(halt) = tokens.halt() {
      return Err(format!("halted: {halt:?}"));
    }
    Ok(Counts {
      items: count,
      members: None,
    })
  }
}

mod soler_yul {
  use super::{ARENA_CAPACITY, Arena, Counts, RefCell, black_box};

  thread_local! {
    static ARENA: RefCell<Arena> = RefCell::new(Arena::with_capacity(ARENA_CAPACITY));
  }

  pub fn parse_global(source: &str) -> bool {
    let parsed = paryul::parse_block(source);
    let ok = parsed.is_ok();
    drop(black_box(parsed));
    ok
  }

  pub fn check_global(source: &str) -> Result<Counts, String> {
    let block = paryul::parse_block(source).map_err(|err| format!("{err:?}"))?;
    Ok(Counts {
      items: block.statements().len(),
      members: None,
    })
  }

  pub fn parse_arena(source: &str) -> bool {
    ARENA.with(|cell| {
      let mut arena = cell.borrow_mut();
      arena.reset();
      let lent = &*arena;
      let (parsed, parts) = paryul::parse_block_fatal_in(source, lent);
      let ok = parsed.is_ok();
      drop(black_box((parsed, parts)));
      ok
    })
  }

  pub fn check_arena(source: &str) -> Result<Counts, String> {
    ARENA.with(|cell| {
      let mut arena = cell.borrow_mut();
      arena.reset();
      let lent = &*arena;
      let (parsed, _parts) = paryul::parse_block_fatal_in(source, lent);
      let block = parsed.map_err(|err| format!("{err:?}"))?;
      Ok(Counts {
        items: block.statements().len(),
        members: None,
      })
    })
  }
}

// ── solar adapters (0.3.1) ──────────────────────────────────────────────────────────────────────

mod solar_cmp {
  use solar_ast::{Arena as SolarArena, ItemKind};
  use solar_interface::{ColorChoice, Session};
  use solar_parse::{Lexer as SolarLexer, Parser as SolarParser};

  use super::{Counts, black_box};

  thread_local! {
    static SESSION: Session = Session::builder()
      .with_silent_emitter(None)
      .single_threaded()
      .build();
  }

  pub fn parse_sol(source: &str) -> bool {
    SESSION.with(|sess| {
      sess.enter_sequential(|| {
        let arena = SolarArena::new();
        let ok = {
          let mut parser = SolarParser::from_lexer(&arena, SolarLexer::new(sess, source));
          match parser.parse_file() {
            Ok(unit) => {
              let valid = sess.dcx.has_errors().is_ok();
              black_box(unit);
              valid
            }
            Err(err) => {
              err.cancel();
              false
            }
          }
        };
        drop(black_box(arena));
        ok
      })
    })
  }

  pub fn check_sol(source: &str) -> Result<Counts, String> {
    let sess = Session::builder()
      .with_buffer_emitter(ColorChoice::Never)
      .single_threaded()
      .build();
    let counts = sess.enter_sequential(|| {
      let arena = SolarArena::new();
      let mut parser = SolarParser::from_lexer(&arena, SolarLexer::new(&sess, source));
      let unit = match parser.parse_file() {
        Ok(unit) => unit,
        Err(err) => {
          let msg = err
            .cancel_into_message()
            .unwrap_or_else(|| "solar parse error".to_owned());
          return Err(msg);
        }
      };
      if sess.dcx.has_errors().is_err() {
        let msg = sess.emitted_diagnostics().map_or_else(
          || "solar emitted diagnostics".to_owned(),
          |diag| diag.to_string(),
        );
        return Err(msg);
      }
      let members = unit
        .items
        .iter()
        .map(|item| match &item.kind {
          ItemKind::Contract(contract) => contract.body.len(),
          _ => 0,
        })
        .sum();
      Ok(Counts {
        items: unit.items.len(),
        members: Some(members),
      })
    })?;
    // Warm up the thread-local silent session only after the fixture is known to be accepted.
    let _ = parse_sol(source);
    Ok(counts)
  }

  pub fn lex_sol(source: &str) -> bool {
    SESSION.with(|sess| {
      sess.enter_sequential(|| {
        let tokens = SolarLexer::new(sess, source).into_tokens();
        let ok = sess.dcx.has_errors().is_ok();
        drop(black_box(tokens));
        ok
      })
    })
  }

  pub fn check_lex_sol(source: &str) -> Result<Counts, String> {
    let sess = Session::builder()
      .with_buffer_emitter(ColorChoice::Never)
      .single_threaded()
      .build();
    let counts = sess.enter_sequential(|| {
      let tokens = SolarLexer::new(&sess, source).into_tokens();
      if sess.dcx.has_errors().is_err() {
        let msg = sess.emitted_diagnostics().map_or_else(
          || "solar lexer emitted diagnostics".to_owned(),
          |diag| diag.to_string(),
        );
        return Err(msg);
      }
      Ok(Counts {
        items: tokens.len(),
        members: None,
      })
    })?;
    let _ = lex_sol(source);
    Ok(counts)
  }

  pub fn parse_yul(source: &str) -> bool {
    SESSION.with(|sess| {
      sess.enter_sequential(|| {
        let arena = SolarArena::new();
        let ok = {
          let mut parser = SolarParser::from_lexer(&arena, SolarLexer::new(sess, source));
          match parser.parse_yul_file_object() {
            Ok(obj) => {
              let valid = sess.dcx.has_errors().is_ok();
              black_box(obj);
              valid
            }
            Err(err) => {
              err.cancel();
              false
            }
          }
        };
        drop(black_box(arena));
        ok
      })
    })
  }

  pub fn check_yul(source: &str) -> Result<Counts, String> {
    let sess = Session::builder()
      .with_buffer_emitter(ColorChoice::Never)
      .single_threaded()
      .build();
    let counts = sess.enter_sequential(|| {
      let arena = SolarArena::new();
      let mut parser = SolarParser::from_lexer(&arena, SolarLexer::new(&sess, source));
      let obj = match parser.parse_yul_file_object() {
        Ok(obj) => obj,
        Err(err) => {
          let msg = err
            .cancel_into_message()
            .unwrap_or_else(|| "solar Yul parse error".to_owned());
          return Err(msg);
        }
      };
      if sess.dcx.has_errors().is_err() {
        let msg = sess.emitted_diagnostics().map_or_else(
          || "solar Yul emitted diagnostics".to_owned(),
          |diag| diag.to_string(),
        );
        return Err(msg);
      }
      Ok(Counts {
        items: obj.code.code.stmts.len(),
        members: None,
      })
    })?;
    let _ = parse_yul(source);
    Ok(counts)
  }
}

// ── solang-parser adapters (0.3.5) ──────────────────────────────────────────────────────────────

mod solang_cmp {
  use solang_parser::{lexer::Lexer as SolangLexer, pt::SourceUnitPart};

  use super::{Counts, black_box};

  pub fn parse_sol(source: &str) -> bool {
    let parsed = solang_parser::parse(source, 0);
    let ok = parsed.is_ok();
    drop(black_box(parsed));
    ok
  }

  pub fn check_sol(source: &str) -> Result<Counts, String> {
    let (unit, _comments) =
      solang_parser::parse(source, 0).map_err(|errs| format!("{:?}", errs.first()))?;
    let members = unit
      .0
      .iter()
      .map(|part| match part {
        SourceUnitPart::ContractDefinition(contract) => contract.parts.len(),
        _ => 0,
      })
      .sum();
    Ok(Counts {
      items: unit.0.len(),
      members: Some(members),
    })
  }

  pub fn lex_sol(source: &str) -> bool {
    let mut comments = Vec::new();
    let mut errors = Vec::new();
    let mut count = 0usize;
    for tok in SolangLexer::new(source, 0, &mut comments, &mut errors) {
      black_box(tok);
      count += 1;
    }
    let ok = errors.is_empty();
    drop(black_box((count, comments, errors)));
    ok
  }

  pub fn check_lex_sol(source: &str) -> Result<Counts, String> {
    let mut comments = Vec::new();
    let mut errors = Vec::new();
    let count = SolangLexer::new(source, 0, &mut comments, &mut errors).count();
    if let Some(first) = errors.first() {
      return Err(format!("{first}"));
    }
    Ok(Counts {
      items: count,
      members: None,
    })
  }

  pub fn parse_yul(_source: &str) -> bool {
    false
  }

  pub fn check_yul(_source: &str) -> Result<Counts, String> {
    Err("solang-parser exposes no standalone Yul parser entry point".to_owned())
  }
}

// ── Classes ─────────────────────────────────────────────────────────────────────────────────────

pub const SOLIDITY_PARSE_SUBJECTS: &[Subject] = &[
  Subject {
    name: "soler",
    parse: soler_sol::parse_global,
    check: soler_sol::check_global,
  },
  Subject {
    name: "soler-arena",
    parse: soler_sol::parse_arena,
    check: soler_sol::check_arena,
  },
  Subject {
    name: "solar",
    parse: solar_cmp::parse_sol,
    check: solar_cmp::check_sol,
  },
  Subject {
    name: "solang-parser",
    parse: solang_cmp::parse_sol,
    check: solang_cmp::check_sol,
  },
];

pub const SOLIDITY_LEX_SUBJECTS: &[Subject] = &[
  Subject {
    name: "soler-lex",
    parse: soler_lex::lex,
    check: soler_lex::check,
  },
  Subject {
    name: "solar-lex",
    parse: solar_cmp::lex_sol,
    check: solar_cmp::check_lex_sol,
  },
  Subject {
    name: "solang-lex",
    parse: solang_cmp::lex_sol,
    check: solang_cmp::check_lex_sol,
  },
];

pub const YUL_PARSE_SUBJECTS: &[Subject] = &[
  Subject {
    name: "soler-yul",
    parse: soler_yul::parse_global,
    check: soler_yul::check_global,
  },
  Subject {
    name: "soler-yul-arena",
    parse: soler_yul::parse_arena,
    check: soler_yul::check_arena,
  },
  Subject {
    name: "solar-yul",
    parse: solar_cmp::parse_yul,
    check: solar_cmp::check_yul,
  },
  Subject {
    name: "solang-yul",
    parse: solang_cmp::parse_yul,
    check: solang_cmp::check_yul,
  },
];

/// Every comparison class evaluated by `comparative_count` and `comparative_memory`.
pub const CLASSES: &[Class] = &[
  Class {
    name: "solidity_parse",
    texts: SOLIDITY_TEXTS,
    subjects: SOLIDITY_PARSE_SUBJECTS,
  },
  Class {
    name: "solidity_lex",
    texts: SOLIDITY_TEXTS,
    subjects: SOLIDITY_LEX_SUBJECTS,
  },
  Class {
    name: "yul_parse",
    texts: YUL_TEXTS,
    subjects: YUL_PARSE_SUBJECTS,
  },
];

/// Stable row identifier: `<parser>@<text>`.
pub fn row_name(subject: &Subject, text: &Text) -> String {
  format!("{}@{}", subject.name, text.name)
}

/// Iterates every `(class, subject, text)` in stable table order.
pub fn rows() -> impl Iterator<Item = (&'static Class, &'static Subject, &'static Text)> {
  CLASSES.iter().flat_map(|class| {
    class.texts.iter().flat_map(move |text| {
      class
        .subjects
        .iter()
        .map(move |subject| (class, subject, text))
    })
  })
}
