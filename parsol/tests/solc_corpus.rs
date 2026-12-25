#![cfg(all(feature = "std", not(miri)))]

use std::{
  env,
  ffi::OsStr,
  fs,
  path::{Component, Path, PathBuf},
};

use lexsol::{
  EvmVersion, State,
  tk::{Failure, Fatal, Halt, Input, Limits},
};
use parsol::{
  DEFAULT_MAX_DEPTH, SolFatalContext,
  ast::{
    CallArguments, ContractItem, Expression, ForInit, SourceUnit, SourceUnitItem, Statement,
    TypeName, UsingTarget, VariableDeclarationTarget,
  },
};

const ALL_EVM_VERSIONS: [EvmVersion; 15] = [
  EvmVersion::Homestead,
  EvmVersion::TangerineWhistle,
  EvmVersion::SpuriousDragon,
  EvmVersion::Byzantium,
  EvmVersion::Constantinople,
  EvmVersion::Petersburg,
  EvmVersion::Istanbul,
  EvmVersion::Berlin,
  EvmVersion::London,
  EvmVersion::Paris,
  EvmVersion::Shanghai,
  EvmVersion::Cancun,
  EvmVersion::Prague,
  EvmVersion::Osaka,
  EvmVersion::Amsterdam,
];

/// Depth cap matching `solc`'s `RecursionGuard` limit (256), run on an explicit 16 MiB stack so
/// debug builds never overflow `cargo test`'s 2 MiB default thread stack on deep corpus files.
const CORPUS_MAX_LEVELS: usize = 256;

fn collect_sol_files(root: &Path) -> Vec<PathBuf> {
  let mut files = Vec::new();
  let mut stack = vec![root.to_path_buf()];
  while let Some(dir) = stack.pop() {
    let entries = fs::read_dir(&dir).unwrap_or_else(|e| panic!("read_dir {}: {e}", dir.display()));
    for entry in entries {
      let path = entry.expect("dir entry").path();
      if path.is_dir() {
        stack.push(path);
      } else if path.extension() == Some(OsStr::new("sol")) {
        files.push(path);
      }
    }
  }
  files.sort();
  files
}

fn is_experimental_path(path: &Path) -> bool {
  path
    .components()
    .any(|c| matches!(c, Component::Normal(s) if s == "experimental"))
}

fn has_experimental_solidity_pragma(code: &str) -> bool {
  for line in code.lines() {
    let trimmed = line.trim_start();
    if trimmed.starts_with("//") {
      continue;
    }
    let mut words = trimmed.split_whitespace();
    while let Some(w) = words.next() {
      if w == "pragma"
        && words.next() == Some("experimental")
        && words
          .next()
          .is_some_and(|next| next == "solidity" || next.starts_with("solidity;"))
      {
        return true;
      }
    }
  }
  false
}

fn parse_evm_version_name(name: &str) -> Option<usize> {
  let trimmed = name.trim();
  ALL_EVM_VERSIONS
    .iter()
    .position(|v| v.as_str().eq_ignore_ascii_case(trimmed))
}

fn parse_evm_version_directive(code: &str) -> EvmVersion {
  for line in code.lines() {
    let trimmed = line.trim();
    if let Some(rest) = trimmed.strip_prefix("// ====")
      && let Some(spec) = rest.trim().strip_prefix("EVMVersion:")
    {
      let spec = spec.trim();
      if let Some(v) = spec.strip_prefix(">=")
        && let Some(idx) = parse_evm_version_name(v)
      {
        return ALL_EVM_VERSIONS[idx];
      }
      if let Some(v) = spec.strip_prefix("<=")
        && let Some(idx) = parse_evm_version_name(v)
      {
        return ALL_EVM_VERSIONS[idx];
      }
      if let Some(v) = spec.strip_prefix('>')
        && let Some(idx) = parse_evm_version_name(v)
      {
        return ALL_EVM_VERSIONS[(idx + 1).min(ALL_EVM_VERSIONS.len() - 1)];
      }
      if let Some(v) = spec.strip_prefix('<')
        && let Some(idx) = parse_evm_version_name(v)
      {
        return ALL_EVM_VERSIONS[idx.saturating_sub(1)];
      }
      if let Some(v) = spec.strip_prefix('=')
        && let Some(idx) = parse_evm_version_name(v)
      {
        return ALL_EVM_VERSIONS[idx];
      }
      if let Some(idx) = parse_evm_version_name(spec) {
        return ALL_EVM_VERSIONS[idx];
      }
    }
  }
  EvmVersion::Osaka
}

fn split_expectations(content: &str) -> (&str, &str) {
  let mut offset = 0usize;
  for line in content.split_inclusive('\n') {
    if line.trim_end_matches(['\r', '\n']) == "// ----" {
      return (&content[..offset], &content[offset + line.len()..]);
    }
    offset += line.len();
  }
  (content, "")
}

fn split_sources(code: &str) -> Vec<&str> {
  let mut chunks = Vec::new();
  let mut offset = 0usize;
  let mut chunk_start = 0usize;
  let mut saw_marker = false;
  let mut is_external = false;

  for line in code.split_inclusive('\n') {
    let trimmed = line.trim();
    let is_src = trimmed.starts_with("==== Source:");
    let is_ext = trimmed.starts_with("==== ExternalSource:");
    if is_src || is_ext {
      if saw_marker && !is_external && offset > chunk_start {
        let slice = &code[chunk_start..offset];
        if !slice.trim().is_empty() {
          chunks.push(slice);
        }
      }
      saw_marker = true;
      is_external = is_ext;
      chunk_start = offset + line.len();
    }
    offset += line.len();
  }

  if !saw_marker {
    chunks.push(code);
  } else if !is_external && offset > chunk_start {
    let slice = &code[chunk_start..offset];
    if !slice.trim().is_empty() {
      chunks.push(slice);
    }
  }
  chunks
}

fn parse_unit_at_levels(
  src: &str,
  evm_version: EvmVersion,
  levels: usize,
) -> Result<SourceUnit<&str>, String> {
  let state = State::solidity().with_evm_version(evm_version);
  let limits = Limits::DEFAULT.with_levels(levels);
  let mut inp = Input::<SolFatalContext<'_, str>>::with(src, state, Fatal, limits);
  match parsol::source_unit(&mut inp) {
    Ok(unit) => {
      if inp.state() != &state {
        return Err(format!(
          "lexer state drifted after source unit: expected {state:?}, got {:?}",
          inp.state()
        ));
      }
      match inp.is_end() {
        Ok(true) => Ok(unit),
        Ok(false) => Err(format!(
          "trailing unconsumed input at byte {} of {}",
          inp.offset(),
          src.len()
        )),
        Err(err) => Err(format!("trailing lex error: {err:?}")),
      }
    }
    Err(err) => Err(format!("{err:?}")),
  }
}

/// Computes the exact minimum `Limits::levels` needed to parse `src` without `Halt::Depth`.
fn measure_min_descend_levels(src: &str, evm_version: EvmVersion) -> usize {
  let state = State::solidity().with_evm_version(evm_version);
  let fits = |levels: usize| -> bool {
    let mut inp = Input::<SolFatalContext<'_, str>>::with(
      src,
      state,
      Fatal,
      Limits::DEFAULT.with_levels(levels),
    );
    !matches!(
      parsol::source_unit(&mut inp),
      Err(Failure::Halt(Halt::Depth { .. }))
    )
  };
  let mut lo = 0usize;
  let mut hi = 1usize;
  while hi < CORPUS_MAX_LEVELS && !fits(hi) {
    lo = hi;
    hi = (hi * 2).min(CORPUS_MAX_LEVELS);
  }
  while lo < hi {
    let mid = lo + (hi - lo) / 2;
    if fits(mid) {
      hi = mid;
    } else {
      lo = mid + 1;
    }
  }
  lo
}

enum DepthNode<'a> {
  Stmt(&'a Statement<&'a str>),
  Expr(&'a Expression<&'a str>),
  Ty(&'a TypeName<&'a str>),
  YulStmt(&'a paryul::ast::Statement<&'a str>),
  YulExpr(&'a paryul::ast::Expression<&'a str>),
}

/// Computes iterative maximum AST nesting depth over statements, expressions, and types inside a
/// parsed [`SourceUnit`].
fn ast_depth(unit: &SourceUnit<&str>) -> usize {
  let mut stack: Vec<(usize, DepthNode<'_>)> = Vec::new();
  let push_args =
    |stack: &mut Vec<(usize, DepthNode<'_>)>, d: usize, args: &CallArguments<&str>| match args {
      CallArguments::Positional(p) => {
        for e in p.args() {
          stack.push((d, DepthNode::Expr(e)));
        }
      }
      CallArguments::Named(n) => {
        for a in n.args() {
          stack.push((d, DepthNode::Expr(a.value())));
        }
      }
      _ => {}
    };
  let push_item = |stack: &mut Vec<(usize, DepthNode<'_>)>, item: &ContractItem<&str>| match item {
    ContractItem::Using(u) => {
      if let UsingTarget::Type(ty) = u.target() {
        stack.push((1, DepthNode::Ty(ty)));
      }
    }
    ContractItem::Struct(s) => {
      for m in s.members() {
        stack.push((1, DepthNode::Ty(m.ty())));
      }
    }
    ContractItem::Event(e) => {
      for p in e.parameters() {
        stack.push((1, DepthNode::Ty(p.ty())));
      }
    }
    ContractItem::Error(e) => {
      for p in e.parameters() {
        stack.push((1, DepthNode::Ty(p.ty())));
      }
    }
    ContractItem::Modifier(m) => {
      if let Some(params) = m.parameters() {
        for p in params {
          stack.push((1, DepthNode::Ty(p.ty())));
        }
      }
      if let Some(body) = m.body() {
        for st in body.statements() {
          stack.push((2, DepthNode::Stmt(st)));
        }
      }
    }
    ContractItem::Function(f) => {
      for p in f.parameters() {
        stack.push((1, DepthNode::Ty(p.ty())));
      }
      if let Some(rets) = f.returns() {
        for p in rets {
          stack.push((1, DepthNode::Ty(p.ty())));
        }
      }
      for m in f.modifiers() {
        if let Some(args) = m.arguments() {
          push_args(stack, 1, args);
        }
      }
      if let Some(body) = f.body() {
        for st in body.statements() {
          stack.push((2, DepthNode::Stmt(st)));
        }
      }
    }
    ContractItem::StateVariable(v) => {
      stack.push((1, DepthNode::Ty(v.ty())));
      if let Some(init) = v.initializer() {
        stack.push((1, DepthNode::Expr(init)));
      }
    }
    _ => {}
  };

  for item in unit.items() {
    match item {
      SourceUnitItem::Contract(c) => {
        if let Some(layout) = c.storage_layout() {
          stack.push((1, DepthNode::Expr(layout)));
        }
        for b in c.bases() {
          if let Some(args) = b.arguments() {
            push_args(&mut stack, 1, args);
          }
        }
        for ci in c.items() {
          push_item(&mut stack, ci);
        }
      }
      SourceUnitItem::Using(u) => {
        if let UsingTarget::Type(ty) = u.target() {
          stack.push((1, DepthNode::Ty(ty)));
        }
      }
      SourceUnitItem::Struct(s) => {
        for m in s.members() {
          stack.push((1, DepthNode::Ty(m.ty())));
        }
      }
      SourceUnitItem::Event(e) => {
        for p in e.parameters() {
          stack.push((1, DepthNode::Ty(p.ty())));
        }
      }
      SourceUnitItem::Error(e) => {
        for p in e.parameters() {
          stack.push((1, DepthNode::Ty(p.ty())));
        }
      }
      SourceUnitItem::Function(f) => {
        for p in f.parameters() {
          stack.push((1, DepthNode::Ty(p.ty())));
        }
        if let Some(rets) = f.returns() {
          for p in rets {
            stack.push((1, DepthNode::Ty(p.ty())));
          }
        }
        if let Some(body) = f.body() {
          for st in body.statements() {
            stack.push((2, DepthNode::Stmt(st)));
          }
        }
      }
      SourceUnitItem::ConstantVariable(v) => {
        stack.push((1, DepthNode::Ty(v.ty())));
        if let Some(init) = v.initializer() {
          stack.push((1, DepthNode::Expr(init)));
        }
      }
      _ => {}
    }
  }

  let mut max_depth = 0usize;
  while let Some((d, node)) = stack.pop() {
    if d > max_depth {
      max_depth = d;
    }
    let next = d + 1;
    match node {
      DepthNode::Stmt(st) => match st {
        Statement::Block(b) => {
          for s in b.statements() {
            stack.push((next, DepthNode::Stmt(s)));
          }
        }
        Statement::If(s) => {
          stack.push((next, DepthNode::Expr(s.condition())));
          stack.push((next, DepthNode::Stmt(s.then_branch())));
          if let Some(els) = s.else_branch() {
            stack.push((next, DepthNode::Stmt(els)));
          }
        }
        Statement::While(s) => {
          stack.push((next, DepthNode::Expr(s.condition())));
          stack.push((next, DepthNode::Stmt(s.body())));
        }
        Statement::DoWhile(s) => {
          stack.push((next, DepthNode::Expr(s.condition())));
          stack.push((next, DepthNode::Stmt(s.body())));
        }
        Statement::For(s) => {
          if let Some(init) = s.init() {
            match init {
              ForInit::VariableDeclaration(v) => {
                match v.target() {
                  VariableDeclarationTarget::Single(d) => stack.push((next, DepthNode::Ty(d.ty()))),
                  VariableDeclarationTarget::Tuple(t) => {
                    for slot in t.declarations().iter().flatten() {
                      stack.push((next, DepthNode::Ty(slot.ty())));
                    }
                  }
                  _ => {}
                }
                if let Some(e) = v.initializer() {
                  stack.push((next, DepthNode::Expr(e)));
                }
              }
              ForInit::Expression(e) => stack.push((next, DepthNode::Expr(e))),
              _ => {}
            }
          }
          if let Some(c) = s.condition() {
            stack.push((next, DepthNode::Expr(c)));
          }
          if let Some(p) = s.post() {
            stack.push((next, DepthNode::Expr(p)));
          }
          stack.push((next, DepthNode::Stmt(s.body())));
        }
        Statement::Try(s) => {
          stack.push((next, DepthNode::Expr(s.expression())));
          for st in s.body().statements() {
            stack.push((next, DepthNode::Stmt(st)));
          }
          for c in s.catches() {
            for st in c.body().statements() {
              stack.push((next, DepthNode::Stmt(st)));
            }
          }
        }
        Statement::VariableDeclaration(v) => {
          match v.target() {
            VariableDeclarationTarget::Single(d) => stack.push((next, DepthNode::Ty(d.ty()))),
            VariableDeclarationTarget::Tuple(t) => {
              for slot in t.declarations().iter().flatten() {
                stack.push((next, DepthNode::Ty(slot.ty())));
              }
            }
            _ => {}
          }
          if let Some(init) = v.initializer() {
            stack.push((next, DepthNode::Expr(init)));
          }
        }
        Statement::Expression(e) => stack.push((next, DepthNode::Expr(e.expression()))),
        Statement::Return(r) => {
          if let Some(v) = r.value() {
            stack.push((next, DepthNode::Expr(v)));
          }
        }
        Statement::Emit(e) => push_args(&mut stack, next, e.arguments()),
        Statement::Revert(r) => push_args(&mut stack, next, r.arguments()),
        Statement::InlineAssembly(a) => {
          for ys in a.body().statements() {
            stack.push((next, DepthNode::YulStmt(ys)));
          }
        }
        _ => {}
      },
      DepthNode::YulStmt(ys) => match ys {
        paryul::ast::Statement::Block(b) => {
          for s in b.statements() {
            stack.push((next, DepthNode::YulStmt(s)));
          }
        }
        paryul::ast::Statement::If(s) => {
          stack.push((next, DepthNode::YulExpr(s.condition())));
          for st in s.block().statements() {
            stack.push((next, DepthNode::YulStmt(st)));
          }
        }
        paryul::ast::Statement::For(s) => {
          stack.push((next, DepthNode::YulExpr(s.condition())));
          for st in s.init().statements() {
            stack.push((next, DepthNode::YulStmt(st)));
          }
          for st in s.post().statements() {
            stack.push((next, DepthNode::YulStmt(st)));
          }
          for st in s.block().statements() {
            stack.push((next, DepthNode::YulStmt(st)));
          }
        }
        paryul::ast::Statement::Switch(s) => {
          stack.push((next, DepthNode::YulExpr(s.expression())));
          for c in s.cases() {
            for st in c.block().statements() {
              stack.push((next, DepthNode::YulStmt(st)));
            }
          }
          if let Some(def) = s.default_case() {
            for st in def.block().statements() {
              stack.push((next, DepthNode::YulStmt(st)));
            }
          }
        }
        paryul::ast::Statement::FunctionDefinition(f) => {
          for st in f.block().statements() {
            stack.push((next, DepthNode::YulStmt(st)));
          }
        }
        paryul::ast::Statement::FunctionCall(c) => {
          for arg in c.arguments() {
            stack.push((next, DepthNode::YulExpr(arg)));
          }
        }
        paryul::ast::Statement::VariableDeclaration(v) => match v {
          paryul::ast::VariableDeclaration::Single(s) => {
            if let Some(val) = s.value() {
              stack.push((next, DepthNode::YulExpr(val)));
            }
          }
          paryul::ast::VariableDeclaration::Multiple(m) => {
            if let Some(call) = m.value() {
              for arg in call.arguments() {
                stack.push((next, DepthNode::YulExpr(arg)));
              }
            }
          }
          _ => {}
        },
        paryul::ast::Statement::Assignment(a) => match a {
          paryul::ast::Assignment::Single(s) => {
            if let Some(val) = s.value() {
              stack.push((next, DepthNode::YulExpr(val)));
            }
          }
          paryul::ast::Assignment::Multiple(m) => {
            if let Some(call) = m.value() {
              for arg in call.arguments() {
                stack.push((next, DepthNode::YulExpr(arg)));
              }
            }
          }
          _ => {}
        },
        _ => {}
      },
      DepthNode::YulExpr(ye) => {
        if let paryul::ast::Expression::FunctionCall(c) = ye {
          for arg in c.arguments() {
            stack.push((next, DepthNode::YulExpr(arg)));
          }
        }
      }
      DepthNode::Expr(e) => match e {
        Expression::Unary(u) => stack.push((next, DepthNode::Expr(u.operand()))),
        Expression::Postfix(p) => stack.push((next, DepthNode::Expr(p.operand()))),
        Expression::Binary(b) => {
          stack.push((next, DepthNode::Expr(b.lhs())));
          stack.push((next, DepthNode::Expr(b.rhs())));
        }
        Expression::Assign(a) => {
          stack.push((next, DepthNode::Expr(a.lhs())));
          stack.push((next, DepthNode::Expr(a.rhs())));
        }
        Expression::Conditional(c) => {
          stack.push((next, DepthNode::Expr(c.condition())));
          stack.push((next, DepthNode::Expr(c.then_branch())));
          stack.push((next, DepthNode::Expr(c.else_branch())));
        }
        Expression::Call(c) => {
          stack.push((next, DepthNode::Expr(c.callee())));
          push_args(&mut stack, next, c.arguments());
        }
        Expression::CallOptions(o) => {
          stack.push((next, DepthNode::Expr(o.callee())));
          for opt in o.options() {
            stack.push((next, DepthNode::Expr(opt.value())));
          }
        }
        Expression::MemberAccess(m) => stack.push((next, DepthNode::Expr(m.object()))),
        Expression::IndexAccess(ia) => {
          stack.push((next, DepthNode::Expr(ia.base())));
          if let Some(idx) = ia.index() {
            stack.push((next, DepthNode::Expr(idx)));
          }
        }
        Expression::IndexRangeAccess(r) => {
          stack.push((next, DepthNode::Expr(r.base())));
          if let Some(s) = r.start() {
            stack.push((next, DepthNode::Expr(s)));
          }
          if let Some(end) = r.end() {
            stack.push((next, DepthNode::Expr(end)));
          }
        }
        Expression::New(n) => stack.push((next, DepthNode::Ty(n.ty()))),
        Expression::Tuple(t) => {
          for slot in t.elements().iter().flatten() {
            stack.push((next, DepthNode::Expr(slot)));
          }
        }
        Expression::InlineArray(a) => {
          for elem in a.elements() {
            stack.push((next, DepthNode::Expr(elem)));
          }
        }
        _ => {}
      },
      DepthNode::Ty(ty) => match ty {
        TypeName::Array(a) => {
          stack.push((next, DepthNode::Ty(a.base())));
          if let Some(l) = a.length() {
            stack.push((next, DepthNode::Expr(l)));
          }
        }
        TypeName::Mapping(m) => {
          stack.push((next, DepthNode::Ty(m.key_type())));
          stack.push((next, DepthNode::Ty(m.value_type())));
        }
        TypeName::Function(f) => {
          for p in f.parameters() {
            stack.push((next, DepthNode::Ty(p.ty())));
          }
          if let Some(rets) = f.returns() {
            for p in rets {
              stack.push((next, DepthNode::Ty(p.ty())));
            }
          }
        }
        _ => {}
      },
    }
  }
  max_depth
}

#[test]
fn corpus_helpers_work_offline() {
  assert_eq!(parse_evm_version_directive(""), EvmVersion::Osaka);
  assert_eq!(
    parse_evm_version_directive("// ==== EVMVersion: <cancun\ncontract C {}"),
    EvmVersion::Shanghai
  );
  assert_eq!(
    parse_evm_version_directive("// ==== EVMVersion: >=amsterdam\ncontract C {}"),
    EvmVersion::Amsterdam
  );
  assert_eq!(
    parse_evm_version_directive("// ==== EVMVersion: =london\ncontract C {}"),
    EvmVersion::London
  );
  assert!(has_experimental_solidity_pragma(
    "pragma experimental solidity;\n"
  ));
  assert!(!has_experimental_solidity_pragma(
    "pragma experimental ABIEncoderV2;\n"
  ));

  let sample = concat!(
    "==== Source: a.sol ====\n",
    "pragma solidity ^0.8.28;\n",
    "contract C {\n",
    "  function g(uint x) public pure returns (uint) { return x + 1; }\n",
    "}\n",
    "// ----\n",
    "// Warning 2018: ...\n",
  );
  let (code, expect) = split_expectations(sample);
  assert!(!expect.contains("ParserError"));
  let chunks = split_sources(code);
  assert_eq!(chunks.len(), 1);
  let unit = parse_unit_at_levels(chunks[0], EvmVersion::Osaka, CORPUS_MAX_LEVELS)
    .expect("sample source unit parses");
  assert!(ast_depth(&unit) >= 3);
  assert!(measure_min_descend_levels(chunks[0], EvmVersion::Osaka) >= 2);
}

#[test]
fn solc_v0_8_39_whole_file_corpus() {
  std::thread::Builder::new()
    .name("solc-corpus-16mib".into())
    .stack_size(16 * 1024 * 1024)
    .spawn(run_solc_v0_8_39_whole_file_corpus)
    .expect("spawn 16 MiB corpus thread")
    .join()
    .expect("solc v0.8.39 whole-file corpus");
}

fn run_solc_v0_8_39_whole_file_corpus() {
  let required = env::var("SOLC_CORPUS_REQUIRED").is_ok_and(|v| !v.is_empty() && v != "0");
  let root_str = match env::var("SOLC_SYNTAX_TESTS_DIR") {
    Ok(v) if !v.is_empty() => v,
    _ => {
      assert!(
        !required,
        "SOLC_CORPUS_REQUIRED is set but SOLC_SYNTAX_TESTS_DIR is missing"
      );
      return;
    }
  };
  let root = PathBuf::from(root_str);
  assert!(
    root.is_dir(),
    "SOLC_SYNTAX_TESTS_DIR does not exist: {}",
    root.display()
  );

  let files = collect_sol_files(&root);
  let mut skipped_experimental = 0usize;
  let mut skipped_non_utf8 = 0usize;
  let mut accepted_files = 0usize;
  let mut accepted_chunks = 0usize;
  let mut refused_files = 0usize;
  let mut accept_failures = Vec::new();
  let mut refuse_failures = Vec::new();

  let mut deepest_levels_path = String::new();
  let mut deepest_levels = 0usize;
  let mut deepest_ast_path = String::new();
  let mut deepest_ast = 0usize;
  let mut exceeded_default_depth = 0usize;

  for path in &files {
    if is_experimental_path(path) {
      skipped_experimental += 1;
      continue;
    }
    let Ok(content) = fs::read_to_string(path) else {
      skipped_non_utf8 += 1;
      continue;
    };
    let (code, expect) = split_expectations(&content);
    if has_experimental_solidity_pragma(code) {
      skipped_experimental += 1;
      continue;
    }

    let evm_version = parse_evm_version_directive(code);
    let chunks = split_sources(code);
    let rel = path.strip_prefix(&root).unwrap_or(path);

    if expect.contains("ParserError") {
      refused_files += 1;
      let any_rejected = chunks
        .iter()
        .any(|chunk| parse_unit_at_levels(chunk, evm_version, CORPUS_MAX_LEVELS).is_err());
      if !any_rejected {
        let first_err = expect
          .lines()
          .find(|l| l.contains("ParserError"))
          .unwrap_or("")
          .trim()
          .to_string();
        refuse_failures.push((rel.display().to_string(), evm_version, first_err));
      }
    } else {
      accepted_files += 1;
      for chunk in chunks {
        accepted_chunks += 1;
        match parse_unit_at_levels(chunk, evm_version, CORPUS_MAX_LEVELS) {
          Ok(unit) => {
            let d = ast_depth(&unit);
            if d > deepest_ast {
              deepest_ast = d;
              deepest_ast_path = format!("syntaxTests/{}", rel.display());
            }
            if d + 4 > deepest_levels || d >= DEFAULT_MAX_DEPTH {
              let levels = measure_min_descend_levels(chunk, evm_version);
              if levels > DEFAULT_MAX_DEPTH {
                exceeded_default_depth += 1;
              }
              if levels > deepest_levels {
                deepest_levels = levels;
                deepest_levels_path = format!("syntaxTests/{}", rel.display());
              }
            }
          }
          Err(err) => {
            accept_failures.push((rel.display().to_string(), evm_version, err));
          }
        }
      }
    }
  }

  let mut semantic_files = 0usize;
  let mut semantic_chunks = 0usize;
  let mut semantic_failures = Vec::new();
  if let Ok(sem_str) = env::var("SOLC_SEMANTIC_TESTS_DIR")
    && !sem_str.is_empty()
  {
    let sem_root = PathBuf::from(sem_str);
    assert!(
      sem_root.is_dir(),
      "SOLC_SEMANTIC_TESTS_DIR does not exist: {}",
      sem_root.display()
    );
    for path in collect_sol_files(&sem_root) {
      if is_experimental_path(&path) {
        continue;
      }
      let Ok(content) = fs::read_to_string(&path) else {
        continue;
      };
      let (code, expect) = split_expectations(&content);
      if has_experimental_solidity_pragma(code) || expect.contains("ParserError") {
        continue;
      }
      semantic_files += 1;
      let evm_version = parse_evm_version_directive(code);
      let rel = path.strip_prefix(&sem_root).unwrap_or(&path);
      for chunk in split_sources(code) {
        semantic_chunks += 1;
        match parse_unit_at_levels(chunk, evm_version, CORPUS_MAX_LEVELS) {
          Ok(unit) => {
            let d = ast_depth(&unit);
            if d > deepest_ast {
              deepest_ast = d;
              deepest_ast_path = format!("semanticTests/{}", rel.display());
            }
            if d + 4 > deepest_levels || d >= DEFAULT_MAX_DEPTH {
              let levels = measure_min_descend_levels(chunk, evm_version);
              if levels > DEFAULT_MAX_DEPTH {
                exceeded_default_depth += 1;
              }
              if levels > deepest_levels {
                deepest_levels = levels;
                deepest_levels_path = format!("semanticTests/{}", rel.display());
              }
            }
          }
          Err(err) => {
            semantic_failures.push((rel.display().to_string(), evm_version, err));
          }
        }
      }
    }
  }

  eprintln!(
    "solc v0.8.39 whole-file corpus summary:\n\
     - syntaxTests: total_sol={}, accepted_files={}, accepted_chunks={}, refused_files={}, \
       skipped_experimental={}, skipped_non_utf8={}\n\
     - syntaxTests diffs: accept_failures={}, refuse_failures={}\n\
     - semanticTests: files={}, chunks={}, failures={}\n\
     - deepest descend_levels met: {} (levels={}, exceeded_DEFAULT_MAX_DEPTH({DEFAULT_MAX_DEPTH})={})\n\
     - deepest ast_depth met: {} (ast_depth={})",
    files.len(),
    accepted_files,
    accepted_chunks,
    refused_files,
    skipped_experimental,
    skipped_non_utf8,
    accept_failures.len(),
    refuse_failures.len(),
    semantic_files,
    semantic_chunks,
    semantic_failures.len(),
    deepest_levels_path,
    deepest_levels,
    exceeded_default_depth,
    deepest_ast_path,
    deepest_ast,
  );

  for (idx, (rel, ver, err)) in accept_failures.iter().take(60).enumerate() {
    eprintln!("ACCEPT DIFF #{}: {} (evm={}): {}", idx + 1, rel, ver, err);
  }
  for (idx, (rel, ver, expected)) in refuse_failures.iter().take(60).enumerate() {
    eprintln!(
      "REFUSE DIFF #{}: {} (evm={}): parsol accepted, solc expected: {}",
      idx + 1,
      rel,
      ver,
      expected
    );
  }
  for (idx, (rel, ver, err)) in semantic_failures.iter().take(40).enumerate() {
    eprintln!("SEMANTIC DIFF #{}: {} (evm={}): {}", idx + 1, rel, ver, err);
  }

  assert!(
    accepted_files >= 2_500,
    "expected >= 2500 parser-accepted syntaxTests files, got {accepted_files}"
  );
  assert!(
    refused_files >= 300,
    "expected >= 300 ParserError-refused syntaxTests files, got {refused_files}"
  );
  assert!(
    accept_failures.is_empty() && refuse_failures.is_empty() && semantic_failures.is_empty(),
    "solc v0.8.39 corpus diffs: {} accept failures, {} refuse failures, {} semantic failures",
    accept_failures.len(),
    refuse_failures.len(),
    semantic_failures.len(),
  );
}
