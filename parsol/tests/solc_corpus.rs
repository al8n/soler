#![cfg(all(feature = "std", not(miri)))]

use std::{
  env,
  ffi::OsStr,
  fs,
  path::{Component, Path, PathBuf},
};

use lexsol::{
  EvmVersion, State,
  sol::syntactic::{Lexer as SolLexer, TokenKind as SolKind},
  tk::{Fatal, Input, Limits, Tokens},
};
use parsol::SolFatalContext;
use tokora::{SimpleSpan, lexer::Lexed};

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

  for line in code.split_inclusive('\n') {
    let trimmed = line.trim();
    if trimmed.starts_with("==== Source:") || trimmed.starts_with("==== ExternalSource:") {
      if saw_marker && offset > chunk_start {
        let slice = &code[chunk_start..offset];
        if !slice.trim().is_empty() {
          chunks.push(slice);
        }
      }
      saw_marker = true;
      chunk_start = offset + line.len();
    }
    offset += line.len();
  }

  if !saw_marker {
    chunks.push(code);
  } else if offset > chunk_start {
    let slice = &code[chunk_start..offset];
    if !slice.trim().is_empty() {
      chunks.push(slice);
    }
  }
  chunks
}

struct ExtractedBody {
  span: SimpleSpan,
  is_modifier: bool,
}

/// Extracts function, constructor, fallback, receive, and modifier `{ ... }` bodies from a
/// Solidity source chunk using `lexsol`'s syntactic Solidity lexer.
fn extract_bodies(src: &str) -> Vec<ExtractedBody> {
  let mut toks = Vec::new();
  for item in Tokens::<SolLexer<str>>::new(src) {
    if let Lexed::Token(tok) = item.data() {
      toks.push((tok.kind(), item.span()));
    }
  }

  let mut bodies = Vec::new();
  let mut i = 0usize;
  let mut brace_depth = 0usize;

  while i < toks.len() {
    match toks[i].0 {
      SolKind::LBrace => {
        brace_depth += 1;
        i += 1;
      }
      SolKind::RBrace => {
        brace_depth = brace_depth.saturating_sub(1);
        i += 1;
      }
      kind @ (SolKind::Function
      | SolKind::Constructor
      | SolKind::Fallback
      | SolKind::Receive
      | SolKind::Modifier)
        if brace_depth <= 1 =>
      {
        let is_modifier = kind == SolKind::Modifier;
        let mut j = i + 1;
        let mut paren_depth = 0usize;
        let mut bracket_depth = 0usize;
        let mut body_start_idx = None;

        while j < toks.len() {
          match toks[j].0 {
            SolKind::LParen => paren_depth += 1,
            SolKind::RParen => {
              if paren_depth == 0 {
                break;
              }
              paren_depth -= 1;
            }
            SolKind::LBracket => bracket_depth += 1,
            SolKind::RBracket => {
              if bracket_depth == 0 {
                break;
              }
              bracket_depth -= 1;
            }
            SolKind::LBrace if paren_depth == 0 && bracket_depth == 0 => {
              body_start_idx = Some(j);
              break;
            }
            SolKind::Semicolon
            | SolKind::Assign
            | SolKind::FatArrow
            | SolKind::Comma
            | SolKind::RBrace
              if paren_depth == 0 && bracket_depth == 0 =>
            {
              break;
            }
            _ => {}
          }
          j += 1;
        }

        if let Some(open_idx) = body_start_idx {
          let mut k = open_idx + 1;
          let mut local_depth = 1usize;
          while k < toks.len() && local_depth > 0 {
            match toks[k].0 {
              SolKind::LBrace => local_depth += 1,
              SolKind::RBrace => local_depth -= 1,
              _ => {}
            }
            k += 1;
          }
          if local_depth == 0 {
            let close_idx = k - 1;
            let span = SimpleSpan::new(toks[open_idx].1.start(), toks[close_idx].1.end());
            bodies.push(ExtractedBody { span, is_modifier });
            i = close_idx + 1;
            continue;
          }
        }
        i += 1;
      }
      _ => {
        i += 1;
      }
    }
  }

  bodies
}

fn parse_body(src: &str, is_modifier: bool, evm_version: EvmVersion) -> Result<(), String> {
  let state = State::solidity().with_evm_version(evm_version);
  let mut inp = Input::<SolFatalContext<'_, str>>::with(src, state, Fatal, Limits::DEFAULT);
  let res = if is_modifier {
    parsol::modifier_block(&mut inp)
  } else {
    parsol::block(&mut inp)
  };
  match res {
    Ok(_) => {
      if inp.state() != &state {
        return Err(format!(
          "lexer state drifted after block: expected {state:?}, got {:?}",
          inp.state()
        ));
      }
      match inp.is_end() {
        Ok(true) => Ok(()),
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
    "contract C {\n",
    "  function() external f;\n",
    "  modifier m { _; }\n",
    "  function g(uint x) public m returns (uint) { return x + 1; }\n",
    "  constructor() { assembly { function yul_f() {} } }\n",
    "}\n",
    "// ----\n",
    "// Warning 2018: ...\n",
  );
  let (code, expect) = split_expectations(sample);
  assert!(!expect.contains("ParserError"));
  let bodies = extract_bodies(code);
  assert_eq!(bodies.len(), 3);
  assert!(bodies[0].is_modifier);
  assert!(!bodies[1].is_modifier);
  assert!(!bodies[2].is_modifier);
  for b in bodies {
    let slice = &code[b.span.start()..b.span.end()];
    parse_body(slice, b.is_modifier, EvmVersion::Osaka).expect("sample body parses");
  }
}

#[test]
fn solc_v0_8_39_syntax_tests_function_and_modifier_bodies() {
  let Ok(root_str) = env::var("SOLC_SYNTAX_TESTS_DIR") else {
    return;
  };
  let root = PathBuf::from(root_str);
  assert!(
    root.is_dir(),
    "SOLC_SYNTAX_TESTS_DIR does not exist: {}",
    root.display()
  );

  let files = collect_sol_files(&root);
  let mut files_scanned = 0usize;
  let mut skipped_experimental = 0usize;
  let mut skipped_non_utf8 = 0usize;
  let mut skipped_parser_error_files = 0usize;
  let mut bodies_checked = 0usize;
  let mut failures = Vec::new();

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
    files_scanned += 1;

    if expect.contains("ParserError") {
      skipped_parser_error_files += 1;
      continue;
    }

    let evm_version = parse_evm_version_directive(code);
    for chunk in split_sources(code) {
      for body in extract_bodies(chunk) {
        let slice = &chunk[body.span.start()..body.span.end()];
        bodies_checked += 1;
        if let Err(err) = parse_body(slice, body.is_modifier, evm_version) {
          let rel = path.strip_prefix(&root).unwrap_or(path);
          failures.push((
            rel.display().to_string(),
            evm_version,
            body.is_modifier,
            slice.to_string(),
            err,
          ));
        }
      }
    }
  }

  eprintln!(
    "solc v0.8.39 syntaxTests summary: total_sol={}, scanned={}, skipped_experimental={}, \
     skipped_non_utf8={}, skipped_parser_error_files={}, bodies_checked={}, failures={}",
    files.len(),
    files_scanned,
    skipped_experimental,
    skipped_non_utf8,
    skipped_parser_error_files,
    bodies_checked,
    failures.len(),
  );

  for (idx, (rel, ver, is_mod, snippet, err)) in failures.iter().take(50).enumerate() {
    let preview: String = snippet.chars().take(240).collect();
    eprintln!(
      "FAILURE #{}: {} (evm={}, modifier={}): {}\n  body: {:?}",
      idx + 1,
      rel,
      ver,
      is_mod,
      err,
      preview
    );
  }

  assert!(
    files_scanned > 500,
    "expected >500 solc syntaxTests files, got {files_scanned}"
  );
  assert!(
    bodies_checked > 1000,
    "expected >1000 extracted function/modifier bodies, got {bodies_checked}"
  );
  assert!(
    failures.is_empty(),
    "{} of {} parser-accepted solc v0.8.39 bodies failed to parse (first 50 printed above)",
    failures.len(),
    bodies_checked,
  );
}
