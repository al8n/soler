#!/usr/bin/env bash
set -euo pipefail

SOLC_TAG="v0.8.39"
SOLC_REV="ce47f2c8e97779e7df8b844648d3c14f6e4af292"
CORPUS_ROOT="${RUNNER_TEMP:-/tmp}/solc-${SOLC_TAG}-corpus"

if [ ! -d "$CORPUS_ROOT/test/libsolidity/syntaxTests" ] || [ ! -d "$CORPUS_ROOT/test/libsolidity/semanticTests" ]; then
  rm -rf "$CORPUS_ROOT"
  mkdir -p "$CORPUS_ROOT"
  git -C "$CORPUS_ROOT" init -q
  git -C "$CORPUS_ROOT" remote add origin https://github.com/ethereum/solidity.git
  git -C "$CORPUS_ROOT" sparse-checkout init --cone
  git -C "$CORPUS_ROOT" sparse-checkout set test/libsolidity/syntaxTests test/libsolidity/semanticTests
  git -C "$CORPUS_ROOT" fetch -q --depth 1 origin "refs/tags/${SOLC_TAG}"
  actual_rev=$(git -C "$CORPUS_ROOT" rev-parse FETCH_HEAD)
  if [ "$actual_rev" != "$SOLC_REV" ]; then
    echo "error: ${SOLC_TAG} resolved to ${actual_rev}, expected ${SOLC_REV}" >&2
    exit 1
  fi
  git -C "$CORPUS_ROOT" checkout -q FETCH_HEAD
fi

SOLC_CORPUS_REQUIRED=1 \
SOLC_SYNTAX_TESTS_DIR="$CORPUS_ROOT/test/libsolidity/syntaxTests" \
SOLC_SEMANTIC_TESTS_DIR="$CORPUS_ROOT/test/libsolidity/semanticTests" \
  cargo test -p parsol --test solc_corpus -- --nocapture
