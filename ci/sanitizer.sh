#!/usr/bin/env bash
set -euo pipefail

export ASAN_OPTIONS="detect_odr_violation=0:detect_leaks=0"

RUSTFLAGS="-Z sanitizer=address" \
  cargo test --workspace --all-features --target x86_64-unknown-linux-gnu

RUSTFLAGS="-Z sanitizer=leak" \
  cargo test --workspace --all-features --target x86_64-unknown-linux-gnu
