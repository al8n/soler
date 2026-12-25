#!/usr/bin/env bash
set -euo pipefail

TARGET="${1:-x86_64-unknown-linux-gnu}"

rustup toolchain install nightly --component miri --component rust-src
rustup override set nightly
cargo miri setup

export MIRIFLAGS="-Zmiri-strict-provenance -Zmiri-disable-isolation -Zmiri-symbolic-alignment-check -Zmiri-tree-borrows"

cargo miri test --target "$TARGET" -p lexsol --no-default-features --features std,solidity,yul,evm,bytes_1,hipstr_0_8,packvec_0_2
cargo miri test --target "$TARGET" -p paryul --all-features
cargo miri test --target "$TARGET" -p parsol --all-features
