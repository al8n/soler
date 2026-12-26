#!/usr/bin/env bash
#
# Same-run A/B performance gates for `al8n/soler`: peak allocation, wall clock, and Valgrind
# callgrind instruction counts against the merge-base, `--against <rev>`, or `--self`.
#
# ── USAGE ───────────────────────────────────────────────────────────────────────────────────
#
#     ci/perf/run.sh <base-ref>         # compare HEAD against its merge-base with <base-ref>
#     ci/perf/run.sh --against <rev>    # compare HEAD against <rev> itself, not a merge-base
#     ci/perf/run.sh --self             # compare HEAD against itself: calibration / noise floor
#
# Environment: PERF_ALLOC_THRESHOLD, PERF_ALLOC_RATIO, PERF_WALL_THRESHOLD, PERF_WALL_RATIO,
# PERF_ICOUNT_THRESHOLD, PERF_ICOUNT_RATIO, PERF_ICOUNT_SPREAD, PERF_ICOUNT_N,
# PERF_ICOUNT_TIMEOUT, PERF_ICOUNT_JOBS, PERF_ICOUNT_DATA, PERF_RUNNER_IMAGE,
# PERF_ROUNDS, PERF_INNER_ROUNDS, PERF_WORK, PERF_ONLY, PERF_LOCK,
# PERF_ACCEPT_FILE, PERF_ACCEPT_TEXT.

set -euo pipefail

: "${PERF_ALLOC_THRESHOLD:=1.0}"
: "${PERF_ALLOC_RATIO:=0.15}"
: "${PERF_WALL_THRESHOLD:=12.0}"
: "${PERF_WALL_RATIO:=0.40}"
: "${PERF_ICOUNT_THRESHOLD:=1.0}"
: "${PERF_ICOUNT_RATIO:=0.15}"
: "${PERF_ICOUNT_SPREAD:=0.25}"
: "${PERF_ICOUNT_N:=10}"
: "${PERF_ICOUNT_TIMEOUT:=600}"
: "${PERF_ICOUNT_JOBS:=}"
: "${PERF_ICOUNT_DATA:=yes}"
: "${PERF_ROUNDS:=4}"
: "${PERF_INNER_ROUNDS:=5}"
: "${PERF_WORK:=${RUNNER_TEMP:-/tmp}/soler-perf}"
: "${PERF_ONLY:=alloc,wall}"

perf_package=soler
perf_features=std
perf_targets=(peak_alloc wall_clock)

codegen_units=16
if [ "$PERF_ONLY" = icount ]; then
  codegen_units=1
fi
profile_pin=(
  opt-level=3
  codegen-units="$codegen_units"
  lto=false
  debug=false
  debug-assertions=false
  overflow-checks=false
  incremental=false
)

perf_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(git rev-parse --show-toplevel)"
cd "$repo"

pin_env=(CARGO_INCREMENTAL=0)
pin_keys=()
for setting in "${profile_pin[@]}"; do
  key="${setting%%=*}"
  pin_keys+=("$key")
  key="${key//-/_}"
  pin_env+=("CARGO_PROFILE_BENCH_$(printf '%s' "$key" | tr '[:lower:]' '[:upper:]')=${setting#*=}")
done
bench_args=()
for target in "${perf_targets[@]}"; do
  bench_args+=(--bench "$target")
done

outcome="NOT MEASURED: the run stopped before it compared anything; the log above says where"

headline() {
  local code=$?
  echo
  if [ "$code" -eq 0 ]; then
    echo "perf: $outcome"
  else
    echo "::error::perf: $outcome"
  fi
  if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
    {
      printf '**perf: %s**\n\n' "$outcome"
      if [ -s "$PERF_WORK/summary.md" ]; then
        cat "$PERF_WORK/summary.md"
      fi
    } >> "$GITHUB_STEP_SUMMARY"
  fi
}

not_comparable() {
  outcome="NOT MEASURED: the two revisions are not comparable by this instrument: $1"
  exit 1
}

stop() {
  outcome="NOT MEASURED: $1"
  exit 1
}

materialise() {
  local head_sha="$1" base_sha="$2" side file note status=0

  rm -rf "$PERF_WORK/head" "$PERF_WORK/base"
  mkdir -p "$PERF_WORK/head" "$PERF_WORK/base"

  git archive "$head_sha" | tar -x -m -C "$PERF_WORK/head"
  git archive "$base_sha" | tar -x -m -C "$PERF_WORK/base"

  for side in head base; do
    if ! ( cd "$PERF_WORK/$side" && cargo metadata --no-deps --format-version 1 ) \
      > "$PERF_WORK/$side.metadata.json"; then
      if [ "$side" = base ]; then
        not_comparable "cargo cannot read the merge-base's manifests"
      fi
      stop "cargo cannot read the head's manifests"
    fi
  done

  python3 "$perf_dir/sides.py" instrument \
    "$PERF_WORK/head" "$PERF_WORK/head.metadata.json" \
    "$PERF_WORK/base" "$PERF_WORK/base.metadata.json" \
    "$perf_package" "${perf_targets[@]}" > "$PERF_WORK/instrument.txt" || status=$?
  if [ "$status" -ne 0 ]; then
    cat "$PERF_WORK/instrument.txt"
    if [ "$status" -eq 3 ]; then
      not_comparable "the merge-base does not declare the two bench targets where the head does"
    fi
    stop "the instrument's files could not be derived from the head's bench sources"
  fi

  echo "perf: the base side is the merge-base's own tree, and laid over it from the head:"
  while IFS= read -r file; do
    if [ ! -e "$PERF_WORK/base/$file" ]; then
      note="added    "
    elif cmp -s "$PERF_WORK/head/$file" "$PERF_WORK/base/$file"; then
      note="identical"
    else
      note="replaced "
    fi
    mkdir -p "$PERF_WORK/base/$(dirname "$file")"
    cp "$PERF_WORK/head/$file" "$PERF_WORK/base/$file"
    echo "perf:   $note  $file"
  done < "$PERF_WORK/instrument.txt"

  status=0
  python3 "$perf_dir/sides.py" profile "$PERF_WORK/base" "$PERF_WORK/head" "${pin_keys[@]}" \
    || status=$?
  if [ "$status" -eq 3 ]; then
    not_comparable "the two trees declare a build-profile setting the pin cannot override"
  elif [ "$status" -ne 0 ]; then
    stop "the two trees' profile declarations could not be read"
  fi
}

resolve_locks() {
  local host
  host="$(rustc -vV | sed -n 's/^host: //p')"
  if [ -n "${PERF_LOCK:-}" ] && [ -r "${PERF_LOCK}" ]; then
    echo "perf: using the caller's lock: $PERF_LOCK"
    cp "$PERF_LOCK" "$PERF_WORK/head/Cargo.lock"
  elif [ -r "$repo/Cargo.lock" ]; then
    echo "perf: using the working tree's already-resolved Cargo.lock"
    cp "$repo/Cargo.lock" "$PERF_WORK/head/Cargo.lock"
  else
    echo "perf: no lock to start from; resolving one"
    ( cd "$PERF_WORK/head" && cargo generate-lockfile --quiet ) \
      || stop "no lock could be resolved for the head's manifests"
  fi
  ( cd "$PERF_WORK/head" \
    && cargo metadata --format-version 1 --filter-platform "$host" > /dev/null ) \
    || stop "the head's dependencies could not be resolved"
  cp "$PERF_WORK/head/Cargo.lock" "$PERF_WORK/base/Cargo.lock"
  ( cd "$PERF_WORK/base" \
    && cargo metadata --format-version 1 --filter-platform "$host" > /dev/null ) \
    || stop "the merge-base's dependencies could not be resolved from the head's lock"
  grep -A2 '^name = "tokora"' "$PERF_WORK/head/Cargo.lock" \
    | sed -n 's/^source = /perf: tokora /p' || true
  python3 "$perf_dir/sides.py" lock "$PERF_WORK/base/Cargo.lock" "$PERF_WORK/head/Cargo.lock"
}

build_side() {
  local dir="$PERF_WORK/$1"
  ( cd "$dir" \
    && env CARGO_TARGET_DIR="$PERF_WORK/target-$1" \
       RUSTFLAGS="${RUSTFLAGS:-} --remap-path-prefix=$dir=/soler" \
       "${pin_env[@]}" \
       cargo build --locked -p "$perf_package" --features "$perf_features" "${bench_args[@]}" \
         --profile bench --message-format=json-render-diagnostics \
         > "$PERF_WORK/$1.build.json" )
}

compiled() {
  local status=0
  python3 "$perf_dir/sides.py" compiled "$1" "$PERF_WORK/$1" "$PERF_WORK/$1.build.json" \
    "${perf_targets[@]}" || status=$?
  if [ "$status" -eq 3 ]; then
    stop "the $1 side did not compile its own packages, so nothing was measured"
  elif [ "$status" -ne 0 ]; then
    stop "the $1 side's build messages could not be read"
  fi
}

resolve_against() {
  case "$1" in
    '' | -* | *[!A-Za-z0-9._/@^~{}+-]*)
      stop "--against takes a revision, a hash, a tag or a branch, and this is not spelled like one"
      ;;
  esac
  base="$(git rev-parse --verify --quiet "$1^{commit}" \
    || git rev-parse --verify --quiet "refs/remotes/origin/$1^{commit}" || true)"
  if [ -z "$base" ]; then
    stop "\`$1\` names no commit in this checkout, as given or as origin/$1"
  fi
}

if [ "${BASH_SOURCE[0]}" != "$0" ]; then
  return 0
fi

if [ "${1:-}" = "--against" ]; then
  arguments=2
else
  arguments=1
fi
if [ "$#" -ne "$arguments" ]; then
  sed -n '/^# ── USAGE/,/^# PERF_ACCEPT_FILE/p' "$0" | sed 's/^# \{0,1\}//'
  exit 2
fi

mkdir -p "$PERF_WORK"
rm -f "$PERF_WORK/summary.md" "$PERF_WORK/alloc.outcome" "$PERF_WORK/wall.outcome" \
  "$PERF_WORK/icount.outcome"
trap headline EXIT

want_alloc=0
want_wall=0
want_icount=0
if [ "$PERF_ONLY" = both ]; then
  echo "perf: PERF_ONLY=both is alloc,wall; counts run only where \`icount\` is named"
  PERF_ONLY=alloc,wall
fi
stages_left="$PERF_ONLY,"
while [ -n "$stages_left" ]; do
  stage="${stages_left%%,*}"
  stages_left="${stages_left#*,}"
  case "$stage" in
    alloc) want_alloc=1 ;;
    wall) want_wall=1 ;;
    icount) want_icount=1 ;;
    *) stop "PERF_ONLY=$PERF_ONLY is not a list of the stages alloc, wall and icount" ;;
  esac
done
stages_asked=""
for stage in alloc wall icount; do
  case "$stage" in
    alloc) wanted="$want_alloc" ;;
    wall) wanted="$want_wall" ;;
    icount) wanted="$want_icount" ;;
  esac
  if [ "$wanted" -eq 1 ]; then
    stages_asked="${stages_asked:+$stages_asked, }$stage"
  fi
done
echo "perf: stages: $stages_asked"

icount_unavailable=""
if [ "$want_icount" -eq 1 ] && ! command -v valgrind > /dev/null 2>&1; then
  icount_unavailable="valgrind is not installed on this host"
  if [ "$want_alloc" -eq 0 ] && [ "$want_wall" -eq 0 ]; then
    stop "the count stage was the only one asked for, and $icount_unavailable"
  fi
  echo "::warning::perf: the count stage will read NOT MEASURED: $icount_unavailable"
fi

if [ "$1" = "--self" ]; then
  base="$(git rev-parse HEAD)"
  mode="self-comparison"
elif [ "$1" = "--against" ]; then
  resolve_against "$2"
  mode="against $2 itself, not a merge-base"
else
  base="$(git merge-base HEAD "$(git rev-parse "$1")")"
  mode="vs merge-base"
fi

head_sha="$(git rev-parse HEAD)"
echo "perf: head $head_sha"
echo "perf: base $base ($mode)"

materialise "$head_sha" "$base"
echo "perf: the build profile, pinned for both sides: ${pin_env[*]}"
resolve_locks

outcome="NOT MEASURED: the head side did not build"
build_side head || {
  echo "::error::the head side did not build."
  exit 1
}
compiled head

outcome="NOT MEASURED: the base side did not build, so the two revisions are not comparable by this instrument"
build_side base || {
  echo "::error::the base side did not build."
  exit 1
}
compiled base

python3 "$perf_dir/sides.py" features \
  "$PERF_WORK/base" "$PERF_WORK/base.build.json" "$PERF_WORK/head" "$PERF_WORK/head.build.json"

outcome="NOT MEASURED: both sides built, but a binary was not found or did not run to the end"
alloc_head="$(python3 "$perf_dir/exe_path.py" "$PERF_WORK/head.build.json" peak_alloc)"
alloc_base="$(python3 "$perf_dir/exe_path.py" "$PERF_WORK/base.build.json" peak_alloc)"
wall_head="$(python3 "$perf_dir/exe_path.py" "$PERF_WORK/head.build.json" wall_clock)"
wall_base="$(python3 "$perf_dir/exe_path.py" "$PERF_WORK/base.build.json" wall_clock)"

# Harvest scoped `Perf-accept:` lines from the PR body (via `PERF_ACCEPT_FILE` or
# `PERF_ACCEPT_TEXT`, never from commit trailers).
: > "$PERF_WORK/accept.txt"
if [ -n "${PERF_ACCEPT_FILE:-}" ] && [ -r "${PERF_ACCEPT_FILE}" ]; then
  grep -E '^[[:space:]]*Perf-accept:' "$PERF_ACCEPT_FILE" > "$PERF_WORK/accept.txt" || true
elif [ -n "${PERF_ACCEPT_TEXT:-}" ]; then
  printf '%s\n' "$PERF_ACCEPT_TEXT" | grep -E '^[[:space:]]*Perf-accept:' > "$PERF_WORK/accept.txt" || true
fi
if [ -s "$PERF_WORK/accept.txt" ]; then
  echo "perf: this pull request carries acceptances:"
  sed 's/^/perf:   /' "$PERF_WORK/accept.txt"
fi

status=0

if [ "$want_alloc" -eq 1 ]; then
  echo
  echo "perf: === peak allocation ==="

  "$alloc_head" --json "$PERF_WORK/head.alloc.json" > "$PERF_WORK/head.alloc.log"
  "$alloc_head" --json "$PERF_WORK/head.alloc.repeat.json" > /dev/null
  if cmp -s "$PERF_WORK/head.alloc.json" "$PERF_WORK/head.alloc.repeat.json"; then
    echo "perf: peak bytes is bit-reproducible on this host (two readings, identical)"
  else
    echo "::warning::peak bytes is NOT bit-reproducible on this host. Diff:"
    diff -u "$PERF_WORK/head.alloc.json" "$PERF_WORK/head.alloc.repeat.json" | sed 's/^/perf:   /' || true
  fi

  "$alloc_base" --json "$PERF_WORK/base.alloc.json" > "$PERF_WORK/base.alloc.log"

  python3 "$perf_dir/compare.py" \
    --kind alloc \
    --base "$PERF_WORK/base.alloc.json" \
    --head "$PERF_WORK/head.alloc.json" \
    --threshold "$PERF_ALLOC_THRESHOLD" \
    --ratio-tolerance "$PERF_ALLOC_RATIO" \
    --accept-file "$PERF_WORK/accept.txt" \
    --summary "$PERF_WORK/summary.md" \
    --outcome "$PERF_WORK/alloc.outcome" || status=1
fi

if [ "$want_wall" -eq 1 ]; then
  echo
  echo "perf: === wall clock ==="

  base_files=""
  head_files=""
  for round in $(seq 1 "$PERF_ROUNDS"); do
    "$wall_base" --rounds "$PERF_INNER_ROUNDS" --json "$PERF_WORK/base.wall.$round.json" > /dev/null
    "$wall_head" --rounds "$PERF_INNER_ROUNDS" --json "$PERF_WORK/head.wall.$round.json" > /dev/null
    base_files="${base_files:+$base_files,}$PERF_WORK/base.wall.$round.json"
    head_files="${head_files:+$head_files,}$PERF_WORK/head.wall.$round.json"
  done

  python3 "$perf_dir/compare.py" \
    --kind wall \
    --base "$base_files" \
    --head "$head_files" \
    --threshold "$PERF_WALL_THRESHOLD" \
    --ratio-tolerance "$PERF_WALL_RATIO" \
    --accept-file "$PERF_WORK/accept.txt" \
    --summary "$PERF_WORK/summary.md" \
    --outcome "$PERF_WORK/wall.outcome" || status=1
fi

if [ "$want_icount" -eq 1 ]; then
  echo
  echo "perf: === instruction counts ==="

  if [ -n "$icount_unavailable" ]; then
    echo "::error::perf: the count stage did not run: $icount_unavailable"
    echo "NOT MEASURED: $icount_unavailable" > "$PERF_WORK/icount.outcome"
    status=1
  else
    rm -rf "$PERF_WORK/icount"
    icount_status=0
    python3 "$perf_dir/icount.py" \
      --head "$wall_head" \
      --base "$wall_base" \
      --out "$PERF_WORK/icount" \
      --outcome "$PERF_WORK/icount.outcome" \
      --iterations "$PERF_ICOUNT_N" \
      --timeout "$PERF_ICOUNT_TIMEOUT" \
      --jobs "${PERF_ICOUNT_JOBS:-0}" \
      --data "$PERF_ICOUNT_DATA" \
      --threshold "$PERF_ICOUNT_THRESHOLD" \
      --spread-share "$PERF_ICOUNT_SPREAD" || icount_status=$?
    if [ "$icount_status" -eq 0 ]; then
      python3 "$perf_dir/compare.py" \
        --kind icount \
        --base "$PERF_WORK/icount/base.json" \
        --head "$PERF_WORK/icount/head.json" \
        --threshold "$PERF_ICOUNT_THRESHOLD" \
        --ratio-tolerance "$PERF_ICOUNT_RATIO" \
        --spread-share "$PERF_ICOUNT_SPREAD" \
        --accept-file "$PERF_WORK/accept.txt" \
        --summary "$PERF_WORK/summary.md" \
        --outcome "$PERF_WORK/icount.outcome" || status=1
    else
      if [ ! -s "$PERF_WORK/icount.outcome" ]; then
        echo "NOT MEASURED: icount.py stopped with status $icount_status; the log above says why" \
          > "$PERF_WORK/icount.outcome"
      fi
      status=1
    fi
  fi
fi

stages_said=""
measured_any=0
for stage in alloc wall icount; do
  case "$stage" in
    alloc) wanted="$want_alloc" ;;
    wall) wanted="$want_wall" ;;
    icount) wanted="$want_icount" ;;
  esac
  if [ "$wanted" -ne 1 ]; then
    continue
  fi
  said="NOT MEASURED: its comparison stopped before it decided; the log above says why"
  if [ -s "$PERF_WORK/$stage.outcome" ]; then
    said="$(head -n 1 "$PERF_WORK/$stage.outcome")"
  fi
  case "$said" in
    "NOT MEASURED"*) ;;
    *) measured_any=1 ;;
  esac
  stages_said="${stages_said:+$stages_said; }$stage: $said"
done
if [ "$measured_any" -eq 1 ]; then
  outcome="measured ${head_sha:0:12} against ${base:0:12} ($mode); $stages_said"
else
  outcome="NOT MEASURED: ${head_sha:0:12} against ${base:0:12} ($mode); $stages_said"
fi
exit "$status"
