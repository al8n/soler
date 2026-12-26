#!/usr/bin/env bash
#
# Self-test for `ci/perf/compare.py`, `ci/perf/icount.py`'s callgrind reader and escalation logic,
# and `ci/perf/comparative.py`'s table formatting — run before anything is built.
#
#     ci/perf/compare_selftest.sh            # PYTHON=/usr/bin/python3 to run it under another one

set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
python="${PYTHON:-python3}"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
failures=0

# `reading <file> [setting...]`: a synthetic reading of five `soler` rows, each at 100 000 Ir an
# iteration at `lo` and 200 000 at `hi`, with Dr and Dw beside them. Settings:
#   n=<N> arch=<machine> data=0 kind=alloc totals=0 drop=<row>
#   <row>=<factor>       both sizes' Ir, Dr and Dw times <factor>
#   <row>.hi=<factor>    the large size's Ir alone
#   <row>.dr=<factor>    both sizes' Dr alone
#   <row>.spread=<pct>   the large size's signed Ir spread (raw totals reflect the sign; 0 otherwise)
#   <row>.drspread=<pct> the large size's signed Dr spread
#   <row>.n=<n>          the row read again at <n>, after a first reading at the stage's n
#   <row>!=<reason>      the row NOT MEASURED, for <reason>
reading() {
  "$python" - "$@" <<'PY'
import json, sys
path, settings = sys.argv[1], sys.argv[2:]
rows = {
    "sol_parse_contracts_global": "sol",
    "yul_parse_global": "yul",
    "lex_sol_syntactic": "lex",
    "lex_combined_assembly": "lex",
    "assembly_parse_global": "assembly",
}
options = {"n": "10", "arch": "x86_64", "data": "1", "kind": "icount", "totals": "1", "drop": ""}
scale, scale_hi, scale_dr, broken, spread, drspread, row_n = {}, {}, {}, {}, {}, {}, {}
for setting in settings:
    key, value = setting.split("=", 1)
    if key in options:
        options[key] = value
    elif key.endswith("!"):
        broken[key[:-1]] = value
    elif key.endswith(".hi"):
        scale_hi[key[:-3]] = float(value)
    elif key.endswith(".dr"):
        scale_dr[key[:-3]] = float(value)
    elif key.endswith(".spread"):
        spread[key[:-7]] = float(value)
    elif key.endswith(".n"):
        row_n[key[:-2]] = int(value)
    elif key.endswith(".drspread"):
        drspread[key[:-9]] = float(value)
    else:
        scale[key] = float(value)
n, data, with_totals = int(options["n"]), options["data"] == "1", options["totals"] == "1"

def make_totals(cost, count, pct):
    half = count * cost
    delta = int(round(half * (pct / 100.0)))
    t0 = int(round(half))
    early = int(round(half)) - delta // 2
    late = early + delta
    t1 = t0 + early
    t2 = t1 + late
    actual = abs(late - early) / ((t2 - t0) / 2.0) * 100.0
    return [t0, t1, t2], actual

workloads = {}
for name, family in rows.items():
    if name == options["drop"]:
        continue
    k = scale.get(name, 1.0)
    lo_ir = 100000.0 * k
    hi_ir = 200000.0 * k * scale_hi.get(name, 1.0)
    row = {"family": family, "lo_size": 4, "hi_size": 8,
           "lo": lo_ir, "hi": hi_ir, "not_measured": None}
    if options["kind"] == "icount":
        rn = row_n.get(name, n)
        hi_sp = spread.get(name, 0.0)
        lo_t, lo_actual = make_totals(lo_ir, rn, 0.0)
        hi_t, hi_actual = make_totals(hi_ir, rn, hi_sp)
        row.update({
            "lo_spread": lo_actual if with_totals else 0.0,
            "hi_spread": hi_actual if with_totals else abs(hi_sp),
            "n": rn,
        })
        if name in row_n:
            first_sp = 0.4496 if hi_sp else 0.0
            f_lo_t, f_lo_actual = make_totals(lo_ir, n, 0.0)
            f_hi_t, f_hi_actual = make_totals(hi_ir, n, first_sp)
            first = {
                "n": n,
                "spread": f_hi_actual if with_totals else first_sp,
                "lo_spread": f_lo_actual if with_totals else 0.0,
                "hi_spread": f_hi_actual if with_totals else first_sp,
            }
            if with_totals:
                first["lo_totals"] = {"Ir": f_lo_t}
                first["hi_totals"] = {"Ir": f_hi_t}
            row["first"] = first
        for size, ir, ir_t in (("lo", lo_ir, lo_t), ("hi", hi_ir, hi_t)):
            dr = ir / 3 * scale_dr.get(name, 1.0) if data else None
            dw = ir / 5 if data else None
            dr_sp = drspread.get(name, 0.0) if size == "hi" else 0.0
            row[f"{size}_dr"] = dr
            row[f"{size}_dw"] = dw
            row[f"{size}_dw_spread"] = 0.0
            if with_totals:
                totals = {"Ir": ir_t}
                if data:
                    dr_t, dr_actual = make_totals(dr, rn, dr_sp)
                    dw_t, _ = make_totals(dw, rn, 0.0)
                    totals["Dr"] = dr_t
                    totals["Dw"] = dw_t
                    row[f"{size}_dr_spread"] = dr_actual
                else:
                    row[f"{size}_dr_spread"] = abs(dr_sp)
                row[f"{size}_totals"] = totals
            else:
                row[f"{size}_dr_spread"] = abs(dr_sp)
        if name in broken:
            row.update({"lo": None, "lo_spread": None, "not_measured": broken[name]})
            row.pop("lo_totals", None)
    workloads[name] = row
if options["kind"] == "icount":
    document = {"instrument": "icount", "unit": "Ir/iter", "iterations": n,
                "points": [n, 2 * n, 3 * n], "escalation": 4, "data": data,
                "host": {"image": "ubuntu-26.04", "os": "Ubuntu 26.04.1 LTS",
                         "arch": options["arch"], "cpu": "AMD EPYC 7763", "valgrind": "valgrind-3.26.0"},
                "workloads": workloads}
else:
    document = {"instrument": options["kind"], "unit": "bytes", "rounds": 1, "workloads": workloads}
with open(path, "w", encoding="utf-8") as handle:
    json.dump(document, handle, indent=1)
PY
}

J1=(--j1-rows lex_combined_assembly,assembly_parse_global --j1-threshold 0.5 --spread-share 0.25)

run() {
  rm -f "$tmp/summary.md" "$tmp/outcome"
  set +e
  out="$("$python" "$here/compare.py" "$@" --summary "$tmp/summary.md" --outcome "$tmp/outcome" 2>&1)"
  rc=$?
  set -e
  if [ -f "$tmp/summary.md" ]; then out="$out"$'\n'"$(cat "$tmp/summary.md")"; fi
  if [ -f "$tmp/outcome" ]; then out="$out"$'\n'"outcome: $(cat "$tmp/outcome")"; fi
}

verdict() {
  local name="$1" want_exit="$2"
  if [ "$rc" -ne "$want_exit" ]; then
    echo "FAIL $name: exit $rc, expected $want_exit"
    printf '%s\n' "$out" | sed 's/^/    /'
    failures=$((failures + 1))
    return 1
  fi
}

check() {
  local name="$1" want_exit="$2" want_text="$3"
  shift 4
  run "$@"
  verdict "$name" "$want_exit" || return 0
  case "$out" in
    *"$want_text"*) echo "ok   $name" ;;
    *)
      echo "FAIL $name: does not say: $want_text"
      printf '%s\n' "$out" | sed 's/^/    /'
      failures=$((failures + 1))
      ;;
  esac
}

check_absent() {
  local name="$1" want_exit="$2" forbidden="$3"
  shift 4
  run "$@"
  verdict "$name" "$want_exit" || return 0
  case "$out" in
    *"$forbidden"*)
      echo "FAIL $name: says what it must not: $forbidden"
      printf '%s\n' "$out" | sed 's/^/    /'
      failures=$((failures + 1))
      ;;
    *) echo "ok   $name" ;;
  esac
}

count() {
  local base="$1" head="$2"
  shift 2
  printf '%s\n' --kind icount --base "$tmp/$base.json" --head "$tmp/$head.json" \
    --threshold 1.0 --ratio-tolerance 0.15 "${J1[@]}" "$@"
}

reading "$tmp/base.json"
reading "$tmp/same.json"
reading "$tmp/down.json" sol_parse_contracts_global=0.9
reading "$tmp/up2.json" sol_parse_contracts_global=1.02
reading "$tmp/up08.json" sol_parse_contracts_global=1.008
reading "$tmp/law.json" sol_parse_contracts_global.hi=1.2
reading "$tmp/lex.json" lex_sol_syntactic=1.05
reading "$tmp/lex_and_parse.json" lex_sol_syntactic=1.05 sol_parse_contracts_global=1.02
reading "$tmp/j1_08.json" assembly_parse_global=1.008
reading "$tmp/j1_03.json" assembly_parse_global=1.003
reading "$tmp/j1_2.json" assembly_parse_global=1.02
reading "$tmp/broken.json" "yul_parse_global!=head side, lo: callgrind exited 101 at n=20"
reading "$tmp/n16.json" n=16
reading "$tmp/short.json" drop=sol_parse_contracts_global
reading "$tmp/dr.json" yul_parse_global.dr=1.05
reading "$tmp/ironly.json" data=0
reading "$tmp/arm.json" arch=aarch64
reading "$tmp/arm_base.json" arch=aarch64
reading "$tmp/alloc_base.json" kind=alloc
reading "$tmp/alloc_up2.json" kind=alloc sol_parse_contracts_global=1.02
reading "$tmp/spread_wide.json" sol_parse_contracts_global.spread=0.44958345
reading "$tmp/spread_ok.json" sol_parse_contracts_global.spread=0.18051854
reading "$tmp/spread_j1_real.json" assembly_parse_global.spread=0.04974175
reading "$tmp/spread_j1_wide.json" assembly_parse_global.spread=0.2
reading "$tmp/spread_same_wide.json" sol_parse_contracts_global.spread=0.2
reading "$tmp/drspread.json" yul_parse_global.dr=1.05 yul_parse_global.drspread=0.3
reading "$tmp/paired_base.json" sol_parse_contracts_global.spread=0.4970 \
  assembly_parse_global.spread=0.2 yul_parse_global.drspread=0.5
reading "$tmp/paired_head.json" sol_parse_contracts_global=1.001 \
  sol_parse_contracts_global.spread=0.4960 assembly_parse_global.spread=0.2 \
  yul_parse_global.dr=1.05 yul_parse_global.drspread=0.4762
reading "$tmp/opposite_base.json" sol_parse_contracts_global.spread=0.1625
reading "$tmp/opposite_head.json" sol_parse_contracts_global.spread=-0.1623
reading "$tmp/nototals_base.json" totals=0
reading "$tmp/nototals_wide.json" totals=0 sol_parse_contracts_global.spread=0.44958345
reading "$tmp/again_base.json" sol_parse_contracts_global.n=40
reading "$tmp/again_ok.json" sol_parse_contracts_global.n=40 sol_parse_contracts_global.spread=0.1124
reading "$tmp/again_wide.json" sol_parse_contracts_global.n=40 sol_parse_contracts_global.spread=0.3

echo "Perf-accept: icount/sol_parse_contracts_global +3% the extra instructions buy the fix" > "$tmp/icount_ok.txt"
echo "Perf-accept: icount/sol_parse_contracts_global +1.5% a ceiling below the delta" > "$tmp/icount_low.txt"
echo "Perf-accept: sol_parse_contracts_global +3% written for the clock" > "$tmp/bare.txt"
echo "Perf-accept: icount/sol_parse_contracts_global +3%" > "$tmp/noreason.txt"
echo "Perf-accept: wall/sol_parse_contracts_global +3% an instrument with no scope" > "$tmp/badscope.txt"

# Positive control and core verdicts.
check "identical counts pass" 0 "no workload over its threshold" -- $(count base same)
check "an improvement passes and is reported" 0 "-10.000%" -- $(count base down)
check "a regression over the threshold fails" 1 "::error::sol_parse_contracts_global (icount)" -- \
  $(count base up2)
check "the failure names the unit" 1 "Ir/iter" -- $(count base up2)
check "a regression under the threshold passes" 0 "no workload over its threshold" -- \
  $(count base up08)
check "a change of law fails" 1 "LAW CHANGED" -- $(count base law)

# Scoped Perf-accept: lines (PR body / issue, never commit trailers).
check "an icount/ acceptance above the delta passes" 0 "accepted (<= +3%)" -- \
  $(count base up2) --accept-file "$tmp/icount_ok.txt"
check "it prints its reason" 0 "the extra instructions buy the fix" -- \
  $(count base up2) --accept-file "$tmp/icount_ok.txt"
check "a ceiling below the delta still fails" 1 "::error::sol_parse_contracts_global (icount)" -- \
  $(count base up2) --accept-file "$tmp/icount_low.txt"
check "a bare line does not license a count" 1 "::error::sol_parse_contracts_global (icount)" -- \
  $(count base up2) --accept-file "$tmp/bare.txt"
check "the suggested acceptance line is scoped" 1 "Perf-accept: icount/sol_parse_contracts_global" -- \
  $(count base up2)
check "the suggestion points to the PR body" 1 "record the trade in the PR body" -- \
  $(count base up2)
check "an icount/ line does not license the allocation gate" 1 "::error::sol_parse_contracts_global (alloc)" -- \
  --kind alloc --base "$tmp/alloc_base.json" --head "$tmp/alloc_up2.json" --threshold 1.0 \
  --ratio-tolerance 0.15 --accept-file "$tmp/icount_ok.txt"
check "a bare line still licenses the allocation gate" 0 "accepted (<= +3%)" -- \
  --kind alloc --base "$tmp/alloc_base.json" --head "$tmp/alloc_up2.json" --threshold 1.0 \
  --ratio-tolerance 0.15 --accept-file "$tmp/bare.txt"
check "an acceptance with no reason is refused" 1 "cannot read this as an acceptance" -- \
  $(count base up2) --accept-file "$tmp/noreason.txt"
check "an acceptance with an unknown scope is refused" 1 "cannot read this as an acceptance" -- \
  $(count base up2) --accept-file "$tmp/badscope.txt"
check "an icount/ line does not license a change of law" 1 "LAW CHANGED" -- \
  $(count base law) --accept-file "$tmp/icount_ok.txt"

# NOT MEASURED handling and refusals.
check "a row NOT MEASURED fails" 1 "::error::yul_parse_global (icount): NOT MEASURED" -- \
  $(count base broken)
check "and names its side" 1 "head side, lo: callgrind exited 101" -- $(count base broken)
check "and stays in the table" 1 '| `yul_parse_global` | yul | - |' -- $(count base broken)
check "and is in the outcome" 1 "outcome: 1 of 5 NOT MEASURED: yul_parse_global" -- \
  $(count base broken)
check "two sides read at different n are not compared" 1 \
  "outcome: NOT MEASURED: the two sides were read at different iterations (10 vs 16)" -- \
  $(count base n16)
check "a workload set mismatch is refused" 1 "outcome: NOT MEASURED: the two sides measured" -- \
  $(count base short)
check "a count is one file a side" 1 "a count is read once on each side" -- \
  --kind icount --base "$tmp/base.json,$tmp/same.json" --head "$tmp/same.json" \
  --threshold 1.0 --ratio-tolerance 0.15

# J1 second verdict (optional advisory rows).
check "a J1 row over J1 is warned about" 0 "::warning::assembly_parse_global (icount)" -- \
  $(count base j1_08)
check "and its verdict says so" 0 "over J1 (+0.5%)" -- $(count base j1_08)
check "and its line is read where its verdict is" 0 \
  '| +0.800% | +0.800% | 2.000 | 2.000 | 10 | 0.000% | 0.000% | over J1 (+0.5%) |' -- \
  $(count base j1_08)
check_absent "and is not called ok" 0 \
  '| +0.800% | +0.800% | 2.000 | 2.000 | 10 | 0.000% | 0.000% | ok |' -- $(count base j1_08)
check "and the outcome says so" 0 "over J1's +0.5%, a warning: assembly_parse_global" -- \
  $(count base j1_08)
check_absent "a row J1 does not read gets no J1 warning" 0 "::warning::" -- $(count base up08)
check_absent "a J1 row inside J1 gets none" 0 "::warning::" -- $(count base j1_03)
check "a J1 row over the threshold is a regression" 1 "::error::assembly_parse_global" -- \
  $(count base j1_2)
check_absent "and is not also a J1 warning" 1 "::warning::" -- $(count base j1_2)
check "a J1 row the readings do not hold is refused" 1 "--j1-rows names ['nope']" -- \
  --kind icount --base "$tmp/base.json" --head "$tmp/same.json" --threshold 1.0 \
  --ratio-tolerance 0.15 --j1-rows nope --j1-threshold 0.5

# Spread checks and paired-difference spread.
check "a reading spread past a quarter of the line is NOT MEASURED" 1 \
  "::error::sol_parse_contracts_global (icount): NOT MEASURED" -- $(count base spread_wide)
check "and says how far, against which line" 1 \
  "hi: head-minus-base halves read 0.450% apart at n=10 (base 0.000%, head 0.450%), past the 0.25% a reading against the +1% line may spread" \
  -- $(count base spread_wide)
check "a spread under the bound is a reading" 0 "no workload over its threshold" -- \
  $(count base spread_ok)
check "and the table shows it" 0 '| 2.000 | 2.000 | 10 | 0.180% | 0.180% | ok |' -- \
  $(count base spread_ok)
check "a narrow J1 spread is a reading" 0 "no workload over its threshold" -- \
  $(count base spread_j1_real)
check "a J1 row is held to a quarter of J1's line" 1 \
  "past the 0.125% a reading against the +0.5% line may spread" -- $(count base spread_j1_wide)
check "the same spread on a non-J1 row is a reading" 0 "no workload over its threshold" -- \
  $(count base spread_same_wide)
check "a read or write reading spread past the bound is not shown" 0 \
  '| `yul_parse_global` | +5.000% | - | +0.000% | +0.000% | +3.125% | - |' -- $(count base drspread)

check "coupled sides past 0.25% per side are a reading" 0 "no workload over its threshold" -- \
  $(count paired_base paired_head)
check "and both side spread and diff spread stay in the table" 0 \
  '| +0.100% | +0.100% | 2.000 | 2.000 | 10 | 0.497% | 0.001% | ok |' -- \
  $(count paired_base paired_head)
check "coupled reads and writes past 0.25% per side are shown" 0 \
  '| `yul_parse_global` | +5.000% | +5.000% | +0.000% | +0.000% | +3.125% | +3.125% |' -- \
  $(count paired_base paired_head)
check "self-comparison keeps each side's spread in the table" 0 \
  '| +0.000% | +0.000% | 2.000 | 2.000 | 10 | 0.497% | 0.000% | ok |' -- \
  $(count paired_base paired_base)
check "decoupled base-wide vs head-flat is NOT MEASURED" 1 \
  "hi: head-minus-base halves read 0.497% apart at n=10 (base 0.497%, head 0.000%), past the 0.25%" \
  -- $(count paired_base base)
check "decoupled J1 row is NOT MEASURED past J1's bound" 1 \
  "hi: head-minus-base halves read 0.200% apart at n=10 (base 0.200%, head 0.000%), past the 0.125%" \
  -- $(count paired_base base)
check "decoupled opposite-sign sides each under 0.25% are NOT MEASURED" 1 \
  "hi: head-minus-base halves read 0.325% apart at n=10 (base 0.163%, head 0.162%), past the 0.25%" \
  -- $(count opposite_base opposite_head)
check "without raw totals, spread falls back to per-side refusal" 1 \
  "head side, hi: its halves read 0.450% apart at n=10, past the 0.25% a reading against the +1% line may spread" \
  -- $(count nototals_base nototals_wide)
check "without raw totals, diff spread shows a dash in the table" 0 \
  '| 2.000 | 2.000 | 10 | 0.000% | - | ok |' -- $(count nototals_base nototals_base)

# Escalated re-read at 4n.
check "a row read again under its bound is a reading" 0 "no workload over its threshold" -- \
  $(count again_base again_ok)
check "and the table says it was read at n = 40" 0 \
  '| 2.000 | 2.000 | 40 | 0.112% | 0.112% | ok |' -- $(count again_base again_ok)
check "a row read again and past its bound still is NOT MEASURED" 1 \
  "hi: head-minus-base halves read 0.300% apart at n=40, after 0.450% at n=10 (base 0.000%, head 0.300%), past the 0.25%" \
  -- $(count again_base again_wide)
check "two sides read at different n are not compared on that row" 1 \
  "the two sides read it at different n (10 and 40)" -- $(count base again_ok)

# Attribution notes: parser-only, lexer-only, and lex+parser.
check "a parser-only failure points inside paryul/parsol" 1 \
  'inside the parser layer (`paryul`/`parsol`)' -- $(count base up2)
check_absent "a lexer-only failure does not blame the parser layer" 1 \
  'inside the parser layer' -- $(count base lex)
check "a lex+parser failure points to lexsol/tokora first" 1 \
  'Check `lexsol` or the shared `tokora` input layer' -- $(count base lex_and_parse)

# Advisory Dr/Dw table and heading facts.
check "reads and writes are shown" 0 "#### Reads and writes, advisory" -- $(count base dr)
check "with the change" 0 '| `yul_parse_global` | +5.000% | +5.000% | +0.000% | +0.000% |' -- \
  $(count base dr)
check "instructions only says so" 0 "**Instructions only**" -- $(count ironly ironly)
check_absent "and shows no table of them" 0 "Reads and writes, advisory" -- \
  $(count ironly ironly)
check "the heading names the image, valgrind and the CPU" 0 \
  "Ubuntu 26.04.1 LTS, x86_64, CPU AMD EPYC 7763, valgrind-3.26.0" -- $(count base same)
check "x86 heading notes no soler drift sample yet" 0 "This image has no drift sample yet" -- \
  $(count base same)
check "ARM heading notes no soler drift sample yet" 0 "This image has no drift sample yet" -- \
  $(count arm_base arm)

# ── `icount.py`'s callgrind reader ──────────────────────────────────────────────────────────────
callgrind_file() {
  {
    printf '# callgrind format\nversion: 1\ncreator: callgrind-3.26.0\n'
    printf 'events: Ir Dr Dw I1mr D1mr D1mw ILmr DLmr DLmw\n'
    printf 'summary: %s\n\n\nfn=(1) main\n16 %s\n' "$2" "$2"
    if [ "$3" != none ]; then
      printf 'totals: %s\n' "$3"
    fi
  } > "$1"
}

read_check() {
  local name="$1" want="$2" got
  set +e
  got="$("$python" -I -B -c '
import sys
sys.path.insert(0, sys.argv[1])
import icount
try:
    print(icount.parse_callgrind(sys.argv[2])["Ir"])
except ValueError as error:
    print(f"refused: {error}")
' "$here" "$3" 2>&1)"
  set -e
  case "$want:$got" in
    "refused:refused: "* | "$got:$got") echo "ok   $name" ;;
    *)
      echo "FAIL $name: read $got, expected $want"
      failures=$((failures + 1))
      ;;
  esac
}

x86_small="63499790 17351860 10981110 247175 477544 123896 5647 2729 25054"
x86_large="63499792 17351860 10981110 247175 477544 123896 5647 2729 25054"
arm_small="58698820 15700261 10322629 625841 605466 175858 21029 418552 109501"
arm_large="58698830 15700262 10322631 625843 605466 175858 21031 418552 109501"
callgrind_file "$tmp/x86.out" "$x86_small" "$x86_large"
callgrind_file "$tmp/arm.out" "$arm_small" "$arm_large"
callgrind_file "$tmp/x86_reversed.out" "$x86_large" "$x86_small"
callgrind_file "$tmp/arm_reversed.out" "$arm_large" "$arm_small"
callgrind_file "$tmp/cut.out" "$x86_small" none
callgrind_file "$tmp/far.out" "$x86_small" \
  "63500790 17351860 10981110 247175 477544 123896 5647 2729 25054"
callgrind_file "$tmp/edge.out" "$x86_small" \
  "63499854 17351924 10981174 247239 477608 123960 5711 2793 25118"
callgrind_file "$tmp/garbled.out" "$x86_small" \
  "6349x792 17351860 10981110 247175 477544 123896 5647 2729 25054"
callgrind_file "$tmp/long.out" "$x86_small" "$x86_large 7"
callgrind_file "$tmp/short.out" "63499790 17351860" "63499792 17351860"
{ cat "$tmp/x86.out"; printf 'summary: %s\n' "$x86_small"; } > "$tmp/twice.out"
printf 'events: Ir\ntotals: 5\n' > "$tmp/nosummary.out"

read_check "x86 lines 2 Ir apart read as summary:" 63499790 "$tmp/x86.out"
read_check "aarch64 lines apart on several events read as summary:" 58698820 "$tmp/arm.out"
read_check "x86 reversed order reads too" 63499792 "$tmp/x86_reversed.out"
read_check "aarch64 reversed order reads too" 58698830 "$tmp/arm_reversed.out"
read_check "a gap of the slack exactly reads" 63499790 "$tmp/edge.out"
read_check "trailing events left out read as zero" 63499790 "$tmp/short.out"
read_check "a file with no totals: line was cut short" refused "$tmp/cut.out"
read_check "a totals: line far from summary: is refused" refused "$tmp/far.out"
read_check "a number that is not one is refused" refused "$tmp/garbled.out"
read_check "more numbers than events are refused" refused "$tmp/long.out"
read_check "a second summary: line is refused" refused "$tmp/twice.out"
read_check "no summary: line is refused" refused "$tmp/nosummary.out"

# ── `icount.py`'s per-iteration calculation and escalations ────────────────────────────────────
iteration_check() {
  local name="$1" want="$2" got
  shift 2
  set +e
  got="$("$python" -I -B -c '
import sys
sys.path.insert(0, sys.argv[1])
import icount
cost, spread, why = icount.per_iteration("Ir", [{"Ir": int(total)} for total in sys.argv[2:]], 10)
print(f"refused: {why}" if why else f"{cost:.2f} {spread:.4f}")
' "$here" "$@" 2>&1)"
  set -e
  case "$want:$got" in
    "refused:refused: "* | "$got:$got") echo "ok   $name" ;;
    *)
      echo "FAIL $name: read $got, expected $want"
      failures=$((failures + 1))
      ;;
  esac
}

iteration_check "baseline 3n-n reading computes cost and spread" "5499546.05 0.1805" \
  63499811 118445633 173490732 63499811
iteration_check "wide spread reading computes cost and spread" "19832224.60 0.4496" \
  201967883 399844317 598612375 201967883
iteration_check "straight-line reading reports 0.0000 spread" "3634726.00 0.0000" \
  40610022 76957282 113304542 40610022
iteration_check "non-deterministic repeat at n is refused" refused \
  263104785 520308970 777520635 263104789
iteration_check "count that does not grow from 2n to 3n is refused" refused 100 200 200 100
iteration_check "escalated 3-point reading takes no repeat" "20.00 0.0000" 100 300 500

escalation_check() {
  local name="$1" want="$2" got
  shift 2
  set +e
  got="$("$python" -I -B -c '
import sys
sys.path.insert(0, sys.argv[1])
import icount
from compare import spread_bound
head = {}
for spec in sys.argv[2:]:
    name, lo, hi, *refused = spec.split(":")
    head[name] = {"lo_spread": float(lo), "hi_spread": float(hi),
                  "not_measured": "refused" if refused else None}
base = {name: dict(row, not_measured=None) for name, row in head.items()}
j1 = ["assembly_parse_global", "j1_wide"]
again = icount.escalations(
    {"head": head, "base": base}, lambda name: spread_bound(name, 1.0, j1, 0.5, 0.25)[0]
)
print(",".join(again) or "none")
' "$here" "$@" 2>&1)"
  set -e
  if [ "$got" = "$want" ]; then
    echo "ok   $name"
  else
    echo "FAIL $name: read again $got, expected $want"
    failures=$((failures + 1))
  fi
}

escalation_check "wide per-side miss is escalated and under-bound rows are not" \
  "sol_parse_contracts_global" sol_parse_contracts_global:0.4496:0.1449 \
  yul_parse_global:0.1805:0.0824 assembly_parse_global:0.0137:0.0497
escalation_check "J1 row past J1 bound is escalated while non-J1 row at same spread is not" \
  "j1_wide" j1_wide:0.0:0.2 sol_parse_contracts_global:0.0:0.2
escalation_check "row already NOT MEASURED is not escalated" "none" refused_wide:0.9:0.9:refused

paired_escalation_check() {
  local name="$1" want="$2" got
  shift 2
  set +e
  got="$("$python" -I -B -c '
import sys
sys.path.insert(0, sys.argv[1])
import icount
from compare import spread_bound
def totals(half, pct):
    delta = half * (pct / 100.0)
    t0 = int(round(half))
    t1 = t0 + int(round(half - delta / 2.0))
    t2 = t1 + int(round(half + delta / 2.0))
    return {"Ir": [t0, t1, t2, t0]}
head, base = {}, {}
for spec in sys.argv[2:]:
    name, blo, hlo, bhi, hhi, *refused = spec.split(":")
    blo, hlo, bhi, hhi = float(blo), float(hlo), float(bhi), float(hhi)
    base[name] = {
        "lo_spread": abs(blo), "hi_spread": abs(bhi),
        "lo_totals": totals(55_000_000, blo), "hi_totals": totals(110_000_000, bhi),
        "not_measured": None,
    }
    head[name] = {
        "lo_spread": abs(hlo), "hi_spread": abs(hhi),
        "lo_totals": totals(55_000_000, hlo), "hi_totals": totals(110_000_000, hhi),
        "not_measured": "refused" if refused else None,
    }
j1 = ["assembly_parse_global", "j1_wide"]
again = icount.escalations(
    {"head": head, "base": base}, lambda name: spread_bound(name, 1.0, j1, 0.5, 0.25)[0]
)
print(",".join(again) or "none")
' "$here" "$@" 2>&1)"
  set -e
  if [ "$got" = "$want" ]; then
    echo "ok   $name"
  else
    echo "FAIL $name: read again $got, expected $want"
    failures=$((failures + 1))
  fi
}

paired_escalation_check "coupled wide rows are not escalated" "none" \
  sol_parse_contracts_global:0.4970:0.4960:0.1363:0.1354 \
  assembly_parse_global:0.2000:0.1995:0.0500:0.0500
paired_escalation_check "decoupled rows (wide-vs-flat and opposite-sign) are escalated" \
  "sol_parse_contracts_global,yul_parse_global" \
  sol_parse_contracts_global:0.4970:0.0:0.0:0.0 yul_parse_global:0.1625:-0.1623:0.0:0.0
paired_escalation_check "decoupled J1 row is escalated past J1 bound" "j1_wide" \
  j1_wide:0.2:0.0:0.0:0.0 sol_parse_contracts_global:0.2:0.0:0.0:0.0
paired_escalation_check "decoupled row already NOT MEASURED is not escalated" "none" \
  sol_parse_contracts_global:0.5:0.0:0.0:0.0:refused

# ── `comparative.py`'s table formatting and bolding rules ──────────────────────────────────────
comp_out="$("$python" -I -B -c '
import sys
sys.path.insert(0, sys.argv[1])
import comparative
rows = {
    ("solidity_parse", "soler", "oz_erc20"): {"bytes": 1000, "items": 3, "members": 20, "ir": 1000.0, "time": 100.0, "spread": 1.0, "peak": 500, "allocations": 10},
    ("solidity_parse", "soler-arena", "oz_erc20"): {"bytes": 1000, "items": 3, "members": 20, "ir": 900.0, "time": 90.0, "spread": 1.0, "peak": 0, "allocations": 0},
    ("solidity_parse", "solar", "oz_erc20"): {"bytes": 1000, "items": 3, "members": 20, "ir": 1200.0, "time": 110.0, "spread": 2.0, "peak": 800, "allocations": 15},
    ("solidity_parse", "soler", "oz_math"): {"bytes": 2000, "items": 4, "members": 30, "ir": 2000.0, "time": 200.0, "spread": 1.0, "peak": 1000, "allocations": 20},
    ("solidity_parse", "solar", "oz_math"): {"bytes": 2000, "items": 4, "members": 30, "ir": 1500.0, "time": 180.0, "spread": 1.0, "peak": 1200, "allocations": 25},
}
refused = {("solidity_parse", "solang-parser", "oz_math"): "unsupported syntax"}
host = {"image": "ubuntu-26.04", "os": "Ubuntu 26.04.1 LTS", "arch": "x86_64", "cpu": "EPYC", "valgrind": "valgrind-3.26.0"}
print(comparative.report(rows, refused, host, 11))
' "$here" 2>&1)"

for expected in \
  "| oz_erc20 | 1,000 | 0.90x | 1.20x | ? | soler-arena (0.90x) |" \
  "| **oz_math** | 2,000 | ? | 0.75x | refused | **NOT soler: solar 0.75x** |" \
  "| solidity_parse | solang-parser | oz_math | unsupported syntax |"
do
  case "$comp_out" in
    *"$expected"*) echo "ok   comparative report contains: $expected" ;;
    *)
      echo "FAIL comparative report missing: $expected"
      printf '%s\n' "$comp_out" | sed 's/^/    /'
      failures=$((failures + 1))
      ;;
  esac
done

if [ "$failures" -ne 0 ]; then
  echo "::error::compare.py self-test: $failures case(s) failed"
  exit 1
fi
echo "compare.py self-test: all cases behaved as required"
