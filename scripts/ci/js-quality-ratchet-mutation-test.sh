#!/usr/bin/env bash
# script-test-width: 4 (its mutants run 4 at a time: scripts/run-script-tests charges the run its extra cores)
# THE JS/TS QUALITY RATCHET HOLDS, proved by mutation: each mutant below is js_quality_ratchet.py, or the engine it runs
# (the shared library's ratchets.baseline_ratchet / renames, a mutated copy of vendor/ratchets/python per mutant), with ONE check taken out, and js_quality_ratchet_test.py must FAIL against every one -- a check whose removal no test notices could silently
# stop gating and let the production JS/TS grow unreviewed. Each mutant is applied by exact text; a mutant whose text is
# no longer in the tool exactly once fails this test too (the tool changed: re-aim the mutant at the new check). No mutant of the engine's
# trailer-admitted growth: no trailer admits a row of this ratchet since 2026-12-16 (Spec.unadmitted), so that code is not reached.
set -uo pipefail
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
. "$REPO_ROOT/scripts/shell-spec.sh"
tool="$REPO_ROOT/scripts/ci/js_quality_ratchet.py"
printf '\033[36m▸\033[0m js_quality_ratchet.py, mutated\n'
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# <name> @@ <exact text in the tool> @@ <what replaces it>
mutants=(
  'the gate is gone: no violation fails @@ say_lines(f"{spec.title} GREW past {spec.baseline}:", violations(spec, current, baseline, renames), spec.hint), @@ False,'
  'a frozen row rising passes @@ if value > base[key]: @@ if False:'
  'a new key past the limit passes @@ elif value > limit and not credited @@ elif False and not credited'
  'the measure'"'"'s limit is not compared @@ if limit_of(current, kind) > limit: @@ if False:'
  'tests and scripts are gated too @@ held=lambda p: p.startswith(production) or p + "/" in production, @@ held=lambda p: True,'
  'a directory key is not production @@ or p + "/" in production @@ or False'
  'a raised limit is no growth @@ if old_limit is not None and new_limit > old_limit: @@ if False:'
  'an added or raised row is no growth @@ if value > before.get(key, allowed) and not carried @@ if False and not carried'
  'an unrecorded fall passes (THE FALL LOCK) @@     if not down:
        return False @@     if True:
        return False'
  'update keeps no production row @@ for key, value in sorted(of_kind(spec, current, kind).items())] @@ for key, value in []]'
  'a malformed row is skipped @@ raise ValueError(f"line {n}: not @@ return rows  # (f"line {n}: not'
)

mkdir -p "$work/mutants"
# trailers.py enters the shared library through ../ratchets_lib (movies_checkout.py), and that finds vendor/ two levels above it
ln -s "$REPO_ROOT/scripts/ratchets_lib" "$work/mutants/ratchets_lib" && ln -s "$REPO_ROOT/vendor" "$work/vendor" && ln -s "$REPO_ROOT/scripts/lib" "$work/mutants/lib"
i=0
for m in "${mutants[@]}"; do
  i=$((i + 1))
  name=${m%% @@ *}; rest=${m#* @@ }; from=${rest%% @@ *}; to=${rest#* @@ }
  printf '%s' "$name" > "$work/mutants/$i.name"
  mkdir -p "$work/mutants/$i"
  # the tool and every module it imports, side by side (all of scripts/ci: a copy missing one made every mutant "fail" on its import)
  cp "$REPO_ROOT"/scripts/ci/*.py "$work/mutants/$i/"
  # the engine is the shared library's: each mutant has its own copy of the package ($RATCHETS_LIBRARY_PYTHON, ratchets_path.py)
  mkdir -p "$work/mutants/$i/library" && cp -R "$REPO_ROOT/vendor/ratchets/python/ratchets" "$work/mutants/$i/library/"
  # the mutant is applied to whichever of the tool and its engine holds its text (exactly once, in exactly one)
  python3 -I -B - "$work/mutants/$i/js_quality_ratchet.py" "$work/mutants/$i/library/ratchets" "$from" "$to" <<'PY'
import os
import sys
tool, engine, frm, to = sys.argv[1:]
engine_files = [os.path.join(engine, name) for name in ("baseline_ratchet.py", "renames.py", "git_renames.py")]  # the engine, not the library's own copy of a tool
texts = {path: open(path).read() for path in [tool, *engine_files]}
counts = {path: text.count(frm) for path, text in texts.items()}
if sum(counts.values()) != 1:
    open(tool, "w").write("raise SystemExit(99)  # mutant text not found exactly once\n")
    sys.exit(1)
path = next(p for p, n in counts.items() if n == 1)
open(path, "w").write(texts[path].replace(frm, to, 1))
PY
  check "the mutant '$name' is aimed at exactly one check in the tool" 0 "$?"
done
# -f: unittest stops at a mutant's first failing test, all it takes to kill one (the clean run below stays whole)
# shellcheck disable=SC2016 # expanded by the inner bash
seq 1 "$i" | "$REPO_ROOT/scripts/gov-parallel" --job mutation-tests -P 4 -I{} bash -c 'RATCHETS_LIBRARY_PYTHON="$1/mutants/$2/library" JS_QUALITY_RATCHET_UNDER_TEST="$1/mutants/$2/js_quality_ratchet.py" python3 "$3" -f > "$1/mutants/$2.out" 2>&1; echo $? > "$1/mutants/$2.rc"' \
  _ "$work" {} "$REPO_ROOT/scripts/ci/js_quality_ratchet_test.py"
for n in $(seq 1 "$i"); do
  check "js_quality_ratchet_test.py fails against the mutant: $(cat "$work/mutants/$n.name")" 1 \
    "$([ "$(cat "$work/mutants/$n.rc" 2> /dev/null)" != 0 ] && echo 1 || echo 0)"
done
# one failing test kills a mutant: each mutant's run stopped at it (-f), so the job stays inside its timeout
# (CiJobNearTimeout, Alert backtest #28: the whole suite against every mutant took 61 min on macOS)
check "js_quality_ratchet_test.py stopped at the first failure against every mutant" 0 \
  "$(grep -LE '^FAILED \((failures|errors)=1\)$' "$work"/mutants/*.out | wc -l | tr -d ' ')"
# ...and passes against the tool itself, so the failures above are the mutants'
python3 "$REPO_ROOT/scripts/ci/js_quality_ratchet_test.py" > "$work/out" 2>&1
check "js_quality_ratchet_test.py passes against the tool itself" 0 "$?"
spec_summary
