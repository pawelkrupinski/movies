#!/usr/bin/env bash
# script-test-width: 4 (its mutants run 4 at a time: scripts/run-script-tests charges the run its extra cores)
# THE CODE-QUALITY RATCHETS HOLD, proved by mutation: each mutant below is quality_ratchet.py with ONE check taken out,
# and quality_ratchet_test.py must FAIL against every one -- a check whose removal no test notices could silently stop
# working and let complexity, length or duplication grow unreviewed. Each mutant is applied by exact text; a mutant
# whose text is no longer in the tool exactly once fails this test too (the tool changed: re-aim the mutant at the new
# check). A mutant named `baseline_ratchet.py: ...` mutates the shared library's engine the tool imports (the violations,
# growth, limits and rename credit: ratchets.baseline_ratchet, renames, git_renames; the attribution rule is the library's
# too), each mutant in a directory of its own beside its own copy of the package ($RATCHETS_LIBRARY_PYTHON, ratchets_path.py).
# Row parsing is the engine's (baseline_ratchet.parse_rows), mutated by the library's test_js_gate_mutation.py (the JS gate's).
set -uo pipefail
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
. "$REPO_ROOT/scripts/shell-spec.sh"
printf '\033[36m▸\033[0m quality_ratchet.py, mutated\n'
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
# the suite every mutant and the clean run take (overridable: quality_ratchet_mutation_progress_test.py stands a slow one in)
RATCHET_SUITE="${QUALITY_RATCHET_SUITE:-$REPO_ROOT/scripts/ci/quality_ratchet_test.py}"

# <name> @@ <exact text in the tool> @@ <what replaces it>
mutants=(
  'baseline_ratchet.py: a frozen row rising passes @@ if value > base[key]: @@ if False:'
  'baseline_ratchet.py: a new key past the limit passes @@ elif value > limit and not credited( @@ elif False and not credited('
  'baseline_ratchet.py: the measure'"'"'s limit is not compared @@ if limit_of(current, kind) > limit: @@ if False:'
  'baseline_ratchet.py: a missing limit row passes @@ raise ValueError(f"no `limit @@ return 10**9  # (f"no `limit'
  'baseline_ratchet.py: a raised limit is no growth @@ if old_limit is not None and new_limit > old_limit: @@ if False:'
  'baseline_ratchet.py: an added or raised row is no growth @@ if value > before.get(key, allowed) and not carried( @@ if False and not carried('
  'baseline_ratchet.py: violations never fail @@ violations(spec, current, baseline, renames), spec.hint), @@ [], spec.hint),'
  'baseline_ratchet.py: a move needs no departure @@ if old not in present and moved_key(old, renames) == key and was >= value), None) @@ if moved_key(old, renames) == key and was >= value), None)'
  'baseline_ratchet.py: a move may grow @@ if old not in present and moved_key(old, renames) == key and was >= value), None) @@ if old not in present and moved_key(old, renames) == key), None)'
  'baseline_ratchet.py: a same-named source is a move @@ if old not in present and moved_key(old, renames) == key and was >= value), None) @@ if old not in present and old.rsplit("/", 1)[-1] == key.rsplit("/", 1)[-1] and was >= value), None)'
  'baseline_ratchet.py: a deleted source counts as renamed @@     return renames.get(path) @@     return renames.get(path) or path.replace("a/src/main/scala/", "b/src/main/scala/x/")'
  'baseline_ratchet.py: a move may change the method name @@ if old not in present and moved_key(old, renames) == key and was >= value), None) @@ if old not in present and (moved_key(old, renames) or "").partition(":")[0] == key.partition(":")[0] and was >= value), None)'
  'baseline_ratchet.py: a move is growth @@  and not carried(key, value, before, after, renames)] @@ ]'
  'baseline_ratchet.py: a new row of a spec recording every row passes unrecorded @@ out += [f"{kind} {key} new at {show(value)}" @@ out += [] and [f"{kind} {key} new at {show(value)}"'
  'baseline_ratchet.py: a gone row of a spec recording every row passes unrecorded @@ out += [f"{kind} {key} {show(value)} -> gone" @@ out += [] and [f"{kind} {key} {show(value)} -> gone"'
  'family: a trailer admits a family rise @@ unadmitted=FAMILY_KINDS, whole=True), @@ whole=True),'
  'baseline_ratchet.py: a new family past the limit is admitted as fresh @@ return not moved_family(key, old, new, follows) and score <= @@ return not moved_family(key, old, new, follows) or score <='
  'baseline_ratchet.py: a new family is never admitted @@ if kind not in FAMILY_KINDS or score is None or ("family", key) in old: @@ if True:'
  'family: a renamed root carries nothing @@ return next((fqn_of(path) for path in landed if path), None) @@ return None'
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
  mkdir -p "$work/mutants/$i/library" && cp -R "$REPO_ROOT/vendor/ratchets/python/ratchets" "$work/mutants/$i/library/"
  target="$work/mutants/$i/quality_ratchet.py"
  case "$name" in # the engine: violations, growth, limits, the rename credit, in whichever file of the library holds the text
    "family: a renamed root"*) target="$work/mutants/$i/family_renames.py" ;;
    "baseline_ratchet.py: "*) target=$(grep -l -F -- "$from" "$work/mutants/$i/library/ratchets/"{baseline_ratchet,renames,git_renames}.py | head -1) ;;
  esac
  python3 -I -B - "$target" "$target" "$from" "$to" <<'PY'
import sys
src, dst, frm, to = sys.argv[1:]
text = open(src).read()
n = text.count(frm)
open(dst, "w").write(text.replace(frm, to, 1) if n == 1 else "raise SystemExit(99)  # mutant text not found exactly once\n")
sys.exit(0 if n == 1 else 1)
PY
  check "the mutant '$name' is aimed at exactly one check in the tool" 0 "$?"
done
# a mutant's run stops at its first failing test, all it takes to kill one (the clean run below stays whole), and
# killer_first.py asks the test quality-ratchet-killers.tsv names for it first
# shellcheck disable=SC2016 # expanded by the inner bash
seq 1 "$i" | "$REPO_ROOT/scripts/gov-parallel" --job mutation-tests -P 4 -I{} bash -c 'RATCHETS_LIBRARY_PYTHON="$1/mutants/$2/library" QUALITY_RATCHET_UNDER_TEST="$1/mutants/$2/quality_ratchet.py" python3 "$4" "$3" "$5" "$(cat "$1/mutants/$2.name")" > "$1/mutants/$2.out" 2>&1; echo $? > "$1/mutants/$2.rc"; printf .' \
  _ "$work" {} "$RATCHET_SUITE" \
  "$REPO_ROOT/scripts/lib/harness/killer_first.py" "$REPO_ROOT/scripts/ci/quality-ratchet-killers.tsv"
echo
for n in $(seq 1 "$i"); do
  check "quality_ratchet_test.py fails against the mutant: $(cat "$work/mutants/$n.name")" 1 \
    "$([ "$(cat "$work/mutants/$n.rc" 2> /dev/null)" != 0 ] && echo 1 || echo 0)"
done
# one failing test kills a mutant: each mutant's run stopped at it (-f), so the job stays inside its timeout
# (CiJobNearTimeout, Alert backtest #28: the whole suite against every mutant took 61 min on macOS)
check "quality_ratchet_test.py stopped at the first failure against every mutant" 0 \
  "$(grep -LE '^FAILED \((failures|errors)=1\)$' "$work"/mutants/*.out | wc -l | tr -d ' ')"
# ...and passes against the tool itself, so the failures above are the mutants'
# A dot a test on this run's own output: the whole suite is one process waiting on short git children, a minute or more
# with next to no CPU of its own under load, and run-script-tests' stall watchdog (CPU, a runnable process or a written log)
# ended it STALLED (2026-12-24, laptop load 45). Written output is the progress it can see.
python3 -u "$RATCHET_SUITE" -v 2>&1 | tee "$work/out" | awk '/ \.\.\. /{printf "."; fflush()}'
suite_status=${PIPESTATUS[0]}
echo
check "quality_ratchet_test.py passes against the tool itself" 0 "$suite_status"
# the mutants that took the whole suite: their rows are missing from the table, or name a test that no longer kills them
sed -n 's/^killer: /  record in quality-ratchet-killers.tsv: /p' "$work"/mutants/*.out
spec_summary
