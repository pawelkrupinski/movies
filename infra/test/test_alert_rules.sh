#!/usr/bin/env bash
# THE ALERTING RULES, ASKED WHETHER THEY MEAN WHAT THEY SAY.
#
# Two different questions, and only the first one was ever being asked -- by Prometheus itself, at
# load time, on the host, after a deploy:
#
#   check rules  does the file PARSE and is every expression valid PromQL. A malformed rule file is
#                refused wholesale, so one typo takes every rule in it -- including the rules about
#                the thing that is on fire -- off the air at once.
#   test rules   does the expression FIRE WHEN IT SHOULD, and stay silent when it should not. This
#                is the question nothing was asking, and `MongodNoPrimary` is why it now is: it was
#                `max(state == 1) or vector(0)`, valid PromQL, parsed happily, loaded happily, and
#                fired continuously against a healthy replica set because AN ALERTING EXPRESSION
#                FIRES ON THE PRESENCE OF A SAMPLE RATHER THAN ON ITS TRUTH. Reading it does not
#                help -- it reads like a question. Feeding it a series does.
#
# Only files under test/alert-rules/ are executed, so a rule group with no test is not a failure
# here; the point is that the ones with tests are pinned. `promtool` comes from PATH when it is
# there and from nixpkgs otherwise, because bin/check already requires nix for every host it
# evaluates and a checker that quietly skips itself is the failure mode this whole directory is
# written against.
set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
infra="$(cd "$here/.." && pwd)"

# RESOLVED ONCE, ONTO PATH, AND FROM THE FLEET'S OWN NIXPKGS. Two things were wrong with wrapping
# this in a function that ran `nix shell` per call, and test_alertmanager.sh had both:
#
#   - EVERY invocation re-resolved the flake. This script calls promtool a few dozen times across
#     fourteen rule files, which is most of the eight minutes it takes in CI.
#   - A bare `nixpkgs#…` resolves through the flake REGISTRY, which is unstable, while the fleet
#     runs what infra/flake.lock pins. That validates the rules against a different promtool from
#     the one production loads them with, and lets an unrelated change on the unstable side turn
#     `main` red — which, since the `stage` job has `needs: evaluate`, also stops every host in
#     the fleet receiving closures.
#
# `prometheus.cli` AND NOT `prometheus`: the server package ships `prometheus` and `migrate` only;
# promtool lives in the split `cli` output, and asking for the wrong one fails with "unable to
# execute 'promtool'" long after the download.
if ! command -v promtool >/dev/null 2>&1; then
  if command -v nix >/dev/null 2>&1; then
    promtool_pkg="$(nix --extra-experimental-features 'nix-command flakes' \
      build --no-link --print-out-paths --inputs-from "$infra" 'nixpkgs#prometheus.cli' 2>/dev/null)"
    if [ -z "$promtool_pkg" ] || [ ! -x "$promtool_pkg/bin/promtool" ]; then
      echo "  FAILED could not obtain promtool from the pinned nixpkgs, so the rules were not checked."
      exit 1
    fi
    PATH="$promtool_pkg/bin:$PATH"
  else
    echo "  FAILED neither promtool nor nix is on PATH, so the alerting rules were not checked."
    exit 1
  fi
fi

failed=0

# ── THE THREE LISTS THAT MUST AGREE ───────────────────────────────────────────────────────────────
# A rule file has to be named in THREE places to actually alert: it must exist on disk, be in
# `ruleNames` in nix/modules/roles/prometheus-targets.nix (which INSTALLS it into /etc), and be in
# `rule_files` in nix/files/monitoring/prometheus.yaml (which makes Prometheus LOAD it).
#
# Miss the third and the failure is SILENT AND TOTAL: the file ships, `promtool` is perfectly happy
# with it, Prometheus starts clean with no error in the log -- and the group is simply not there, so
# the alerts never fire. Nothing anywhere says so.
#
# That is not hypothetical. `jvm-heap.rules` was added to `ruleNames` and to the repository on
# 2026-09-03 and NOT to `rule_files`; it reached /etc/prometheus/rules/ on the very next fleet
# apply, Prometheus reloaded without complaint, and the alert it exists for could never have fired.
# It was caught by asking the running Prometheus which groups it had, which is not a check anyone
# should have to remember to run. prometheus.nix already said this guard "does not have yet and
# should" -- this is it.
set -o pipefail
nix_module="$infra/nix/modules/roles/prometheus-targets.nix"
prom_yaml="$infra/nix/files/monitoring/prometheus.yaml"

# `ruleNames` entries are bare quoted names; take only the ones inside that list.
installed="$(sed -n '/^  ruleNames = \[/,/^  \];/p' "$nix_module" | grep -oE '"[a-z0-9-]+"' | tr -d '"' | sort -u)"
# `rule_files` entries are quoted absolute paths ending in .rules.
loaded="$(sed -n '/^rule_files:/,/^$/p' "$prom_yaml" | grep -oE '/etc/prometheus/rules/[a-z0-9-]+\.rules' | sed 's|.*/||; s|\.rules$||' | sort -u)"
present="$(ls "$infra"/nix/files/monitoring/rules/*.rules 2>/dev/null | sed 's|.*/||; s|\.rules$||' | sort -u)"

if [ "$installed" = "$loaded" ] && [ "$installed" = "$present" ]; then
  echo "  ok  every rule file is on disk, installed by ruleNames and loaded by rule_files"
else
  echo "  FAILED the rule-file lists disagree -- an alert in only some of them never fires."
  echo "         on disk (nix/files/monitoring/rules/):"; echo "$present"   | sed 's/^/           /'
  echo "         installed (prometheus-targets.nix ruleNames):";  echo "$installed" | sed 's/^/           /'
  echo "         loaded (prometheus.yaml rule_files):";   echo "$loaded"    | sed 's/^/           /'
  failed=1
fi

for rules in "$infra"/nix/files/monitoring/rules/*.rules; do
  [ -e "$rules" ] || continue
  if out="$(promtool check rules "$rules" 2>&1)"; then
    echo "  ok  $(basename "$rules") parses"
  else
    echo "  FAILED $(basename "$rules")"
    echo "$out" | sed 's/^/         /'
    failed=1
  fi
done

for suite in "$here"/alert-rules/*.yml; do
  [ -e "$suite" ] || continue
  if out="$(cd "$(dirname "$suite")" && promtool test rules "$(basename "$suite")" 2>&1)"; then
    echo "  ok  $(basename "$suite") -- every case behaves"
  else
    echo "  FAILED $(basename "$suite")"
    echo "$out" | sed 's/^/         /'
    failed=1
  fi
done

# ── WHAT THE SUITES COVER, AND WHAT THE MATCHERS MATCH ─────────────────────────────────────────────
# The loop above asks each case whether it passes; these ask whether the cases that exist are the
# ones that matter (every alert has a firing and a quiet case; a long hold over a worker gauge
# rides out a restart) and whether every label matcher, here and on the dashboards, names the
# label values the fleet really produces (test_label_shapes.py, against label-values.json), and
# whether every metric name they read exists (test_metric_names.py, against metric-names.json), and
# whether every alert name is defined once across the rule files (test_alert_rule_names.py), and
# whether no rule sorts a day or more of a recording's raw samples (test_alert_rule_costs.py).
for check in test_alert_rule_coverage.py test_alert_rule_names.py test_alert_rule_costs.py test_label_shapes.py test_metric_names.py; do
  if out="$(python3 "$here/$check" 2>&1)"; then
    echo "  ok  $check"
    # A check may pass with a warning (a stale snapshot): surface its GitHub annotation.
    grep '^::warning' <<<"$out" || true
  else
    echo "  FAILED $check"
    echo "$out" | sed 's/^/         /'
    failed=1
  fi
done

exit "$failed"
