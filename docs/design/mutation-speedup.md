# Mutation speedup: line ranges and the method-level first pass

The owner asked on 2026-12-28 for cheap passes before the full mutation run (global CLAUDE.md, "Mutation testing").
Two changes landed on main for it. Neither is a gate, and the full operator run still decides.

- `d220f89b7a`: stryker4s fork `1.1.2-bitcashier.10`. `mutation-changed.yml` (via `scripts/mutation_changed.py`) now gives
  Stryker the changed LINE RANGES of each file (`path:a-b`, read from the `git diff -U0` hunks), not whole files.
- `0e516dec9f`: `code-reports.yml` runs a method-level pass (`mutation-level = method`, one mutant per method body)
  before each row's operator pass. Its unkilled methods (Survived and NoCoverage) go to the artifact
  `method-level-report-<row>` as `worklist.tsv`. The report never feeds the surviving-mutants gate.

## Measured gains (2026-12-29)

**Line ranges against whole files** (`mutation-changed.yml`, range `ec09263df8..3a94405e44`, one production file
`TitleTextMeasures.scala` with +6/-2 lines changed; both runs on the movies-measure runner):

| | whole file (run 52350484480, fork before `.10`) | line ranges (run 52430957387, fork `.10`) |
|---|---|---|
| mutants | 167 (111 killed, 56 ignored, 0 survived) | 3 (3 killed) |
| Stryker step | 6.4 min | 6.1 min |
| whole mutation job | 7.8 min | 7.6 min |

Mutants fall 56x. Wall time barely moves: for a small range the job is dominated by the fixed cost (sbt setup 55 s,
compile and the one initial test run), not by the mutants. The gain is in the report (3 mutants to read, not 167)
and in large files, where a one-line change used to mutate every method.

**Method pass against operator pass** (`code-reports.yml` run 52398299726, row `identity-2of12`, 25 files in the
operator report; step times from the job):

| | method-level first pass | operator pass |
|---|---|---|
| mutants | 317 (235 killed, 62 ignored, 13 survived, 7 no coverage) | 887 (693 killed, 61 ignored, 106 survived, 20 no coverage, 7 timeout) |
| wall time | 12.2 min | 71.3 min |

The method worklist holds 20 unkilled methods (13 + 7) in 7 files. The pass costs 17% of the operator pass's time
and 36% of its mutants, and it names the methods to look at first. That is ranked work, not a saving of the operator
run: the full run still follows.

probe: `gh run view <id> --json jobs` (step start and end times) and the `report.json` status counts of the run's artifacts
base: 2026-12-28 run 52350484480, 167 mutants, 6.4 min Stryker step (whole files)
after: 2026-12-29 run 52430957387, 3 mutants, 6.1 min Stryker step (line ranges); run 52398299726, method pass 12.2 min and 317 mutants against operator pass 71.3 min and 887 mutants, worklist 20 methods

Single runs on one range and one shard: the figures are a first reading, not a distribution. The tests of both
tools pass (`scripts/run-script-tests --changed d220f89b7a~2`: 66 of 66, including `mutation_changed_test.py` and
`code_reports_test.py`).
