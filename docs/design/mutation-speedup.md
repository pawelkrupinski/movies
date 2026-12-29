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

## Narrowed specs, a kept mutated compile, more test-runners (2026-12-29)

Landed in `4df2fd29a3`..`f5bd603e32`, each opt-in at first. A change is adopted only when its run agrees with the run
without it on the same commit and range, mutant for mutant (location, mutator, replacement, status).

**Per-landing run (`mutation-changed.yml`), range `84bc7cb8b9~1..84bc7cb8b9`** (PopulationMonotonicity.scala and its
spec; identity, 17 mutants; movies-measure runners):

| | baseline (run 52450709838) | narrow-tests + compile kept, cold cache (52453573916) | the same, cache warm (52459803985) |
|---|---|---|---|
| statuses | 17 Killed | 17 Killed, identical | 17 Killed, identical |
| specs in the initial run | every identity spec | 1 (the earlier report's coverage of the file, plus the changed spec) | 1 |
| mutated compile (main / test sources) | 295 / 326 | 295 / 326 | 4 / 6 |
| initial test run | 452 s | 3 s | under 14 s |
| sbt, start to the result | 643 s | 240 s | 140 s |

Both are on by default since this section's commit; a dispatch with `narrow-tests=no` or `compile=fresh` turns one
off. Narrowing needs an operator report of the file's shard: a file no earlier report covers runs every spec (the
step summary's `specs run:` line says which). The cold-cache run shows narrowing alone; the warm one the compile.

**Weekly row (`code-reports.yml`), `identity-2of12`, main `f5bd603e32`, 887 mutants:**

| | 2 test-runners, fresh compile (run 52445120944) | 4 test-runners, compile kept (52458939704) |
|---|---|---|
| mutant phase | 72.5 min | 56.2 min |
| statuses | 694 Killed, 103 Survived, 9 Timeout, 4 NoCoverage, 77 Ignored | 696 Killed, 71 Survived, 39 Timeout, 4 NoCoverage, 77 Ignored |
| mutated main compile | 295 sources | 23 sources |

The 4-runner run DISAGREES with the baseline on 39 mutants: 33 Survived became Timeout (a mutant's tests, slowed by
four JVMs on the runner's 4 cores, passed the global timeout of 3 min 16 s), 1 Killed became Survived, 2 Survived
became Killed, 2 Timeout Survived and 1 Timeout Killed. So 4 test-runners is NOT adopted: code-reports stays at 2
(`test-runners` input).

The compile alone, 2 test-runners with compile kept (run 52469695646, the cache of 52458939704): 23 main sources
compiled, mutant phase 77.2 min (runner noise against 72.5: the initial run's net time was 3 min 39 s against 2 min
6 s), and 4 statuses differ from the baseline: 3 Timeouts became Survived (2) or Killed (1), and
`ObservationReads.scala:81` `if readers.get(key) eq held` replaced by `true` was Killed in the baseline (by "an index of
searches alone should keep a search's keys, ...") and Survived in both kept runs. That replacement differs only when
a concurrent remove races the add, so its kill is a race the test catches only sometimes, not a stale compile (the
file's 30 other mutants agree). Finding for the identity tests: that mutant needs a deterministic test (a fake map
whose `get` answers another holder once). The kept compile is adopted for the weekly row only by its `compile` input.

probe: the step summaries and `report.json` statuses of the runs above (`gh run download <id>`), and the stamped sbt log lines of each run's artifact
base: 2026-12-29 run 52450709838, 643 s of sbt, 17 Killed; run 52445120944, 72.5 min mutant phase, 887 mutants
after: 2026-12-29 run 52459803985, 140 s, 17 Killed identical; run 52458939704, 56.2 min but 39 statuses differ (rejected); run 52469695646, 23 sources compiled, 4 statuses differ (3 timeouts, 1 racy kill)

## The kept compile's cache entries are pruned (2026-12-29)

`mutation-changed.yml` saved the kept mutated compile with `actions/cache@v5` under `stryker4s-compile-<os>-<run id>`: a new
entry of 15 MB every run in the repository's 10 GB Actions cache, which GitHub evicts least-recently-used, Main's sbt target
caches among the victims.

probe: `gh cache list --key stryker4s-compile- -L 100 --json key,sizeInBytes,createdAt` (and without `--key` for the repository)
base: 2026-12-29 before landing: repository 86 entries, 7810 MB; 2 stryker4s-compile entries, 31.7 MB (92 entries, 8.66 GB earlier the same day)
after: 2026-12-29 run 52522394746 (dispatched on the landed workflow): saved a third entry, then pruned to 2 entries, 31.9 MB (the oldest, 52453573916, deleted); sizes 15.8 and 16.1 MB

The workflow now restores with `actions/cache/restore` (the same `restore-keys` prefix finds the latest entry), stores with
the cache action's own store step, then `scripts/ci/prune_stryker_cache.py` removes every `stryker4s-compile-<os>-` entry past the latest 2
that is also older than the one just stored, so a concurrent run's fresher entry is never removed (the job alone holds
`actions: write`). `scripts/ci/prune_stryker_cache_test.py` holds it over `InMemoryGh`.

## The fork's 1.1.2-bitcashier.11 settings (2026-12-29): per-test coverage and longest-first, both REJECTED

Movies took `.11` in `fe7ac9a6d1`, both settings dispatch inputs, off by default. Judged on `identity-2of12`, main
`04123e7319`, 887 mutants, 2 test-runners, compile kept, against the run without them on the same commit:

| | `.11` defaults (run 52522408347) | `coverage-analysis=perTest`, `mutant-order=longest-first` (52522420642) |
|---|---|---|
| mutant phase | 110.3 min | 91.4 min |
| statuses | 708 Killed, 92 Survived, 6 Timeout, 4 NoCoverage, 77 Ignored | 700 Killed, 85 Survived, 21 Timeout, 4 NoCoverage, 77 Ignored |

18 statuses differ: 10 Survived and 5 Killed became Timeout, and 3 Killed became Survived (`FamilyScope.scala:84`,
`ObservationReads.scala:67` and `:154`, ConditionalExpression) -- their killing tests were not among the tests
per-test coverage recorded for them (state shared across a suite's tests, or work a test leaves running). So neither
is adopted; both stay off. The per-landing range `84bc7cb8b9` agreed (17 of 17 Killed, run 52522394746), too small to
show it. The timeouts follow the initial run's net time, 1 min 58 s here against 6 min 15 s.

probe: `report.json` statuses of the two runs' `mutation-report-identity-2of12` artifacts, compared by location, mutator and replacement
base: 2026-12-29 run 52522408347, 110.3 min, 708 Killed
after: 2026-12-29 run 52522420642, 91.4 min, 18 statuses differ (rejected)
