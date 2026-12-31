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

## Why no full run finished (2026-12-31, run 52637982434)

Dispatched 2026-12-29 23:35Z; after 35 h, 12 of 20 rows done. Three causes, each measured unless marked:

- **Rows past their ceiling.** common's one row took 323 of its 360 minutes (method pass 139 min, operator pass 182 min;
  8869 operator mutants, 41 Timeouts holding 46% of the row's 352 runner-minutes, 236-245 s each). web and worker never
  finished a row in any of the 35 listed runs (worker is 45 thousand lines against common's 36), and a killed row writes no
  report, so the gate could never read every module. Fixed: common, scrapers, web and worker are sharded 3, 2, 2 and 4
  (`SHARDED_MODULES`, pinned in `mutation-shards.tsv`), each shard an equal share of its module's source bytes.
- **Idle gaps, 8.4 h of the first 33 h.** ci-runner's scheduler journal for the longest, 19:48 -> 23:36Z: `STARVED measure:
  ... held by cpu` (the measure cpuset busy past `cpu_start_below`) and `held by bitcashier saturated`, alternating, the
  whole gap. In every gap other `movies-measure` jobs ran (Library parity, Ratchets results, Mutation of changed files,
  Record scrape fixtures), and this run's rows carried no `movies-run-<id>` pin (dispatched before the pin landed), so a
  freed runner went to whichever job GitHub picked. Runs dispatched since carry the pin, oldest run first; the CPU and
  bitcashier holds are the host's policy (its config lives with the bitcashier infrastructure), not this workflow's.
- **The lost row.** `mutation (http)` lost its runner at 04:15Z on 12-30: the scheduler's own runners all vanished between
  its 04:15:18 and 04:15:48 ticks (`ours [...]` -> `ours []`, `stop []`), with the host at 18 of 32 cores busy and no OOM
  line, 34 min after the host booted; inferred: a host-side restart of the runner containers, not CPU overload. agentctl
  reruns a lost job, but read only each workflow's newest decided run, which a one-row dispatch created later always is.
  Fixed in agentctl: a red run on main updated in the last 6 h is read for lost jobs too.

- **Fixed movies-side 2026-12-31:** `mutation-changed.yml` yields while a Code reports run is queued or running (under 48 h old): plan prints `yield=true`, the mutation job is skipped, a `yielded` job marks the run, `newest_covered` ignores yielded runs so the next pass's range covers everything since, and Code reports' completion triggers that pass. Measured last 7 days: 60 runs (34 success, 19 cancelled, 7 failure), ~3380 run-minutes. Library parity, Ratchets results and Record scrape fixtures are untouched (each is a per-sha result; a scheduler-side priority for the full run is the host's policy).

probe: `gh api repos/<o>/<r>/actions/runs/<id>/jobs` (row times, runner names, labels); `journalctl -u movies-runner-scheduler` on ci-runner (STARVED lines)
base: 2026-12-31, run 52637982434: 12 of 20 rows in 35 h, rows serial 7 min to 5.4 h, gaps 8.4 h, one row lost, no full run ever complete
after: not yet measured (the next full run, 26 rows)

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

## Fork 1.1.2-bitcashier.12: per-test coverage runs each test alone (2026-12-30)

**Why `.11`'s perTest lost 3 kills.** A local run over the three lines (fork built with a log of every test event of a
mutant's run) showed the cause per mutant:

- `FamilyScope.scala:84` (`false`, `stating.isEmpty`, `!=`): FamilyScopeSpec's suite-level `scope` memoizes the pooled
  score. Its test "carry each film's place..." filled the memo, covering line 84; the next test, "A cluster's pooled
  score should read a feed's copied original title...", read the memo and is the killer, but never ran line 84 itself, so
  `.11` did not credit it and a mutant's run left it out. Fixed in the fork (below).
- `ObservationReads.scala:67` `true`: its killer ("file nothing, allocating nothing") was selected and ran. That test's
  allocation budget catches the mutant only while the JIT has not removed the filing's closures: it was Killed and
  Survived in two local runs of the same build. Fixed in movies (`a6d7f25d8d`): a test counting the readers map's filings.
- `ObservationReads.scala:154` `true` (and `:167` `false` below): equivalent mutants (`Set - x` / `Set + x` already
  answer the set itself when nothing changes). Their "killer", "an index of searches alone", failed on
  `ObservationReads.Untracked.trackedKeys shouldBe empty`: `Untracked` is one object for the whole JVM, the test-runner JVM
  outlives a mutant, and an earlier mutant that made it keep a search left keys in it. Fixed in movies (`9dea9f4dd3`): the
  test asserts the no-op reading it hands out. Both now survive in every mode: equivalent, so they are a rewrite of
  `Readers.remove` / `Asked.add` to the bare `-` / `+` (identity code, left to an identity lane).

**The fork's fix** (`89711a57`): in perTest the initial run lists a ScalaTest suite's tests and runs each as its own
task, its own instance of the suite, so a test is credited with everything it needs alone. A file whose tests do not all
pass alone, or that cannot be listed, runs whole and is covered as a whole file. Each tested mutant's time now goes to
`target/stryker4s-report/mutant-timings.tsv` (`09f27876`).

**identity-2of12, main `c0ea81e4a9`, fork `.12`, 2 test-runners, compile kept, back to back on the same runner lane:**

| | defaults (run 52613703559) | `coverage-analysis=perTest` (52613754367) |
|---|---|---|
| mutant phase | 60.5 min | 58.2 min |
| runner time in mutants (sum of `elapsed_ms`) | 120.3 min | 116.2 min |
| of it Survived / Killed / Timeout | 77.2 / 11.4 / 31.7 min | 80.9 / 9.0 / 26.3 min |
| statuses | 708 Killed, 92 Survived, 6 Timeout | 707 Killed, 93 Survived, 6 Timeout |

One status differs: `ObservationReads.scala:167` `false`, Killed by the polluted `Untracked` above under the defaults,
Survived under perTest -- the equivalent mutant's right answer, and the test that made it differ is fixed. The FamilyScope
three are Killed in both. Against `.11`'s defaults (52522408347, main `04123e7319`) the defaults differ in the same two
`ObservationReads` equivalents only.

probe: `report.json` statuses of the runs' `mutation-report-identity-2of12` artifacts compared by location, mutator and replacement; "Mutation run finished! Took" in their `mutation-report.log`; `mutant-timings.tsv` summed by status
base: 2026-12-29 run 52613703559 (defaults), 60.5 min, 120.3 runner-min
after: 2026-12-30 run 52613754367 (perTest), 58.2 min, 116.2 runner-min, 1 status differs (the equivalent `:167`, explained above)

perTest cuts little here, about 4%: Survived mutants take two thirds of the runner time and still run all their covering
tests (FamilyScope's 22 survivors each run about 1000 resolver tests), and a Killed mutant already stops at its first
failing test, killer first. The 17% of `.11`'s pair was mostly the global timeout: 4.0 min there against 12.6.

**The 15 extra Timeouts of `.11`'s pair** are the global timeout, not perTest: it is 2 x the initial run's net time + 5 s,
and the net time varies 3x between runners (6 min 15 s in 52522408347, 1 min 58 s in 52522420642, 2 min 35 s and 2 min 8 s
in this pair), while a slow mutant's own tests take the same: a Survived mutant ran up to 286 s (FamilyClosure.scala:70,
2.46x its covering tests' 116 s). Under a 4-minute timeout those became Timeouts, under 12.6 minutes they finished.

## Per-mutant timeout: the bound measured, the comparison not yet run (2026-12-30)

`mutant-timings.tsv` of run 52613703559 (defaults, 806 mutants) gives each mutant's time beside `expected_ms`, its covering
tests' summed initial-run time. The slowest Survived mutant took 2.46x its expected time (FamilyClosure.scala:70, 286 s
against 116 s); every Killed one took at most 1.5x + 2.4 s. A factor of 2 would need a 53 s constant to keep every
Survived mutant Survived, a factor of 3 needs none, so `--timeout-scope per-mutant` sets `strykerTimeoutFactor := 3.0`
(6511c91569; opt-in, `global` stays the default).

Of the 6 Timeouts, FamilyClosure :60 and :61 expect 116 s, so their limit stays near the global one; ObservationReads.scala
:83 and :89 expect 2.9 s and ran the whole 316 s global limit: per-mutant ends them at about 9 s, about 10 of 120.3 runner-minutes.

probe: `mutant-timings.tsv` of a `--timeout-scope per-mutant` identity-2of12 run against run 52613703559's, by status and `elapsed_ms`
base: 2026-12-29 run 52613703559 (global timeout 5 min 15 s), 60.5 min, 120.3 runner-min, 6 Timeout
after: not yet measured -- run 52631079443 (per-mutant, factor 3) lost its runner twice on ci-runner (attempt 1 at 46 min, attempt 2 at 21 min, beside the full run's `mutation (http)` lost the same minute), so no full-shard comparison exists and the default stays `global`

## Per-mutant timeout: the constant floor measured (2026-12-30)

The per-mutant bound is `factor x expected_ms + 5 s` (never past the global timeout). Both identity-2of12 `mutant-timings.tsv`
files available (default run 52613703559 and perTest run 52613754367, 806 mutants each, 708 / 707 Killed, 92 / 93 Survived,
6 Timeout) say which constant keeps every Killed and Survived mutant under the bound, per factor (`elapsed_ms - factor x
expected_ms`, the largest of the Killed and Survived rows):

| factor | constant needed, run 52613703559 | constant needed, run 52613754367 |
|---|---|---|
| 2 | 53.0 s (FamilyClosure.scala:70) | 64.1 s |
| 3 | 2.03 s (NumeralMeasures.scala:44, 2767 ms against 246 expected: the first mutant's cold JVM) | 0.025 s |
| 4 | 1.78 s | 0.020 s |

So the floor is **factor 3, constant 5 s**, which the fork already has: it needs at most 2.03 s, a 2.5x margin, and the
second run needs 25 ms. Factor 2 would need 53-64 s of constant, which no fast mutant should carry. The largest ratio among Killed and Survived rows here is 24x (ObservationReads.scala:120, 554 ms against 23 ms), 
which the 5 s constant holds with 9x to spare. The 6 Timeouts are the same mutants in both runs (ObservationReads :83 and :89,
FamilyClosure :60 and :61); their per-mutant bound is 3 x 2.9 s + 5 s = 13.8 s and, for FamilyClosure, above the global one.
No constant-floor knob is needed in the fork.

probe: python3 over both runs' `target/stryker4s-report/mutant-timings.tsv`, max of `elapsed_ms - factor x expected_ms` over Killed and Survived rows
base: 2026-12-30 runs 52613703559 and 52613754367, factor 3 needs 2029 ms and 25 ms of constant against the fork's 5000 ms
after: 2026-12-30 run 52702811485 (`timeout-scope=per-mutant`, otherwise defaults, fork .12, head f7b11f5764), mutation job 71 min wall, stryker 52.8 min against 60.5 min of the default run; 806 mutants matched one to one, 805 statuses identical, 6 Timeout both (the same mutants: ObservationReads :83 / :89 now end at 14 s, not 316 s; FamilyClosure :60 / :61 at 249 s), no Killed or Survived mutant became Timeout; the one difference is ObservationReads.scala:167 `false` Killed -> Survived, the equivalent mutant the perTest section above explains (2.0 s, a Survived verdict, no timeout). Not the default: the counter-evidence below falsified it.

**Counter-evidence: the constant depends on the code, so it is not global (2026-12-30).** `timeout-scope` stays off. On a
sibling repository's shard of HTTP-client code, the same bound turned 4 Survived mutants into Timeouts, and a Timeout counts as
detected, so the gate would lose those survivors: a slow-failing path waits out its client's own timeout, far past 3x the covering
tests' initial time plus the constant. Its figures are that repository's and are not repeated here.

The next test is a same-commit A/B (defaults vs per-mutant, one dispatch pair) on a movies shard that makes HTTP calls (the http
module or a scraper shard); any Survived -> Timeout fails it, and a turn-on, if any, is per module from its own timings.

## Batching mutants: not built (2026-12-30)

Design: switch several mutants on in one test run when their covering test sets are disjoint, run the union of those
tests, and when a run fails, split the batch to learn which mutant a failure belongs to. The blocker is the measured gain.
In run 52613703559 the smallest mutant run took 3 ms and the tenth percentile 5 ms, so the per-run overhead batching
removes is a few milliseconds a mutant, about 4 s over the shard's 806. The time is in Survived mutants re-running tests
other mutants share (FamilyScope's 22 survivors each run about 1000 resolver tests); batching those needs overlapping test
sets, where two active mutants can mask or cause each other's failure, so a batch's Survived verdict is no longer each
mutant's. Under "no status may change" that gain is out of reach, and the disjoint gain is too small to build for.

probe: `elapsed_ms` of run 52613703559's `mutant-timings.tsv`, its minimum and 10th percentile, times the mutant count
base: 2026-12-29 run 52613703559, 3 ms minimum, 5 ms p10, 806 mutants
after: not built

## Defaults, 2026-12-31: the kept compile on, every other speedup off

The weekly full run 52637982434 (main `3d12fda9c5`, fork `.12`, every speedup at its default: 2 test-runners, fresh compile,
perTestFile, source order, global timeout) ran its rows one at a time and had done 11 of 20 after 29 h. Where the time goes, from
its `mutant-timings.tsv` files (runner-minutes, summed over the 2 test-runners) and its step times:

| row | mutants | method pass | operator pass | runner-min in mutants: Killed / Survived / Timeout |
|---|---|---|---|---|
| base | 355 | 1 min | 3 min | 0 / 0 / 4 (23 Timeouts at an 11 s global) |
| common | 4508 | 138 min | 181 min | 146 / 42 / 163 (41 Timeouts at 245 s) |
| identity-1of12 | 932 | 33 min | 150 min | 64 / 152 / 65 |
| identity-2of12 | 887 | 10 min | 50 min | 8 / 59 / 25 |
| identity-3of12 | 987 | 6 min | 100 min | 19 / 137 / 36 |
| identity-4of12 | 611 | 25 min | 58 min | 8 / 30 / 64 |
| identity-5of12 | 847 | 16 min | 78 min | 19 / 104 / 17 |
| identity-6of12 | 912 | 9 min | 135 min | 21 / 192 / 48 |

So the time is Survived mutants running every covering test, and Timeouts waiting out the global bound -- what the
per-mutant timeout aims at. Each speedup, judged by the rule above (every mutant's status unchanged against a default run):

**Per-mutant timeout: REJECTED by the full run's own timings.** Replaying the bound (`3 x expected_ms + 5 s`, never past the
row's global timeout) over each row's `mutant-timings.tsv`, a Killed, Survived or RuntimeError mutant slower than its bound
would have become a Timeout:

| row | runner-min saved | Survived -> Timeout | Killed / RuntimeError -> Timeout | factor needed for no change |
|---|---|---|---|---|
| base | 39% | 0 | 3 | 13.4 |
| common | 43% | 1 | 83 | 2490 (ManagedResources.scala:66 killed after 60 s, 493 ms expected) |
| identity-1of12 | 12% | 0 | 0 | 2.8 (CreditRelation.scala:94 needs the whole 5 s constant) |
| identity-2of12 | 9% | 0 | 0 | 1.2 |
| identity-3of12 | 0% | 4 | 2 | 6.2 |
| identity-4of12 | 55% | 0 | 2 | 25.7 |
| identity-5of12 | 0% | 2 | 2 | 4.6 |
| identity-6of12 | 1% | 3 | 3 | 21.3 |

Ten Survived mutants would read as detected, so the bound is off everywhere; where a factor would keep every status it saves
nothing (identity-3, -5, -6: their Timeouts' covering tests already run near the global bound). identity-2of12 is the one row
with both a saving and margin, 9%, about 5 min of a 1 h row: not worth a per-row setting.
probe: each row's `mutant-timings.tsv` from full run 52637982434's artifacts (`gh run download 52637982434 -p 'mutation-report-*'`), the bound `3 x expected_ms + 5 s` replayed per mutant against its status; base: 2026-12-31, run 52637982434, the table above.

**perTest coverage: off.** Its one pair (above) saved 4% of runner time, inside the noise between two default runs of the same
shard (91.5 runner-min in the full run, 120.3 in 52613703559, 806 mutants each), and its initial run, each test alone, is
unmeasured on the Mongo-backed rows (web, worker), where a suite's fixture would start once a test.

**Longest-first order: off.** Never measured alone; it only reorders the mutants, so its bound is the last test-runner's tail,
one mutant's time (at most the global timeout, 4-7 min a row).

**4 test-runners: off** (rejected above: 33 Survived became Timeout on the runner's 4 cores).

**Kept compile: ON** (`compile` empty or `kept`; `fresh` turns it off). The operator pass reuses the method pass's mutated compile
instead of recompiling the module (295 of identity's sources recompiled fresh, 23 kept). Statuses against the fresh default run:

- identity-2of12, 887 mutants: full run 52637982434 (fresh) against 52702811485 (kept, head `f7b11f5764`): 886 identical, the
  Timeout set the same 6. The one difference, `ObservationReads.scala:154` `true` Killed -> Survived, is the equivalent mutant
  whose kill came from the polluted `Untracked` index (above); the test fix `9dea9f4dd3` landed between the two commits. (52702811485
  also had the per-mutant timeout on; it turned no mutant into a Timeout, so its statuses are the kept compile's.)
