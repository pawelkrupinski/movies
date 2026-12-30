# Identity, measuring and CI: the full rules

`CLAUDE.md`, "Investigating identity, scraper or CI failures", states these in short; this is the whole text. A rule changed here is
changed in `CLAUDE.md` too, in the same commit. Which tool answers which question: the `identity-investigation` skill.

CI runs on GitHub's hosted runners (Main, convergence on main, and since 2026-11-21 the landing check's identity
shards); the rest of the landing check and every measurement run on ci-runner.

## Resolver rules

**Resolver rules** (the owner, 2026-12-04; binding on every identity change, `docs/design/resolver-answer-snapshot.md`
section 7): (R1) **no temporary wrong resolves** -- missing data never produces a take the full data would not: on a gap
the listing keeps its previous take or stays undecided until the data is there, and a change touching gaps proves it with
a test; a listing JOINING a cluster with a settled take is served that take with the whole cluster until the agreement
settles, every listing then changing once (the owner, 2026-12-05: "keep current take for everyone including new one until
it changes"; `StandingTakes`). (R2) **pure and simple**, as "Pure and simple" (Design rules) says: decisions stay pure; a step adding passes, rounds,
allocation or a layer over the old one is redesigned to a simpler shape; where the two conflict, simple wins, and a dropped purity carries that justification in the commit. (R3) **new facts always update identity** (the owner,
2026-12-05: "new facts should always update identity"): a question is keyed by what it asks with, so a new fact (a
director, an original title, a year, an id, a venue's title) is a new question with its own bounded budget, never held
back by an old one's not-found or give-up; a lookup that reads a fact outside a question's key (`ImdbIdQuery`) is
re-asked when it changes (`MergeRetrigger`), and a change adding an input to a lookup adds it to its key or retrigger. **No
arriving fact is missed** (the owner, 2026-12-05: "as a rule never allow a relevant fact arriving to be missed - for it not to
kick off reevaluation"): a change to anything a decision read wakes that decision, unless the decision already read that
exact version -- the change's position on the feed at or below the position its read observed. Only "already seen this
version" suppresses a wake-up, NEVER origin (same round, same asker, same thread): `ObservationReads.changedBy`.

## Writing a workflow (WorkflowPlanSpec)

**Writing a workflow (WorkflowPlanSpec):** inputs, refs, run ids and skip decisions are evaluated in ONE plan job (a
root: `preflight`/`plan`) and every other job reads `needs.<plan>.outputs.<name>`. A step with its own `timeout-minutes` starts `. scripts/ci/bounded-step.sh`
and an `if: always()` `scripts/ci/bounded-step.sh --reap` step precedes whatever runs after it fails: the runner
abandons a timed-out step's processes, it does not end them.

## Tools before tests

Before an ad-hoc test or a full convergence leg (10–90 min), use the local tools that answer in seconds —
`scripts/identity-slice` (`--explain`, `--ref A --ref B`, `--bisect`, `--batch`, `--prod-mirror`),
`scripts/title-trace`, `scripts/venue-replay`, `scripts/recording-diff`, `scripts/listing-history`,
`scripts/label-lookup`, `scripts/identity-ratchet-report`, `scripts/identity-judge-cards`,
`scripts/identity-measure` (whole-corpus; optional before landing, main's convergence runs it after; it judges the same TRANSIENT over
each capture's cold start, `ratchet-transient.tsv` of the takes row's final takes: a listing newly served more than one value is
NOT LANDABLE, served-none growth is flagged),
`scripts/identity-what-if` (a change's model takes over prod's current corpus on the local mirror, base vs head, in minutes,
and its TRANSIENT -- what a cold start serves apply by apply until it settles: a listing newly served more than one value on the
way fails it, `TakeFlips.unsteady`, the rule the drift slices and legs report too --
the mirror's tailer fenced for the run so both sides read one copy;
`scripts/pure-move-check <base>..<head>` first: a pure code move -- files, packages, classes renamed -- owes no what-if,
and its commit says `Pure-Move: verified`),
`scripts/identity-stamp-carry propose <base>..<head>` (a proven-equivalent change keeps the identity stamps, below),
`scripts/identity-refit`. Which tool
answers which question, flags, speed and data sources: `identity-investigation` skill. **Name these tools in every
subagent brief.**

## A proven-equivalent identity change keeps its stamps

**A proven-equivalent identity change keeps its stamps** (the owner, 2026-11-20): the identity stamps (`identity-rules`,
`agreement-rules`, `venue-slot`; `build.sbt`) are the digests of their code, and a moved stamp re-decides every stored
family, verdict or slot on the next worker boot -- unless a row of `test/resources/identity-stamp-carry.tsv`
(`project/StampCarry.scala`) carries the new digest to the deployed one's stamp. `agentctl land` writes the rows by
itself after its rebase (`scripts/land-before-queue` -> `scripts/identity-stamp-carry auto`, a commit of their own in the
same push): each pure-move commit carried by itself, or the whole change by the lane's recorded what-if of its very diff
(whole-corpus by default since 2026-11-20; run it over all five countries). `propose <base>..<head>` writes them by hand
(never edit the table). The pre-push `stampcarry` check proves every
added or changed row again for exactly its base and head (pure-move-check re-run, or the recorded what-if verdict
re-read; both digests rebuilt) and refuses any it cannot -- at the commits the queue's picks rewrote the cited ones into,
found by the range's patch-id (`test/resources/identity-stamp-carry-ranges.tsv`, written with the rows): a rebase over
identity code, main's or a batch's earlier change's, refuses the row. **THE REBASE TRANSFER** (the owner, 2026-12-04: "no
skipped re-resolves when needed"): a what-if proves the commits it ran on, and stands for the rebased ones (land's rebase,
the queue's picks) only when BOTH hold exactly -- the same `git patch-id --stable` of the whole diff, and for EVERY stamp
(`venue-slot` too, though a what-if never carries it) the two bases' raw digests equal, each made by the build itself
(`identity-stamp-carry stamps`), never inferred from paths; `auto` holds the two heads' equal too. Anything else -- an
unreadable digest, an error, any difference -- carries nothing and the stamps bump (fail closed;
`scripts/identity_stamp_carry_transfer.py`, each guard held by its mutation test). **A what-if verdict counts only as PUBLISHED** (the owner,
2026-11-21): each `identity-what-if` run uploads its verdict lines and takes diffs as one asset of the
`identity-what-if-verdicts` release (keyed by head, base, patch-id, countries, tooling hash and run), and `verify` refuses
a committed verdict that is not byte for byte a line of the asset it names, or whose asset is missing. Trust: an upload
takes the repository's write credentials, so this catches an edited committed verdict, not a credential holder's
hand-made asset, and never that the mirror's corpus was prod's. Never carried: a range saying `Identity-Design:`, and
-- for a what-if, which sees today's corpus only -- the drift harness, the title rules, a module's resources or a store
or codec; a what-if never carries `venue-slot`. A PURE MOVE through the drift harness carries (2026-11-21; its
`Drift-Harness-Refactor:` rule is unchanged). A carried stamp means no re-resolve on boot; a bumped one, the partial
re-resolve of what the change can reach.

## An ad-hoc heavy command runs under `scripts/gov-run --job <name> --mem <GB> -- <command>`

**An ad-hoc heavy command runs under `scripts/gov-run --job <name> --mem <GB> -- <command>`** (the owner, 2026-12-06: two `python3
jfr_collapse.py` runs, each loading a whole JFR recording, grew to 199 and 175 GB of footprint and filled the 80 GB swap: a command
that never asks the governor is never charged): so it is charged and sized. agentctl's memory guard ends any agent-descended process past
24 GB of footprint (its ticket's memory when more) or the top consumer while swap is 85% full, and tells you (`agent-ops` skill).

## Heavy identity work runs on CI, not the laptop

**Heavy identity work runs on CI, not the laptop** (the user, 2026-10-21): measure with
`scripts/identity-measure --base X --head Y` (pushes a `measure/<user>/…` branch the run deletes itself); any other
heavy sbt command over a cached recording (a resolve dump, an ablation, a simulation, a replay sweep) with
`scripts/identity-ci-run --recording RUN [--countries …] -- '<sbt command>'`. `scripts/identity-measure-local` and other
local heavy runs are a fallback only, for what the CI route cannot do yet, and they take the machine's shared JVM slots
themselves (`scripts/jvm-gate`, `KINOWO_JVM_SLOTS`, behind `agentctl gov`; there is no `heavy-run` wrapper to call --
the name is the old one); never lower the slot count or bypass the gate, and say so in the report if you use a gate escape hatch.
The governor admits by CPU as well as memory (2026-11-18): every sbt-warm command, what-if and slice request is charged
its job's cores (`agentctl gov status` shows them), so a full laptop queues work instead of running it 3-5x slower.
Heavy jobs that are no JVM -- a `run-script-tests` run (and its `--linux` container), each Playwright row of
`page-tests-local`, `backtest-alerts-local`, the mirror's seed -- take a ticket too (`scripts/gov-run --job J [--cores
N] -- <command>`, `scripts/jvm-gate hold`): they wait while the laptop is starved and start by themselves. **Every
parallel fan-out is sized by THE GOVERNED FAN-OUT** (the owner, 2026-11-25: load 103, `gov status` 0 admitted, 43 test
processes ticketless): `scripts/gov-parallel --job J -P N` for `xargs -P`, `scripts/lib/governor/tool_pool.py` governed_workers
for a Python pool, run-script-tests' own pool (`scripts/jvm-gate width`): a ticket charged its width, or under one
already (`AGENTCTL_GOV_WIDTH`: a check's hook, a pool's own workers, which get 1) none and at most that wide, so a
nested runner never waits on its parent. `scripts/design-rules/fanout_lint.py` refuses any other (a network-bound pool takes a
row of `scripts/design-rules/fanout-allow.tsv` saying why). scripts/jvm-gate trusts only `agentctl gov probe`, never agentctl's source. A
whole-module `testUnit` / `<module>/test` and `scripts/fail-before` it would hold go to ci-runner's measure lane by
themselves when that is free (`scripts/ci-sbt`; `--ci` / `--local` decide instead; the proof's verdict is each CI run's
own sbt step, a run with none is no verdict). Narrow `testOnly` runs and compiles stay local.

## Optional: `scripts/identity-landing-check`

**Optional: `scripts/identity-landing-check`** — no longer a merge requirement (2026-10-26: the hook's `identity` area
tests run before the merge, main's CI runs the rest after). For your own confidence on a risky identity change: ONE
verdict, `LANDABLE` or `BLOCKED` with the failing spec, its test and a hint. It runs the measure (`identity-measure --footprint`, falling back to the full measure; `--full` for the landing gate,
`--footprint-only` while iterating) AND, in parallel on CI (one `identity-ci-run` per group; `--local` = sbt-warm, which takes
a JVM slot), exactly the identity specs Main's rows run and the measure never does: every `services.identity.*`
(MatchedTakesLabel, UnmatchedClustersRatchet, IdentitySliceCases), the title-rule golden/examples/mutation specs, the
worker `scripts.*` re-resolves, DocCommentPlacement, the hard-cluster ratchet and convergence, and -- when Main's scope
runs the e2e rows -- FilmScheduleEndToEnd, SearchQueryMarkers, IdentityCutoverEndToEnd. On 2026-10-22 at least six Main
reds were changes `identity-measure` alone had called LANDABLE. Nothing requires its LANDABLE; the hook never runs it.

## Measuring cheaply

**Measuring cheaply** (2026-10-22: measurements averaged 37 min queued + 66 min wall for ~12 min of compute):
- **Let the footprint pick:** without `--countries`, identity-measure measures only the countries the change can move
  (a `services/cinemas/<cc>/` file, a `<cc>` capture, a title-words row's language; shared resolver code reaches all),
  over ONE recording (the pinned pair). It measures the other recordings itself only when that one is LANDABLE and
  takes moved in 2+ countries (cross-country); `--all-recordings` when you need them all at once, `--plan` to see what
  it would run. Don't hand-run three recordings by default.
- **Dispatch and keep working:** `--no-wait`, then `--run <id>` later; it collects as soon as the takes rows end, not
  the run's tail. Never sit idle on a measurement.
- **A repeat request answers from the result cache:** every verdict is stored on the `convergence-fixtures` release
  (`measure-result-<key>.json`, key = head, base, recording, countries, measure mode and the measure tooling's hash),
  so asking the same measurement again -- from any agent or clone -- prints `CACHED verdict of run <id>` in seconds,
  no dispatch (a pinned-pair verdict for 24 h). `--no-cache` forces a run. A `--no-wait` measurement is stored when
  its `--run` collects it.
- **Don't re-measure after an unrelated rebase:** a rebase onto a main that moved only outside the take paths
  (`--take-paths`) is answered by the earlier run (REUSED, no dispatch). Never `--fresh` for that.
- **Batch pushes** (below): each push to main is a ~20-minute run on the same runners the measurements wait for.
- **A title-rule change: `--footprint` first** (it takes a JVM slot itself: it compiles the head's title rules). When the
  change touches only `title-rules.tsv`, `services/titles/rules/` (not `TitleRulePlaceholders.scala`) or
  `services/titles/TitleNormalizer.scala`, it replays every title reading the base's stored resolve made under your rules, in ~1
  minute and no dispatch: all alike is `measure: footprint` LANDABLE, no take can move (a rule refactor, a merge of
  rows that fold alike). Rely on it while iterating; for a whole-corpus verdict use the full measure (no
  `--footprint`) -- optional before landing (2026-10-26), main's convergence runs it after. Anything else -- a matcher, scoring or BillingParse change, no stored trace, a reading that reads
  otherwise (listed: takes may move) -- falls back to the full measure by itself, saying why.
- **The convergence `takes` rows' skip gate** (`scripts/ci/takes_skip_gate.py`, CI's side of the same proof): a takes row
  may leave out its takes diff only when ALL hold -- every changed file a title-rule file (as above) or inert (docs/,
  .claude/, Markdown); no identity/matcher/resolver/projection path; the trace tooling unchanged; the base's trace stored
  under its EXACT inputs (code, recording, tree, fills, capture: `takes-tracex-<cc>-<key>`); and the proof ending
  `0 read otherwise, 0 could not be made again`. Anything else -- an error, a timeout, a missing trace, an unknown file
  -- is RUN. It is in **SHADOW** (`takes-skip: shadow`, the default): every row still runs in full, and the gate's answer
  is posted as the status `takes skip gate (<cc>)`; a SKIP where a take moved fails the row as unsound. Enforce
  (`takes-skip: enforce`) only once `scripts/ci/takes-skip-shadow-report.sh` says READY (>= 20 SKIPs, 0 disagreeing);
  even then the shape and drift checks run, 1 in 10 SKIPs is sampled in full, a row whose country had no full takes row
  on main for 24 h runs in full, and `convergence-daily.yml` dispatches a full run every day. Changing the gate:
  `takes_skip_gate_test.py` and its mutation test (`takes_skip_gate_mutation_test.py`: every check's removal must fail it).

- **The drift gate fails only on what the change adds** (the owner, 2026-11-04). Each country's one `takes-drift` row
  replays a group of the fixed seeds of `test/resources/fixtures/drift-gate-seeds.tsv` at the head and at its base; a flip only the head
  shows fails, one both show is `pre-existing (backlog)`. Every known flip is a row of
  `test/resources/fixtures/identity-flip-backlog.tsv` (the work list, with owners); the nightly explorer
  (`identity-drift-explorer.yml`) finds old flips on other seeds and agentctl files each as a backlog row plus a gate
  seed. Divergences always fail. Head and base must replay the same SCENARIO per seed (the arrangement, and the fill
  draw of every question both ask: `scripts/ci/drift_scenario.py`); a mismatch is a HARNESS ERROR (exit 2), never flips.
  Details: `docs/design/identity-no-drift.md`, "The differential gate".
- **The drift legs run at most once per 30 minutes** (the owner, 2026-12-03; a footprint skip gate beside it was removed
  2026-12-06: it never skipped, every convergence run republishes fills for all five countries; `scripts/ci/drift_debounce.py`). A run within 30 minutes of a GREEN drift run leaves every drift row out
  (its takes rows run), the next drift run covering its commits; a red drift run is never debounced, a quiet main gets
  its run from `identity-drift-debounce.yml`'s tail, and agentctl's blame bisects the covered commits from the newest
  green run that ran the red's row. **One row a country** (2026-12-03): `takes-drift (<country>)` replays one of TWO
  seed groups (`scripts/ci/drift_seeds.py`), the next on the country's next drift run, the same after a red, every
  group when the last is unread and on the nightly sweep -- every seed within two drift runs; the row names its group
  in a step. Details: `docs/design/identity-no-drift.md`, "The drift legs' cost".
- **Main's convergence legs run at most once per 30 minutes too** (the owner, 2026-12-06;
  `scripts/ci/convergence_debounce.py`, the rule shared with the drift rows in `scripts/ci/run_debounce.py`): a run within
  30 minutes of a GREEN leg run skips every leg (its takes run is still dispatched), a red is never debounced, the same
  tail workflow runs the suite on a quiet main, and `convergence-bisect.yml` bisects from the newest run whose full leg
  passed. Measured: 38% fewer leg runs, a red found ~23 min later on average (`docs/design/identity-no-drift.md`, "The
  convergence legs' cost").
- **The per-family convergence check is a nightly explorer, not a gate** (the owner, 2026-11-06, option A):
  `identity-family-explorer.yml` walks every family's population lattice over the pinned recording (`FamilyConvergence`, one
  row a country shard), outside THE GATE, never red for a commit. As a per-commit gate it cost +36% runner minutes (37 of
  40 identity commits re-walk every family) and prod rarely shows these flips. Its output is release assets, not backlog
  rows: `family-flips-<cc>.tsv`, `family-flips-ranked.tsv` (by deciding rule: structural fix 2's list) and
  `family-flips-new.tsv` (new since last night); the seed drift rows above keep gating. Design: `docs/design/identity-no-drift.md`,
  "The family explorer".
- **A drift or flip red** (Identity takes' `takes-drift` rows, `scripts/ci/identity-drift-check.sh`; each row
  replays a group of its fixed seeds, `scripts/ci/drift_seeds.py`, and a red names them with its reproducer
  `IdentityDrift <cc> --seed N`; a red seed is cut into a drift slice: `docs/design/identity-slice.md`) is fixed in
  the incremental STATE that diverges (a lag, a budget, queue order, a cache, a restart key), never by a new resolver
  rule: a rule change is identity design, measured on the full corpus in every country (the owner, 2026-10-29); a
  `Fixes-Red:` commit touching rule code needs `Identity-Design: <doc>`. Known flips: the backlog above. The red is
  not closed until its listing's drift slice is committed (`scripts/identity-slice <cc> --venue V --title T
  --emit-drift-slice`; `IdentityDriftSlicesSpec` replays them all in the unit suite). A change to
  the drift HARNESS (IdentityDrift, IdentityLiveDrift, TakeFlips, identity-drift-check.sh) carries, in the same commit,
  a capture-replay case proving the replay behaves as the worker does (IdentityDriftSpec, CorrectionFlipReplaySpec,
  TakeFlipsSpec, the check's own test), or `Drift-Harness-Refactor: <why>` for a pure refactor. Both enforced by
  the `driftguards` rules (`scripts/ci/commit_rules.py`: `scripts/land-precheck` before the queue, Main's `commit rules`
  row after landing); details: `docs/design/identity-no-drift.md`, "Fixing a drift
  or flip red".
- Read `docs/identity-experiments.md` and the entries in `docs/identity-experiments/` before a resolver change; add an
  entry FILE (`<YYYY-MM-DD>-<slug>.md`) for every experiment you drop or park, its code kept as an `experiment/<name>`
  tag, not a stray branch.
- **Every identity judgement lives in ONE file**, `test/resources/fixtures/identity-judgements.tsv` — one row per
  (country, venue or `*`, raw title, film), edited in place, never a second row for one key; a venue's row overrides
  `*`. Every gate reads it; `expected-matches.tsv` beside it is regenerated by the ratchet, never edited by hand. A new
  WRONG judgement is fixed or made known-wrong (with why) in the same commit; a cured known-wrong scope fails as stale
  until struck; a new suspect is judged, never added undecided. `python3 scripts/ci/identity_judgements_lint.py`
  checks it in a second (columns and states: `scripts/ci/identity_judgements.py`, the skill).
- The local prod mirror (`mongodb://127.0.0.1:28017`, `kinowo*_prod_mirror`) may be read, READ-ONLY, after
  `scripts/local-mirror/freshness <cc>`; never `:27017`, never prod itself.
- Secrets come from the Touch ID vault: `secrets run movies <KEY> -- <command>`.
- **"value X is not a member of object Y" that a clean build doesn't reproduce is stale zinc, not your code.** Zinc
  misses a member added to an object another source wildcard-`export`s (`IdentityMeasures`' `export
  TitleShapeMeasures.*`), in a warm local sbt as much as in a CI build cache restored from an older commit (Main #226).
  `scripts/ci/sbt-invalidate-exporters.sh` deletes the exporters' classes so zinc recompiles them; `sbt-target-cache`
  runs it after every restore. Locally, run it (or `clean`) before rebuilding.
- **"wrong number of arguments at pickleQuotes" with "Ignoring analyses of X due to error in reading TASTy", or "is not a
  member of X$package.Y" or "The classfile defining the type might be missing from the classpath" for a type that is no longer opaque, is stale TASTy, not your code**: `-Wsafe-init` read an unchanged dependent's class file before zinc's next cycle recompiled it
  (Main #1397). A batch sbt drops that configuration's classes and runs again by itself (project/StaleTastyRetry.scala);
  in sbt-warm's server run `staleTastyDrop`, then the command again.
