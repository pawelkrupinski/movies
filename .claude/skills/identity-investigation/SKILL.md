---
name: identity-investigation
description: Tools for identity-resolver investigations — why a listing took (or did not take) a film, what prod's projection moved and why (LogsQL over the take-change log fields), base vs HEAD for a handful of listings, the ratchet's WRONG/UNJUDGED/LOST takes as a table, and evidence cards with suggested verdicts for judging UNJUDGED takes into identity-judgements.tsv (the one file every identity judgement lives in). Use before writing an ad-hoc resolver test, downloading a recording, scraping a CI log for ratchet results, or researching takes by hand.
---

# Investigating an identity take

**Before building a resolver change, read `docs/identity-experiments.md` and its entries in
`docs/identity-experiments/`**: what was already tried, measured and not landed, why, and where its code is kept
(`experiment/<name>` tags). When one touches what you are fixing, revisit it and consider a new angle on the cost that
sank it. Add an entry file (`<YYYY-MM-DD>-<slug>.md`) whenever you drop or park one.

The tools below replace the mechanics that used to eat an investigation's hours. `identity-slice` (and
`venue-replay`, `recording-diff`, `listing-history --replay`) read a **recording**; `identity-slice --explain`,
`identity-judge-cards` and the ratchet report read the **unmatched-cluster capture** (`test/resources/fixtures/identity-unmatched/<cc>.json.gz`, a few MB per
country): a recording's clusters the model left unmatched, with every answer the resolver and the agreement
stage read for them. Replaying it is a pure function — no Mongo, no network, no 100–400 MB recording tree.

Downloads and per-ref compiles are cached in `$KINOWO_IDENTITY_CACHE` (default `~/.cache/kinowo-identity`),
shared by every worktree, so the second agent to ask pays nothing.

**Data sources.** The local prod mirror (`mongodb://127.0.0.1:28017`, databases `kinowo*_prod_mirror`) holds prod's
current state — `identity_traces`, `identity_model_families`, `movie_slots`, `screenings`, … — and may be read
READ-ONLY (never `:27017`, never prod itself); check it with `scripts/local-mirror/freshness <cc>` first. A tool's
default recording is the newest green "Record scrape fixtures" run that holds the country's corpus; a recording it
cannot fetch fails the tool, it never falls back to another. Name these tools in every subagent brief — they replace
general convergence runs.

## Which tool

**Start with `scripts/identity-slice`** for any one listing — matched or not, model or agreement. It cuts the listing's
families and their corpus context out of a recording, with every answer they read, and decides them at each ref in
~1 s (the first call on a recording resolves its corpus whole once per ref, ~30 s; a new ref compiles once, ~2 min).
Design and limits: docs/design/identity-slice.md.

| Question | Command |
|---|---|
| Why does «title» at a venue take film X (or none) — matched listings too? | `scripts/identity-slice de --venue cinestar --title "rückkehr des königs"` (or `--key 'venue\|raw title'`) |
| Did commit Y change that? | `… --ref Y~1 --ref Y` — both refs on ONE recording (`--recording RUN`, default the newest green recording that holds the country's corpus) |
| A prod take-change log line | `scripts/identity-slice --log '<the line's JSON>'` (its `repro` field is the same command) |
| Which commit of A..B moved it? | `… --bisect A..B` |
| Measure a rule change over many listings | `scripts/identity-slice de --batch FILE --ref BASE --ref HEAD [--labels TSV]` → cured / lost / new-wrong (parallel, results shared — see "Fast batches") |
| Pin a repro as a failing test | `… --emit-case` → `test/resources/fixtures/identity-slices/`, `IdentitySliceCasesSpec` (expected film from the judgements only) |
| Pin a drift or flip red's listing as a drift slice, with its backlog rows | `scripts/identity-slice <cc> --venue V --title T --emit-drift-slice` → `test/resources/fixtures/drift-slices/<cc>/`, closed on 12 seeds, then its arrival walk files every `population` row `PopulationMonotonicitySpec` will demand into `identity-flip-backlog.tsv` (commit the slice and rows together, the owner's OK named; Main #2515) |
| A pinned case fails "lacks answers" after a resolver change (its listings now ask more) | `scripts/identity-slice-refresh [--recording RUN] <case dir>...` — re-emits each case with every listing its expected.tsv names, in place, its hand expected.tsv kept |
| Does arrival order (the worker's incremental model) move it? | `… --orders 12` |
| Does a CHANGED projection take it otherwise than the periodic one? | `… --modes 4` |
| Agreement takes (Agreed, Filled, Poster): read prod's filed family answers | default `--families` = this checkout's capture; without them the families agree on nothing (as in every hermetic leg) |
| What does PROD take for it now, and why — beside the slice's take? Prod's filed answers newer than the capture's, its stored agreement verdicts, its pins | `… --prod-mirror` — reads the LOCAL prod mirror (:28017, never prod), prints `PROD …` lines (model decision, trace, agreement verdict, correction, stored titles) and `PROD TAKES OTHERWISE`; checks `scripts/local-mirror/freshness` first and WARNs when the mirror predates the recording or lags >6 h. Use it when a take is an agreement one, or prod moved a listing the plain slice does not reproduce |
| Is the mirror current enough to trust? | `scripts/local-mirror/freshness [cc] [--not-before <recordedAt>]` — sync time and lag per country, per-collection counts; exit 3 = not fresh; `--generation` adds a `GENERATION <cc> seeding\|reseed-due\|<t.i>` line, the seed generation a run pins itself to, and a `TAIL <cc> <resume token>` line, the tail position (moves with every tailed write) |
| Does the slice's agreement decide as the capture's replay? | `scripts/identity-slice uk --faithfulness capture --sample 60` |
| Does the slice decide as the whole leg did? | `scripts/identity-slice de --faithfulness <convergence run id> --sample 60` |
| Why did «title» at a venue take film X (or none) — the whole trace, from the capture? | `scripts/identity-slice de --explain --venue cinestar --title "rückkehr des königs"` |
| Did commit Y change that, and how? | `… --ref Y~1 --ref Y` (side by side, then the traces' diff) |
| The same on a newer capture (the capture branch, a capture run) | `… --fixture origin/chore/identity-capture` or `--fixture <identity-capture run id>` |
| What did a capture run's ratchet find? | `scripts/identity-ratchet-report <run id>` (or a capture PR's number); `--explain`, `--status ALL`, `--tsv` |
| Land a judged capture | commit the verdicts to `chore/identity-capture`, push, then `gh workflow run identity-capture.yml -f open-pr=true` — re-runs the ratchet there and opens the PR only if it is green |
| …a local ratchet run | `sbt "worker/Test/runMain scripts.UnmatchedClustersRatchet"` (exit 1 names each failed check; `--measure` reads a capture's gaps as unknown), then `scripts/identity-ratchet-report --local` |
| Judge the UNJUDGED takes | `scripts/identity-judge-cards --fixtures origin/chore/identity-capture` → `target/identity-judge/` |
| What share of SERVED showtimes sits on a wrong film — unbiased, not the suspect-biased judgements? (monthly) | `scripts/identity-precision-sample sample [--n 150] [--seed S]` — the local mirror's served takes (venue, raw title, TMDB film) drawn with probability ∝ upcoming showtimes (systematic PPS, certainty takes exact) into `~/.cache/movies-precision/<date>/sample-<cc>.tsv` with each billing beside its record; judge the unjudged ones into identity-judgements.tsv, then `… estimate --out DIR`: per-country and pooled wrong share of showtimes (95% Wilson CI) and per-take rate. 2026-11-13: 0 wrong of 750 (each country ≤2.5%, pooled ≤1.6%) |
| My resolver change is a pure move or a what-if-proven refactor: keep the workers' stored families on its deploy | `scripts/identity-stamp-carry propose <base>..<head>`, then commit the table rows it writes. Details below |
| Does my change only MOVE code (files, packages, classes renamed) -- so no take can move and no what-if is owed? Run it BEFORE a what-if: what-if cannot compile a base across a package rename | `scripts/pure-move-check <base>..<head>` — seconds: exit 0 `PURE MOVE`, 1 `NOT PURE` naming each non-move hunk (code, an import that is no move, a production string literal naming a moved class: NAME RISK, with its location), 2 undecidable. Path lists, the AOT list, baselines and docs that follow the move are reported apart, still pure. `identity-what-if` runs it itself and skips a pure move (`PURE MOVE: what-if skipped`, a `pure-move` verdict recorded for identity-measure); a pure move's commit says `Pure-Move: verified` (the pre-push `puremove` check re-runs it). Details below |
| Before splitting an identity package: which classes are knotted together, which edges point up the order I want, and what would the moves do to D, Ce, cycles and layers? | `scripts/class-cycles services.identity [--order 'vocabulary.*<*Measures<*']` (components, upward edges with their references) and `scripts/coupling-report --simulate <moves.tsv>` (no code changed; CLAUDE.md, Design rules) -- then `scripts/pure-move-check` once the moves are made |
| What would my resolver change do to PROD's takes, now, in minutes (before or instead of a 1-4 h CI measure)? | `scripts/identity-what-if [--base REF] [--head REF\|.] [--verify] [--all] [--at ISO] [--allow-stale-base] cc...` — **a head that does not contain its base is REFUSED** (2026-12-04: a head branched from an older main showed main's own newer commits as 43,550 and 8,582 phantom UK moves; the message names the commits the head lacks: rebase, or `--base $(git merge-base origin/main <head>)`; `--allow-stale-base` runs anyway and tags every SUMMARY line `STALE BASE ALLOWED`) — both refs resolve the LOCAL prod mirror's snapshot of one moment (read-only; the run FENCES the mirror's tailer, `scripts/local-mirror/fence-rule.js`, so both sides read one copy, the fence lingering 20 min for a warm rerun, and a mirror more than 20 min behind drained first, after the other runs end; pinned to the mirror's seed generation AND tail position, `freshness --generation`: a seeding mirror, a re-seed or a tailed write mid-run, >25 failed live asks on a side, or a head = base control moving any take is exit 2 HARNESS ERROR, never takes moved); the head re-resolves only the families the change reaches, and every moved MODEL take is bucketed as identity-measure buckets it (cure, right-lost, right→wrong, new-wrong, gained-right/unjudged…), with prod's served take beside it; rows in `target/identity-what-if/<head>/takes-diff-<cc>.tsv`. **It judges THE TRANSIENT too** (2026-12-04): each side's final take is a cold start's applies to the fixpoint, and every apply's served films are recorded; `TakeFlips.unsteady` (the one rule the drift slices and legs report too) lists each listing whose served film changed more than once on the way (an in-between film, A→B→A, film→none→film). A listing unsteady at the head and not at the base FAILS the country (`TRANSIENT FAILED`, verdict `transient-failed`: no stamp carries it); served-none's peak, area and settle apply are compared base vs head and FLAGGED past base+5%+10 (`TRANSIENT FLAG`), never failed; `transient-<cc>.tsv` rides in the published verdict asset. Pre-existing unsteady listings are reported, not failed, until R1 lands. ~1-2 min a country cold, the base kept for a warm rerun. Details below |
| Which listings did a change move, over a WHOLE corpus (matched ones too)? Is it landable? (optional before landing since 2026-10-26; main's convergence runs it after) — a `--batch` of chosen listings missed 26e48897d's lost PL "Lalka" and a083's UK "Fallen Angels" | **The default (CI, ci-runner):** `scripts/identity-measure [<commit> \| --head REF] [--base SHA] [--recording RUN] [--countries pl,uk] [--json] [--plan] [--all-recordings \| --one-recording] [--all-countries] [--no-what-if WHY]` — refuses to dispatch without a what-if record for the same head and base (see identity-what-if below); measures only the countries the change's FOOTPRINT can move (without `--countries`: `services/cinemas/<cc>/`, a `<cc>` capture, a title-words row's language; shared code reaches all), over ONE recording, and the other recordings (`IDENTITY_MEASURE_RECORDINGS`) only when that one is LANDABLE and takes moved in 2+ countries; it collects as soon as the takes rows end (not the run's tail), so dispatch with `--no-wait`, keep working, and `--run <id>` later. Pushes a temporary `measure/<user>/<sha>-<rand>` branch, dispatches only the `takes` rows of the countries named -- `Identity takes` (`identity-takes.yml`, the takes rows' own gating workflow since 2026-11-08), `takes-only`, `takes-countries`; ~25-40 min wall, base vs head over the whole recording; `--full` dispatches Identity model convergence instead, whose preflight starts the takes run beside it, and needs both green. `--recording RUN` replays that `Record scrape fixtures` run's bare pair (its own tree, no fills: what identity-measure-local lays) instead of the pinned one, and is never reused, then prints per country and stage (model / final takes) lost / changed / gained split by the judgements: cure, right-lost, right→wrong, wrong→wrong (target known-wrong / undecided / open), new-wrong, gained right / unjudged, accepted; 3 examples a bucket, EVERY unjudged move, each takes row's pass/fail, then on stderr where the time went (the lane wait, each takes job, each row's phases from the check's `timings.tsv`, `reused` when a stored base spared one -- a base any measurement resolved is stored for the next), and LANDABLE (no right-lost, right→wrong or new-wrong) or NOT LANDABLE with reasons. `--no-wait` then `--run <id>` to collect: it waits while the run is in progress (at most `--timeout`; `--no-wait` exits 2 instead), so no poll loop of your own, and re-classifies with your newer judgements too. **Reuses** an earlier run (no push, no dispatch; prints `REUSED measurement of run <id>`) when the change's `git patch-id --stable` over `.github/convergence-paths.txt` files is the same and main moved only outside those paths since its base (judgements aside: collecting re-classifies with the head's), within 24 h (`IDENTITY_MEASURE_REUSE_HOURS`); `--fresh` forces a dispatch. **Result cache:** every verdict (its table, exit, the countries that moved) is stored on the `convergence-fixtures` release as `measure-result-<key>.json`, key = (head sha, base sha, recording, countries, mode takes/full/footprint, hash of the measure tooling); the same request again, from any clone, prints `CACHED verdict of run <id>` in seconds with no push or dispatch (pinned-pair verdicts for `IDENTITY_MEASURE_CACHE_HOURS`, default 24); `--no-cache` forces a run; a `--no-wait` measurement is stored by its `--run`. Built on the takes check: `scripts/ci/identity-takes-check.sh`, `identity_takes_diff.py`, the rows' `identity-takes-<cc>` artifacts |
| Will this identity change LAND GREEN on Main? (**optional** since 2026-10-26: no pre-merge CI; the pre-push hook's `identity` area runs before landing again since 2026-12-06 (after 2026-12-03's move to Main), and main's CI runs it and the rest after landing; use it for your own confidence on a risky change — the measure alone called six of 2026-10-22's Main reds LANDABLE) | `scripts/identity-landing-check [<commit> \| --head REF] [--base SHA] [--full \| --footprint-only] [--local] [--no-measure \| --no-specs] [--no-cache] [--no-what-if WHY]` — the measure (`identity-measure --footprint`, which falls back to the full measure; `--full` to land on) plus, in parallel, exactly the identity specs Main's rows run: `unit` (every `services.identity.*` in worker and identity — MatchedTakesLabelSpec, UnmatchedClustersRatchetSpec, IdentitySliceCasesSpec —, `services.titles.rules.*`, worker `scripts.*`, DocCommentPlacementSpec, HardClusterRatchetSpec), `it` (HardClusterConvergenceIntegrationSpec), and when `scripts/ci/ci-row-scope.sh e2e` says Main runs the e2e rows, `e2e-corpus` (FilmScheduleEndToEndSpec) and `e2e-rest` (SearchQueryMarkersSpec, IdentityCutoverEndToEndSpec). Each group is one `scripts/identity-ci-run` at the commit, all at once (`--local`: sbt-warm / it-local.sh, one after another, taking a JVM slot). Prints `LANDABLE` or `BLOCKED` with each failing spec, its test and a hint (MatchedTakesLabelSpec "known-wrong in scope rows" → judgement rows stale → known-wrong scope rows; IdentitySliceCasesSpec → the change regresses a pinned listing, or the case asks unpinned questions → re-pin from the recording; the ratchet → copy expected-matches.tsv; DocCommentPlacement → move the Scaladoc). Logs under `target/identity-landing-check/<sha>/`. Exit 0 / 1 / 2 (could not check) |
| Did my TITLE-RULE change move any take at all? (while iterating — for a whole-corpus verdict, the full measure above) | `scripts/identity-measure --footprint [--head REF] [--base SHA]` — for a change touching ONLY `title-rules.tsv`, `services/titles/rules/` (not `TitleRulePlaceholders.scala`: FormatTags reads it directly) or `TitleNormalizer.scala`. Every takes check stores each side's NORMALIZER TRACE (every title reading its resolve and ratchet made: `takes-trace-<cc>-<identity code>-p<run>` on the `identity-takes` release); this replays the base's under your rules (`services.movies.NormalizerTraceCheck` in your head's tree, ~1 min, no runner; `--footprint-only` never dispatches). All alike ⇒ the resolve reads, and so decides, exactly as the base did: `measure: footprint`, LANDABLE, no dispatch (sound for the trace's recording, its fills aside). Anything else falls back to the full measure by itself, saying why: a changed file outside the title rules (matcher/scoring code: no trace says what it decides, so no footprint), no stored trace of the base's identity code, or readings that read otherwise — listed (country, method, title, base, head): takes MAY move, and only the full measure says which. `--traces DIR` takes a base's traces from an `identity-ci-run` of `IdentityResolveDump --trace`/`UnmatchedClustersRatchet --trace` instead. Validated 2026-10-22 against the full measure: docs/investigations/2026-10-22-footprint-measure.md |
| Any other heavy sbt command over a cached recording, on CI (an `IntegrationTest/runMain`: a resolve dump, an ablation (`scripts/identity-rule-ablation` locally), a simulation, a replay sweep) | `scripts/identity-ci-run --recording RUN [--countries pl,de] [--head REF] [--heap 8g] [--command '<sbt command>' ...] -- '<sbt command>'` — `.github/workflows/identity-run.yml`: SIDE BY SIDE, one `movies-measure` job per country when the command names `{cc}` and one per command (each `--command`, and the one after `--`), each laying out only its own country, starting a throwaway MongoDB and running its command (placeholders `{cc}` `{fixtures}` `{corpus}` `{out}`); every job's `{out}` (its `identity-run-<shard>` artifact) is laid into `target/identity-ci-run/<run>`. ~3 min of setup plus the LONGEST job: so never write two countries as one `a; b` sbt line (run 42370669779 ran them 28 min in a row) -- use `{cc}`, or a `--command` each |
| Will the convergence `takes` rows skip my title-rule commit? Is the skip gate sound? | They do not yet: the gate (`scripts/ci/takes_skip_gate.py`) runs in SHADOW on every takes row -- the takes still run, and the gate's SKIP/RUN is posted as the status `takes skip gate (<cc>)` (a SKIP where a take moved fails the row: the gate is unsound). SKIP needs every condition: only title-rule files (or docs/Markdown) changed, no identity/matcher/resolver/projection path, the trace tooling unchanged, the base's trace under its exact inputs (`takes-tracex-<cc>-<key>`), and the proof (`NormalizerTraceCheck` via `scripts/ci/takes-skip-proof.sh`) reading `0 read otherwise, 0 could not be made again`; any error or missing input is RUN. `GH_REPO=pawelkrupinski/movies scripts/ci/takes-skip-shadow-report.sh [main] [commits]` tallies the statuses: READY at >= 20 SKIPs and 0 disagreeing, the bar for `takes-skip: enforce`. Enforced, it still runs shape and drift, samples 1 in 10 SKIPs in full, runs a country in full when its last full takes row on main is over 24 h old, and `convergence-daily.yml` runs main in full daily. It never replaces the full measure an identity change LANDS on |
| FALLBACK ONLY (what the CI route cannot do yet; it takes the machine's JVM slots itself, `scripts/jvm-gate`, and there is no `heavy-run` command): the same whole-corpus verdict on the laptop | `scripts/identity-measure-local --base REF [--head REF] [--countries …] [--recording RUN]` — the takes rows' resolve (`IdentityResolveDump`), the ratchet's final takes and `identity_takes_diff.py`, each ref in a worktree of its own on a mongod of its own (`scripts/it-local.sh`), over a recording already laid in the cache; ~5 min a ref for all five countries (2026-10-17). No stored base, no corpus-shape specs: `scripts/identity-measure` stays the verdict of record. Local legs offline: `CONVERGENCE_LOCAL_PAIR=<run> CONVERGENCE_LOCAL_OWN_MONGOD=1 scripts/convergence-local.sh --i-need-a-local-leg <cc>` |
| Did a change make a NEW suspect take or corpus-shape finding? | the same check, `takes` row of a hermetic leg: base vs head on one recording; new = fails, standing = listed in the step summary, cured = counted (`identity_takes_diff.py` suspects, `corpus_shape_diff.py`) |
| What is the newest recording's own untriaged backlog (suspects, wrong takes, markers in queries, slot shapes)? | the **Identity findings** issue of the country (`gh issue list --search 'in:title "Identity findings"'`), updated by `.github/workflows/identity-findings-report.yml` after every recording, each entry with its commands; red after 3 days untriaged. Not a red-build gate: triage it, never block a push on it |
| Which titles does one country take as a film no other country takes, billed the same week (DE «Fallen Angels by Noël Coward» on the 1995 Wong Kar-wai film beside the UK's Coward relay)? | `python3 -I -B scripts/ci/countries_disagree.py --mirror mongodb://127.0.0.1:28017 --data <dir> [--country de]` (~30 s, after `scripts/local-mirror/freshness`) — the findings report's **Countries disagree** section: one line a title, `judge` (a take unjudged) or `check` (a take judged wrong), the lone take(s) first, the others after `\| vs`; titles all judged right, all relays/events (`cross_country.EVENT_RULES`) or whose billing states a year/director backing its take are left out. `identity_findings_report.py --countries-disagree <dir>` adds it to each country's issue (CI has no mirror: only a run given the export carries it) |
| Would re-tuning the rules' numbers (cuts, cannot-link bounds, signal weights) take more right with nothing wrong — the weekly refit, by hand? | `secrets run movies TMDB_API_KEY -- scripts/identity-refit [--skip-checks] [--relearn year.delta] [--threads N]` in your own worktree — the refit's spec, every bounded step measured on the five captures (kept ones written into `identity-weights.json`), and when one is kept the identity specs, the ratchet, the hard clusters and both snapshot layers regenerated; report `target/identity-refit/report.md`. CI's `identity-refit.yml` runs the same script |
| Why does a raw title clean / search / shape the way it does? Which title rule fired? | `scripts/title-trace "<raw title>" --country de [--venue X]` — every step, each rule's name, before and after (below) |
| Did commit Y change how a title cleans, searches or shapes? | `scripts/title-trace "<raw title>" --country de --ref Y~1 --ref Y` — both traces, then the steps that moved |
| Is a venue's client reading a field wrong (synopsis, director, runtime, year, title, format)? What did one venue scrape? | `scripts/venue-replay pl "ziemi rybnickiej" [--title trzy] [--fields]` — every listing, its clean title and search, fields, detail page re-read, shape checks (below) |
| Did commit Y change what a venue's client reads? | `scripts/venue-replay … --ref Y~1 --ref Y` (+ `--fixtures <client tree>` for pages the recording lacks, `--scrape` to re-run the listing parser) |
| …and what does prod hold for it right now? | `… --prod` — the local mirror's cinema_scrapes / venue_pages / identity_listings beside the replay |
| What do the judgements (`identity-judgements.tsv`: verdict, known-wrong / accepted state, scope, reason) and the expected matches say about a listing or film, who added each, and does prod still take it so? | `scripts/label-lookup uk --title "RBO: Romeo & Juliet" [--venue X]` or `scripts/label-lookup uk --film tmdb:N` (below) |
| How many listings are unmatched now, by basis; how many are events; which real films stay unmatched and why (the 11-01 census, re-run)? | `scripts/unmatched_census.py [--countries DE,UK] [--json]` over the local mirror (5 s); `--emit-sample N --sample-out F` draws clusters to judge into `scripts/unmatched-census/verdicts.tsv`; method and rounds: `docs/investigations/2026-11-01-unmatched-real-films.md` §7 |
| Code or new data? What changed between two recordings (a red recording, a leg that moved)? | `scripts/recording-diff <runA> <runB> --country de [--venue X] [--title Y]` (below) |
| Why did prod's take of a listing change film at a moment (a flip on the `kinowo_identity_listing_flips` panel)? | `scripts/identity-why uk --listing "Riverside Theatre Woodbridge\|The Stranger" [--at 2026-10-26T22:10:30Z]` — from the identity history alone (`identity_history`, a month, on the local mirror): the take, the take before, the listings that joined or left its decision, and every input it read that moved between them (an answer changed or deleted, a TMDB/IMDb read that failed — 429, timeout —, a listing taken in or let go) |
| What did prod's model take at a past moment, over exactly the answers and listings it had then? | `scripts/identity-replay uk --at 2026-10-26T22:10:30Z --listing "Riverside\|Stranger"` — every answer, venue page and listing rebuilt as it stood then from `identity_history` (`IdentityHistoryReplay`), resolved under this checkout's code; the model's take (the agreement stage is not replayed) |
| When and why did prod's take of a listing change, per deploy? Would CI have reproduced it? | `scripts/listing-history uk --title "ties that bind" [--venue X] [--since 7d] [--replay]` (below) |
| Why did a listing flip (X → Y → X): a late answer, a sibling's arrival, a rule, a deploy? | `scripts/flip-timeline de --venue Abaton --title Geister [--since 7d]` — one timeline of its projections, take changes, asks and late answers, each reversal classified (below) |
| Which reversals did a whole country have this week, and of what class? | `scripts/flip-timeline de --all [--since 7d] [--summary] [--tsv [FILE]]` — every X → Y → X within 24 h, classified LATE-ANSWER / SIBLING/POPULATION / RULE / DEPLOY/RESTART / UNCLASSIFIED with the reason; a per-class count table (below) |
| Is a venue poster strong evidence, and would another poster vote / veto (more TMDB posters a film, other bit thresholds) take more right with nothing wrong — on prod's REAL candidate sets? | `scripts/poster-eval [--posters N] [--vote B] [--veto-match B] [--veto B] [--countries pl,uk]` — one table per country, prod's PosterEvidence (8 / 4 / 8 / 10) beside the variant: vote TP / FP / precision (judged), agree / disagree with prod's take (weak), the veto's wrongly and rightly vetoed takes; then every NEW FP and LOST TP. ~2 s warm (below) |
| Why does a listing have no usable poster comparison (no url, a feed's poster, never asked, unread, no candidate hashed)? Which venues and hosts? | `scripts/poster-eval coverage [--countries pl]` — buckets per country, the top 3 venues and hosts of each, judged listings and right takes in each; ~2 s warm |

## Fast batches, fast iteration

- **Batches run in parallel** in one JVM per ref: `--threads N` slices at once (default half the cores, at most 8);
  the output and `--out` keep the batch's order, the same takes as a serial run.
- **Results are shared.** Each slice's result is kept in
  `$KINOWO_IDENTITY_CACHE/slice/<run>/results/<code key>-<filed answers>/`, named by its selector, seeds,
  `--widen/--orders/--modes` and the labels about its listings (a label of another billing does not invalidate it).
  Any checkout replaying the same base (origin/main) reads it back. `--fresh` decides again; `--prod-mirror` and
  `--emit-case` never read or keep one.
- **`--serve`** keeps a JVM per (ref, recording, country) with the recording opened and the ref's index loaded, and
  sends each batch to it (no JVM start or corpus load per call). Each kept JVM holds a JVM slot for its life (a keeper
  beside it; a call reaching a live one takes none); it stops after `KINOWO_IDENTITY_SLICE_IDLE_MINUTES` (10) minutes
  without a request, `scripts/identity-slice --stop-served` stops them all now. Worth it for many small batches.
- Measured 2026-10-14, DE, recording 38547714686, refs c79eb901c → 4c0777340, load average ~150: the old serial
  tool, 500 listings at both refs 937 s (≈78 min for 2,500); 2,500 listings (916 slices) at both refs 691 s, the
  same takes; the same batch again (another checkout, results kept) 33 s. A 20-listing fresh batch: 25 s, 15 s
  through a kept `--serve` JVM.
- **A new ref is cheap.** The whole-corpus index and the results are keyed by the CODE a ref runs, not its commit
  (`Keys.code_key`, scripts/identity_slice_cli_keys.py): a commit changing no code reads what another made. A new ref's compile is seeded from the nearest
  compiled ref in the cache; one with no source changed keeps that ref's classpath, no sbt at all. Measured 2026-10-15,
  DE, recording 38666576506, a fresh worktree: a new ref's first slice 151 s (a full 1,766-file compile 125 s, index
  23 s) → 88 s with new code under load 105 (5 files recompiled, 30 s; index 47 s) → 20 s for a commit changing no code
  (index reused).
- **`--emit-case` goes through a kept JVM** (`--serve`, started when none is; `KINOWO_IDENTITY_SLICE_EMIT_SERVE=0`
  opts out): 8-11 s a call before, now ~11 s for the first and ~2 s for each after (measured 2026-10-15). An edit of
  this checkout's code stops the kept JVM of its older state.
- **Iterating on resolver code:** one spec through the kept sbt server (`scripts/sbt-warm "identity/testOnly X"`,
  test-layers skill) and a handful of listings (`--key`) while iterating; the whole identity suite
  (`scripts/sbt-warm identity/Test/test`) and one `--batch` at BASE and HEAD once, before pushing.

## pure-move-check

`scripts/pure-move-check <base>..<head> [--quiet]` (the owner, 2026-11-18: a code move needs no what-if). Renames and
moves are followed hop by hop (`git diff -M -C`); each changed Scala file is compared with comments, `package` clauses
and imports set aside, every moved name on the old side mapped to its new one (in code; in string literals only outside
`*/src/main/`), whitespace normalised; imports are held to what a move needs (from the file's old package, of a moved
name; no new wildcard bringing names that did not move). A qualified access changed (`private[a]` -> `private[b]`) off
any implicit/given line is VISIBILITY, pure. Any other difference, an added or deleted file, or a moved class's old name
in a production literal, resource, `conf/` or `infra/` (logger filters, discriminators, `Class.forName`) is NOT PURE.
Run it before `identity-what-if`; what-if runs it too and exits 0 on a pure move. Code: `scripts/pure_move_check.py`.

## identity-stamp-carry

AUTOMATIC: `agentctl land` runs `scripts/identity-stamp-carry auto <origin/main>..<head>` after its rebase
(`scripts/land-before-queue`): each pure-move commit is carried by itself, or the whole change by a recorded what-if of
its very diff (found across the rebase by the diff, its row naming the what-if's own base and head); one commit that may
move a stamp and proves nothing writes nothing (the head deploys, and its stamp bumps whatever the rest prove). So: run
the what-if over all five countries before landing, and the carry follows. By hand:
`scripts/identity-stamp-carry propose <base>..<head> [--proof pure-move|what-if]` (the owner, 2026-11-20): keeps the
identity stamps across a PROVEN-equivalent change, so the deploy re-resolves no stored family on boot. Run it after
`pure-move-check` calls the range PURE (carries all three stamps), or after `scripts/identity-what-if --all --base <base>
--head <head> pl de uk es us` moved no take in any country (carries `identity-rules`, and `agreement-rules` unless
`--model-only`; never `venue-slot`). It rebuilds both commits' raw digests (`stamps <ref>`: identity's resources built
over the what-if's tree of the ref, cached; seconds when compiled) and appends one row a stamp to
`test/resources/identity-stamp-carry.tsv`; commit that alone, after the change. Rows are keyed by DIGEST, not sha, so
they survive `agentctl land`'s rebase while main touched none of the digested code (otherwise the head's digest differs,
the row is inert and the stamp bumps: propose again). Refused, writing nothing: no proof; a commit saying
`Identity-Design:`; for a what-if, the drift harness (a pure move through it carries, 2026-11-21; a rename counts both
paths), the title rules, a `src/main/resources` file or a `*Store*`/`*Codec*`/`*Bson*` source. The pre-push `stampcarry`
check runs `verify` over every added or changed row (a hand-written or forged row, or a what-if verdict of another base
or head, refuses the push).

PUBLISHED VERDICTS (2026-11-21): every `identity-what-if` run uploads, after each country, ONE asset
`what-if-verdict-<key>.json` to the `identity-what-if-verdicts` release (key: head, base, the diff's patch-id, the run's
countries, the what-if tooling's hash and the run's id; `KINOWO_WHAT_IF_RELEASE` overrides the tag): its verdict lines
and the takes diffs behind them. Each recorded line names its asset (field 7). `propose`, `auto` and `verify` hold a
what-if row only when each country's line is byte for byte in that asset, the asset is of the run's head, base and
patch-id, and its takes diffs hold exactly the rows the line says moved; a missing asset (an upload that failed: the
what-if says `the verdict is recorded but not published`) or a record from before 2026-11-21 refuses -- run the what-if
again. Assets are fetched once into `<identity cache>/what-if-assets/`. What it proves: the committed verdict is the
one published, at the time, by a holder of the repository's write credentials (the laptop's gh; GitHub records uploader
and time) -- a hand-edited committed verdict is caught. What it does not: that the what-if, not a credential holder by
hand, made the asset, or that the mirror's corpus was prod's. Rows chain: a carried digest
carried again keeps the first stamp. Code: `scripts/identity_stamp_carry.py`; build side: `project/StampCarry.scala`.

## identity-what-if

`scripts/identity-what-if [--base REF (origin/main)] [--head REF|. (this checkout, uncommitted edits too)] [--verify] [--all | --selection]
[--at ISO] [--max-age H] [--threads N] [--offline] [--model-only] [--no-serve] [--json] cc...` — a resolver change's MODEL
and FINAL takes over prod's current corpus. Also `--bisect GOOD BAD [--listing 'venue|raw title'] cc` (which commit moved a
take, or the corpus), `--recording RUN --head REF` (a CI recording through CI's own tools) and `--stop-served`.

- **Whole by default (2026-11-20).** A change reaching a take re-resolves EVERY family at the head (`--all`): only a whole
  verdict carries a stamp, and it costs about the base side again (ES 18 s; most resolver changes select ALL anyway).
  `--selection` keeps the narrow resolve (its verdict carries nothing); `--verify` still checks a selection.
- **Required before a CI measure (2026-11-06).** Each country what-if finishes is recorded under (head, base)
  (`scripts/identity-tools`'s `what_if_record_verdict`; a `.` head counts as its commit only with no uncommitted edits), and
  `scripts/identity-measure` -- `identity-landing-check` through it -- refuses to push or dispatch without that record
  (a file lookup, well under a second), printing the exact `scripts/identity-what-if --base <base> --head <head> <ccs>`
  to run. Commit first, then what-if that commit (`--head <sha>`, or `.` on a clean checkout), against the base the
  measure will use (the merge-base with origin/main). A CACHED, REUSED or footprint answer dispatches nothing and needs
  no record. Override: `--no-what-if "<why>"` (the projection, the gate, live asks, drift: what what-if cannot see),
  printed as `WHAT-IF SKIPPED` -- name it in your report.

- **One snapshot, two codes.** `services.identity.WhatIfResolve` (this checkout's copy, with its tool files —
  `WhatIfAnswers`, `scripts.StageAnswers`, `tools/MemoLookups`, `tools/KeptJvm` — dropped into each ref's tree under the
  shared cache, `identity_tree`) replays the mirror's `identity_history` to `--at` (listings, venue pages, TMDB store,
  family answers) and resolves every family against the corpus's context. The base is KEPT per (base sha, tool files,
  answers mode, snapshot) under `$KINOWO_IDENTITY_CACHE/what-if/`; without `--at` a rerun takes the newest kept snapshot
  under `--max-age` (6 h), so only the head resolves. A base side resolves in a one-shot JVM (its answer is on disk; a
  kept one only held a slot idle), with the head compiling beside it. A change reaching no take (`identity_what_if.py
  reaches`: docs, tests, scripts, comments), or a selection naming no family, starts no head JVM and compiles nothing:
  its takes are the base's. `.` in a never-compiled worktree is seeded by `sbt-warm --seed` first (72 s → 12 s). Each
  log line carries `+Ns` since the start: the phase timings.
- **Answers: asked, not refused** (since 2026-11-05). A question the mirror's store lacks — a head's new query text, a new
  shape's search, a record, a family question — is asked of the REAL service once (`WhatIfAnswers.live`: the worker's own
  TMDB / IMDb clients, normalizer and agreement family sources over production's paced wire, `HttpWiring.pacedWire`; each
  host at most 8 requests at once, halved on a 429/503; direct requests only, never a proxy or a paid service) and filed
  into the LOCAL what-if store (`$KINOWO_IDENTITY_CACHE/what-if-answers/<cc>/<collection>.log`, keyed as production's
  `tmdb_*` / `identity_family_answers` / `identity_question_markers` key theirs) — never the mirror, never prod. A repeat run
  asks nothing. TMDB's key comes from the vault (the tool re-runs itself under `secrets run movies TMDB_API_KEY`); each
  side prints what it asked, by host, with its rate. A vault that will not open (locked, a Touch ID prompt nobody
  answers) leaves the run on the local store's answers alone, said so (`--answers cached`: what earlier live runs asked,
  nothing new). `--offline` keeps the old behaviour: nothing asked, a family waiting on an unheld answer counted as
  "awaiting an answer", read as the base's take. Mirror reads that time out are asked again (a loaded laptop's mongod).
- **A change that needs answers prod hasn't filed** (e.g. a poster cap): what-if `--answers live` re-asks what the head's
  own code says is out of date (`WhatIfAnswers.OwnFreshPosters`: a film's posters its `PosterAnswerStore.fresh` rejects
  are read from, and filed into, the local store); a base whose code calls the mirror's fresh reads the mirror's.
- **The final take.** Each side's model takes are settled by a fresh, unbudgeted agreement stage to its fixpoint
  (`WhatIfResolve.settled`, `scripts.StageAnswers.settle` — the CI gate's whole resolve, `IdentityDrift.whole`), its family
  questions, posters and catalogue pages answered from the same answer source: the base's every family, the head's
  re-resolved ones (the rest keep the base's). The diff prints a `model` and a `final` section, bucketed alike, and writes
  `final-diff-<cc>.tsv` beside `takes-diff-<cc>.tsv`. `--model-only` skips the stage.
- **Affected only.** `scripts/identity_what_if.py select` walks every changed definition of `identity/src/main/scala` up its
  callers (identity, agreement and worker sources, base and head) until each path ends in a rule root
  (`scripts/identity-what-if-roots.tsv`: the alone rules' `*Why`, `pooledNamed`, each with its own accept / refused / pooled
  ids and those of the rules it pre-empts), and re-resolves the base families whose trace names one of those ids, widened
  while a re-resolved family blocks under another's key. Comments, imports, tests and docs select nothing; the agreement
  stage's code, or a definition it calls, selects ALL (every family's final take settled again) and says so; a path past
  every root (scoring, families, `ResolverRun`), a type's own body, or any file outside the identity sources (lookups,
  normalizer, title rules, weights, build) selects ALL and prints why. Add a root when a rule's change keeps selecting
  ALL; `--verify` then proves it.
- **`--verify`** also resolves (and settles) every family at the head and fails (exit 1) on any listing whose model or
  final take differs from the what-if's — inside the selection or outside it (the selection missed it).
- **Kept JVMs.** The head's tree runs in a kept JVM (`tools.KeptJvm` over a Unix socket, one per tree and code, a JVM slot
  held by a keeper; stops after `KINOWO_IDENTITY_WHAT_IF_IDLE_MINUTES`, 10) holding the corpus and context of its last two
  (country, snapshot, answers): a warm rerun of the head only resolves and settles. `--no-serve` runs a JVM per side.
- **`--bisect GOOD BAD`** (one country): each step resolves one commit of `GOOD..BAD` (first parent) whole on one snapshot
  (kept as any base is, so a re-bisect is free), and binary-searches the first whose take differs from GOOD's — the
  `--listing`'s model and final take, else a digest of every take. When GOOD and BAD take alike the code did not move
  it; BAD is resolved at `--since` (24 h before the snapshot by default) to say whether the corpus did.
- **`--recording RUN`** replays a cached CI recording through CI's own two tools (`scripts/identity-measure-local`):
  the measure's numbers exactly, at a whole resolve's cost.
- **What it is not.** prod's CURRENT corpus, not the pinned recording: listings a measurement moved may be gone or billed
  otherwise now, and new ones move; and CI's final stage replays only its checked-in capture's clusters, the what-if's
  every family. `scripts/identity-measure` stays the verdict of record.

Validated 2026-11-05 evening against CI measurements of record, model AND final takes, snapshot 20:10Z, live answers
(the last two over the local store's answers: the vault had locked), the head's judgements. Buckets: R-lost / r→w /
new-wrong; CI's final replays only its capture's clusters, the what-if's every family:

| Change (base → head), cc | CI model | what-if model | CI final | what-if final |
|---|---|---|---|---|
| title rule `fc7a64ef → 7005d9bb` uk | gained-right 6; LANDABLE | cure 3, gained-right 6, new-wrong 1 (Lowther "Swan Lake", billed now) | gained-right 1 | gained-right 6, new-wrong 1 |
| title rule `def6794a → 75d174ba` uk | 5 moved, R-lost 2 | 5 moved, R-lost 2 | 0 | R-lost 2 |
| agreement + model `385b1bdb → b030bb89` de | R-lost 255 | R-lost 107 | R-lost 30, new-wrong 1 | R-lost 130, new-wrong 1 |
| agreement + model `2d37f053 → 025aa73c` de | R-lost 45 | R-lost 28, new-wrong 61 ("League of Legends Worlds 26", billed now) | R-lost 21 (base's too) | R-lost 39, new-wrong 60 |
| directors-title `5622777d~ → 5622777d` uk | gained-right 1+ | gained 1 (`--verify` OK) | — | gained 2 (`--verify` OK) |
| pooled tie `d68bb565~ → d68bb565` de | 2 right→none (not billed now) | 0 (`--verify` OK) | — | 0 (`--verify` OK) |
| namesake window `40bacafc → 82d9dcb5` de | R-lost 126 | R-lost 29 | — | R-lost 43 |
| namesake rework `40bacafc → 2f864590` de | R-lost 292, r→w 8, new-wrong 1 | R-lost 185, r→w 4, new-wrong 1 | — | R-lost 207, r→w 5 |

Same verdict as CI every time (LANDABLE vs not; the title-rule case's one new-wrong is a listing CI's recording did
not hold, judged wrong since); counts differ by corpus (today's billings, not the recording's), and the final stage by
CI's capture-only replay. `--bisect 5622777d~4 5622777d --listing 'Institute of Contemporary Arts|Pereda: Perpetual
Motion' uk` named 5622777d in 2 steps, 320 s cold. Wall on the laptop, JVM phases of a whole side (corpus, context,
resolve, settle, prod) on a quiet machine: PL 29 s, US 31 s, UK 26-40 s, DE 40-75 s, ES ~45 s; a ref compiles once (~1-3 min) and JVM slots are often the
wait (the tool names who holds them). A head rerun through its kept JVM: UK 24 s (head 14 s); DE 13 s. DE, 2026-11-15
(31k listings): a cold ref pair 89-96 s (layout 3 s a ref, compile 14 s a ref -- the head's now beside the base's
resolve --, base JVM 34 s, head 25 s); a `.` change reaching no take 1 s (was 79-87 s); a `.` code change in a fresh
worktree 42 s (seeded compile 12 s, was 66-72 s unseeded), its rerun 14 s. The stage settle was
254 s on ES until the mirror's family answers were read in one batch (now 5-24 s a country).

## The pinned pair moves weekly

Every gate leg and `identity-measure` replays the pinned recording (`hermetic-<cc>.txt` on the `convergence-fixtures` release).
It moves by itself each Monday (the Sunday-night nightly recording sets `pin-hermetic`; its verify pins each country it
proves, a refused country keeps its pair), and on a manual `gh workflow run record-scrape-fixtures.yml -f pin-hermetic=true`.
**Takes, expected-takes or drift baselines shifting right after a move are the data moving, not the code:** read
`gh release download convergence-fixtures --pattern pin-moves.tsv -O -` (time, country, old run, new run; the last five are
on the Identity takes run's summary) before blaming a commit. A pair over 10 days old files the `pin-stale` overdue issue.

## poster-eval

`scripts/poster-eval` measures the venue-poster vote and veto (`PosterEvidence`) on prod's REAL candidate sets: every
model decision (`identity_model_families.decisions`) whose listings show a poster that counts (no Webedia/Cineamo id, no
kinoprogramm/kinoheld page: a feed's poster is its entry's), its members' trace candidates (not DENIED) plus its film,
and prod's take. Never evaluate a poster (or any) signal on a sample where the right film is always a candidate: the
2026-11-11 research sample said ~99.4% precision, prod's real sets ~92% (`docs/design/poster-evidence-evaluation.md`).

- **Data sources.** The LOCAL prod mirror (read-only) once, into `~/.cache/movies-posters/dataset.npz` (25 s; rebuilt
  when the mirror synced 6 h past it, or `--refresh`; `freshness` is checked first). Prod's filed poster answers give the
  hashes; a venue poster or film poster prod never filed is fetched (venue URL; TMDB w185 by `PosterHashing.chosen` over
  `/movie/{id}/images`, cached in `tmdb-images.json`) and hashed bit for bit as the worker does (`scripts/poster_hash.py`,
  vips; a PIL resize matches only ~82%), cached by image sha1. A variant needing lists not yet cached needs
  `secrets run movies TMDB_API_KEY -- scripts/poster-eval ...`.
- **Labels.** `identity-judgements.tsv` by member listing (its venue's row, else `*`): a vote is TP when its film is judged
  right, FP when its film is judged wrong, another film is judged right, or a non-TMDB film is judged right. Unjudged
  decisions with a take are WEAK labels (agree / disagree with prod), reported apart: prod's wrong takes agree by
  construction.
- **Speed** (2026-11-11, 4,365 clusters): cold (dataset extract + 7,126 images hashed, 483 fetched) 204 s; warm 1.6 s
  an evaluation (1.5 s with a 16-poster variant), 2.4 s coverage; the extract alone 25 s; a variant's new images print a progress line every 10 s (~35 hashes/s).
- **The 2026-11-11 baseline, reproduced.** The prototype (`prodval2-eval.py`) found pHash <= 4 at 142 TP / 13 FP
  on 371 judged clusters, and 155 / 13 with 16 posters. This tool, counting feed posters as the prototype did, finds 135 / 14
  on 370 judged clusters, and 150 / 14 with 16 posters (+15 TP, 0 new FP; the one new weak disagreement is the same PL
  Żuławski "Chocolat"). The difference is the mirror and the judgements moving in the 3 h between the two runs, and every
  single-candidate cluster now counted where the prototype sampled 600. Prod's vote-vetoed-by-a-poster rule, which the
  prototype skipped, moved nothing. With feed posters dropped, as `PosterEvidence.shows` drops them (the default), it is
  82 / 8 on 270 judged clusters and 97 / 8 with 16 posters: DE's judged clusters all show a Cineamo or Webedia poster.
  Cold, the 16-poster variant fetched 17k TMDB posters in ~23 min (~12/s, no 429).
- Not modelled: `ListingShape.stagesAWork` / `billsSeveral` (a relay's or a double bill's poster shows no film) and
  `editionsApart` (another edition's candidate is not compared) — Scala-only rules; their clusters are counted.

## title-trace

`scripts/title-trace "<raw title>" --country <cc> [--venue X] [--ref A [--ref B]]` (or `--batch FILE` of
`country<TAB>venue<TAB>raw title` lines, one JVM per ref for all of them) — no recording, no network: one
JVM over the code alone (a ref compiled once into the shared cache, as identity-slice does; ~5 s warm). Prints, in
production order, each step's own answer:

1. **ingest** — `TitleText.tidy`, the venue's own rules (`--venue`: a roster name or a unique part of it; an unknown
   name gets none), the format peel (`FormatTags.extractFormatTags`: tags, a filed article fronted) → the slot title;
2. **canonical tier** → the slot key (`sanitize`);
3. **search strip** — `recase`, each `TitleRules` / `ExtraTitleRules` rule that fired with its id and before → after,
   the format re-peel → the search query (`TitleNormalizer.searchQuery`);
4. **listing shape** — `NonMovieEventClassifier` (mystery incl. `isBareSneak`, non-screening, live, broadcast),
   `MultiFilmBill`, `ListingShape` (billsSeveral, quotes, stage work, house, relays, silent, programme slot), the
   pieces, and `billedBeside` against a film titled as each search candidate;
5. **searches** — the identity model's title and IMDb queries (`CandidateQueries`), `SearchTitles.candidates`;
6. **findings** — what `SearchQueryMarkersSpec` and `CinemaSlotInvariantsSpec` (title) would raise, before allowlists.

```
3. search strip — the lookup query (TitleNormalizer.searchQuery)
  recase (banner-aware): 'Pokaz przyjazny osobom z ADHD: Kandydaci śmierci' (unchanged)
    xtra-pp-przyjazny-audience [ExtraTitleRules, programmePrefix]: 'Pokaz przyjazny … ADHD: Kandydaci śmierci' → 'Kandydaci śmierci'
  = search query 'Kandydaci śmierci'
```

The listing's take needs its candidates and families: that is `scripts/identity-slice`, not this.

## venue-replay

`scripts/venue-replay <cc> <venue> [--recording RUN] [--ref A [--ref B]] [--title S]... [--fields] [--fixtures DIR]...
[--scrape [--date D]] [--prod]` — one venue's listings as each ref's code reads them, from a recording (default the newest
green; the cache identity-slice uses), never the network. Per listing: raw → clean title, search query, formats, year,
runtime, director, synopsis head, feed ids, detail URL, showtimes, where the detail fields came from (and `RE-READ … was`
for each field a re-read page moved), the CinemaSlotInvariantsSpec / SearchQueryMarkersSpec findings (their allowlists,
in e2e, may excuse one) and a `title-trace` line for a title a rule moved. Two refs: both, then every listing and field
that moved. One JVM per ref; ~8 s warm, ~14 s for two refs, ~2 min the first time a ref compiles.

```
- Trzy pożegnania   [search: Trzy pożegnania]                                     (d880f62cc~1)
    formats - · year - · runtime - · director Isabel Coixet · … · detail page re-read (client parseDetail)
    synopsis Scenariusz: Enrico Audenino, Isabel CoixetP
    CHECK CinemaSlotInvariants synopsis-is-credits: Scenariusz: Enrico Audenino, Isabel CoixetP
== d880f62cc~1 → d880f62cc
~ Trzy pożegnania
    runtime: '-' → '120'
    synopsis: 'Scenariusz: Enrico Audenino, Isabel CoixetP' → 'Po rozstaniu z ukochanym Marta, …'
```

What a recording can and cannot replay — it is prod's `cinema_scrapes` (the clients' PARSED output) plus the detail
pages the identity sweep read, never a scraper's listing pages:

- **Every venue**: its recorded row, read by the ref's code — slots, title rules, format peel, search query, checks.
  A title-rule or slot change shows; a listing-parser change does NOT (the row is what prod's parser made of it).
- **Detail pages, re-read by the ref's parser**: every `DetailEnricher` whose pages the recording holds (PL ~30
  clients, UK Cineworld + Flicks, US Alamo + Flicks; DE and ES record none), and a client with its own
  `parseDetail(html, url)` (Teatr Ziemi Rybnickiej) when `--fixtures` holds the page.
- **`--scrape`** re-runs `fetch()` itself, clock on `--date` — only over a tree holding the venue's listing pages: a
  client's checked-in fixture tree (`test/resources/fixtures/kinoheld` for Filmwerk Gütersloh, `--date 2026-10-11`).
- A request no tree holds FAILS (exit 3), named, whatever the client did with it — `--title` narrows to what you hold.

Code or data: both refs read ONE recording, so what moves is the code's; whether the venue's data moved between two
recordings is `scripts/recording-diff`. Cases pinned in `scripts.VenueReplaySpec` (`test/resources/fixtures/venue-replay/`).

## label-lookup

`scripts/label-lookup <cc> --title T [--venue V]` or `--film tmdb:N` (`--no-prod` skips the mirror, `--no-history`
each row's last-changing commit) — Python, no JVM, ~1 s. Reads the one judgements
file, `test/resources/fixtures/identity-judgements.tsv` (each row: verdict, state, scope, reason, judged, evidence),
and `expected-matches.tsv`, and prints:

- with `--venue`, the **effective verdict** per film, read as every gate reads it (`identity_judgements.label_of`: a
  `*` row covers the venue, the venue's own row overrides it), and a NOTE when two TMDB films come out
  right at one venue (Lalka at Kino Iluzjon: the 1968 film by its own label, the 2026 one by `*`'s);
- every **entry** with its verdict, note and the commit + date that last changed its line (`git blame`);
- **prod's take now** from the local prod mirror's `identity_traces` (`--no-prod` skips it), its freshness by
  `scripts/local-mirror/freshness`, each take judged by the labels — flagged when prod takes a film labelled WRONG, or
  misses one labelled RIGHT (UK "RBO: Romeo & Juliet" at Filmhouse Newlyn: labelled and expected tmdb:1702789, prod
  `none (Vetoed)`);
- the **identity judgements lint**'s findings that touch it (`scripts/ci/identity_judgements_lint.py`'s own rules),
  and the policy's named exceptions (`accepted-right-loss`) among its rows.

### The judgements file

Every gate reads it — the ratchet, the suspect gate, `MatchedTakesLabelSpec`, the takes check, the lint,
`label-lookup`, `identity-judge-cards`, `identity-slice --emit-case`. `expected-matches.tsv` beside it alone is
regenerated by the ratchet, never edited by hand. A new WRONG judgement is fixed or made known-wrong (with why) in the
same commit. The pre-push hook runs the lint (`judgements`), and the lint's own test runs it in CI.

ONE row per (country, venue or `*`, raw title normalised, film); columns `country venue rawTitle film verdict state
scope filmTitle reason judged evidence` (documented in `scripts/ci/identity_judgements.py`; the Scala reader is
`tools.IdentityJudgements`, both held to `identity-judgements-normalise.jsonl`). To record a judgement:

- right / wrong: a row, `state` `open`. A venue's row overrides the `*` row.
- a WRONG take that is served and has no safe fix: `state` `known-wrong`, `scope` the gates it stands in (`capture`:
  the unmatched-cluster ratchet; `served`: a leg's suspect gate; `rows`: MatchedTakesLabelSpec), `reason` why. Covers
  every venue billing the title. A scope no take needs any more fails as stale (capture, rows) or is named GONE
  (served): strike it. No scope covers an expected-hard-clusters file: the projection withdraws every judged-wrong
  take (`TakeJudgements.withdraw`), so the lint fails such an expectation as stale -- regenerate the file.
- a loss the takes check should accept: `state` `accepted-loss` with `reason`; of a take judged RIGHT only as
  `accepted-right-loss` (the lint names each on every run). A move to another film is accepted by judging that film
  right, or the old one wrong.
- `undecided` rows are the suspects standing since the suspect gate was armed (2026-10-13): never add one.
- **a judgement the user has not seen** (an agent's, not the user's own): put `AGENT-JUDGED` in its evidence, e.g.
  `AGENT-JUDGED 2026-10-23 (<task>): <the evidence>` — the gates read it like any row, and the **Agent-judged tab**
  (`/debug/review/agent-judged`, dev server) lists it for the user until they answer. Older spellings ("agent judged …",
  "judged 10-22 (agent, …)") are read too (`ReviewDigest.agentJudged`). Don't also list it in your report as "for the user".
- **a take that looks wrong (or right) that you did not judge**: a row in `test/resources/fixtures/identity-review-candidates.tsv`
  (`country venue rawTitle film filmTitle flagged evidence`; no gate reads it) — never an `undecided` row, never a
  "for the user" list buried in a report or `docs/identity-experiments.md` alone. The digest lists it until a row judges it.
- The user's digest answers (right / wrong / not a film) are written into this file as each is given, as `review page:`
  rows: a confirmed or overruled agent row is rewritten in place, its agent evidence kept after "was:". The user
  commits them with `scripts/review-commit`. The server that writes them is `scripts/review-server`, which runs in a
  worktree of its own (`~/projects/movies-review-labels`, branch `review/labels`) and tells the app its file through
  `REVIEW_LABELS_FILE`; never `sbt web/run` in the root checkout (the root-checkout guard refuses it). Land with
  `~/bin/agentctl land` from that worktree.
  The tab (`/debug/review/agent-judged?country=…&kind=agent|candidate`) shows each AGENT-JUDGED take and unanswered
  candidate as a review card: the agent's reason, the other judgements of the same billing, the `scripts/identity-judge-cards`
  evidence when `target/identity-judge/cards.md` exists, and Confirm / Reject / another film (the row is edited in place).
  "Land my verdicts" stays `scripts/review-commit`, then `~/bin/agentctl land`.

The lint (`python3 scripts/ci/identity_judgements_lint.py`, a second) fails a second row for one key — a listing judged
both ways, or a `merge=union` merge (`.gitattributes`) that kept both sides of one edited row — keys not normalised, a
word outside the vocabulary, and everything the old lint did.

A title is matched exactly (single-spaced) when any file holds it so, else as a part (case and accents aside:
`--title Emil` finds "Emil und die Detektive").

## recording-diff

`scripts/recording-diff <runA> <runB> [--country cc]... [--venue S] [--title S] [--limit N] [--corpus-only]` — two
"Record scrape fixtures" recordings (identity-slice's cache), per country, older first. ~3 s a country on the corpus;
the first comparison over a tree reads it once (~15 s UK) and keeps its manifest. Prints:

- listings added / lost, **RE-SPELLED** (a lost and an added title at one venue differing only by whitespace, case,
  accents, punctuation or truncation — each kind named) and **RE-TITLED** (the very same showtimes under another
  title: a feed's film name replacing the venue's);
- **FIELDS** lost / gained / changed on listings in both (synopsis, runtime, year, director, cast, originalTitle,
  `feed:<id>`), the venues moving most; **DETAIL PAGES** vanished or appeared per venue;
- **ORIGINS** whose refusal share moved (`scripts/ci/recording_health.py` over both trees);
- **MARKER SPELLINGS** new and gone (sneak, preview, pokaz, double bill, certificates);
- `--title`: each matching listing in both runs — "in both, spelled alike, fields alike" means the input did not
  move, so a take that moved between the runs moved by the code.

```
== DE  38498856157 → 38542338732  (venues matching «filmwerk»)
NEW DATA: 2 re-titled listings; 1 new marker spellings
RE-TITLED (the same showtimes under another title):
  Filmwerk Gutersloh: «Sneak_nov + Filmquiz» → «Sneak Over»
MARKER SPELLINGS NEW in 38542338732:
  sneak        «sneak over»  e.g. Filmwerk Gutersloh: «Sneak Over»
```

Measured 2026-10-14: 38363428661 → 38498856157 names «Pokaz przyjazny osobom z ADHD» a new `pokaz przyjazny` spelling
(PL), shows Cineworld's detail unchanged (UK, 94 % → 94 %, no origin moved) and Lieblingsmenschen's double space at
Astor billed alike in both; 38498856157 → 38542338732 shows that double space collapsed (RE-SPELLED, whitespace) and
the sneak re-titled to kinoheld's «Sneak Over».

## listing-history

`scripts/listing-history <cc> [--venue S] --title S [--since 7d] [--replay [--recording RUN] [--replay-limit N]]` —
one listing's take over time, ~15 s without `--replay`:

- **TAKES** per listing: the run of films with the moment and deploy of each change (listings of one billing moved
  alike collapse into one line); **FLIPS within deploy X** when a deploy changed it more than once (a flip per pod
  start: "The Ties That Bind Us" goes OwnMatch 1460982 → Corrected 1096642 within 30 s of every UK pod start);
- **DEPLOY** blocks: the worker image tags Prometheus saw (`kube_pod_container_info`) → commit and subject, each with
  its take-change lines (VictoriaLogs JSON fields; pre-10-14 text lines parsed from the message): kind, before → after,
  basis, confidence, projection mode and id, pod, reason;
- **LABELS** of every spelling the listing went by (`scripts/label-lookup --no-prod`);
- **PROD NOW** from the local mirror (read-only, after `scripts/local-mirror/freshness` and its lag): the
  identity_traces trace, the model family's decision, identity_agreements' verdict, identity_pins, the scraped listing;
- `--replay`: `scripts/identity-slice --key … --ref <deploy commit>` at every deploy that logged a change and at the
  one before it, all on ONE recording, in two views — **CI's** (`--families none`: no filed answers, as every hermetic
  leg) and **prod's** (its filed family answers) — each **REPRODUCED** (the take moves between the two deploys as prod's
  did) or **NOT REPRODUCED**. Reproduced only with filed answers = the CI-vs-prod gap; reproduced in neither = prod's
  own state (restored model, arrival order). One ref compiles at a time (~2 min a new one). Measured: CBeebies Panto
  at Cineworld Ashford on 9c8170f, recording 38363428661 — CI: NOT REPRODUCED (ca4059b takes none too); filed answers:
  REPRODUCED (ca4059b tmdb 1710881 → none), prod's 213 lost takes CI never saw.
  `LISTING_HISTORY_SLICE=<other checkout>/scripts/identity-slice` replays with another identity-slice — needed while
  this checkout's tool files no longer compile at the deployed refs (from 83b869548, `FiledAnswers` reads
  `Capture.live`, which refs before it lack: every ref before it fails to compile).
  Where the local prod mirror is readable a third view replays with **prod's state now** (`--prod-mirror`).
  `--replay-limit N` (default 6) bounds how many deploys are replayed.

## flip-timeline

`scripts/flip-timeline <cc> --venue S --title S [--since 7d] [--dump FILE | --from FILE]` — ONE timeline of what moved
a listing's take, ~30 s, read-only: the mirror's `identity_history` (after `scripts/local-mirror/freshness`) and
VictoriaLogs / Prometheus over `ssh monitoring-1`. Rows, in time order:

- **PROJ** each projection that wrote a take of it: trigger (scrape / answer / film-change / boot / periodic / retry),
  start → end, agreement phase, pod, build (the `identity projection:` summary lines);
- **TAKE** each take change: before → after, stage, basis, decided_by (and what it was), the trace's rules, members of
  its decision and who **joined** or **left** it, cause, build; `awaits` / `unanswered` when the history keeps them; a
  change older than the history's week comes from its take-change log line (`VictoriaLogs only`);
- **ASK** every family ask filed for its title (the agreement question markers) and the record asks filed during a
  projection of it: family, answered or failed, **inline** (filed while a projection of it ran, from its agreement phase
  on; sent ≈ the phase's start) or **queued**; **LATE** under one filed after that projection gave up waiting
  (agreement start + `AgreementStage.AskNowWithin`, 5 s) — the two-step write;
- **LIST** a member listing published within a minute of a projection of it; **READ** a TMDB answer its take read;
  **HIST** the inline-ask histogram around a dropping projection, where it has samples.

**REVERSALS** classifies every X → Y → X, first match wins: **DEPLOY/RESTART** (a boot projection on either side, or the
build or pod changed), **LATE-ANSWER** (the restoring projection answer-triggered and an ask of the cluster filed late;
for a `poster:vote` restore it says *inferred* — poster answers are not in `identity_history`), **SIBLING/POPULATION**
(the decision's members moved, or a member was re-published between them), else **RULE** (the same inputs decided
otherwise). Validated 2026-11-05 on the hand-reconstructed cases: DE Abaton «Geister» 11-02 LATE-ANSWER (metacritic's
title answer +8.8 s into the agreement phase), UK ARC Stockton «Hay Fever» 10-30 ×2 LATE-ANSWER (inferred, poster),
DE Abaton «Eternity» 10-31 DEPLOY/RESTART, Lichtblick «Buddies» (the drift lattice) SIBLING/POPULATION.
`--dump` keeps what was read; `--from` prints from it (the self-test's fixtures, `scripts/testdata/flip-timeline/`).

`--venue` and `--title` match case and punctuation aside («(IMAX) Sinners» finds «IMAX Sinners»), either may be left out:
the take changes are paged in whole (400 a call), a family's siblings are read at any size (200 ids a call).

**`--all`** (no `--venue`/`--title`) reads every take change of the country, finds every reversal by the flip-prediction
backtest's definition (a listing's change that goes back to the film its previous change left, restored within 24 h),
then reads projections, asks and member publications around those only (~1–2 min). It prints the per-class count table
and a line per reversal (`--summary`: the table only; `--tsv [FILE]`: a row per reversal). Asks are matched by the
listing's clean title (brackets dropped), the record asks its family filed after the first of those, and the poster asks
its decision compares (its members' trace candidates' `poster|film|N`, their own venue posters); a class beyond
the four above is **UNCLASSIFIED**, always with its reason: no projection line found, or an answer-triggered restore
with no ask naming the title (asks are keyed by the resolver's search title, which the listing's text may not spell).
Validated 2026-11-06: DE 132 reversals (70 LATE-ANSWER, 50 DEPLOY/RESTART, 9 SIBLING/POPULATION), Geister's 56 all
LATE-ANSWER; UK 105 (49 LATE-ANSWER), «(IMAX) Sinners» 22 LATE-ANSWER and 2 DEPLOY/RESTART (a boot restored them).
2026-11-13: US 107 reversals, all UNCLASSIFIED until the poster asks were read, then all LATE-ANSWER (a candidate's
poster filed after the projection gave up: «Parkway Drive: Home» x83, «Game» x24 on «I'm Game» / «Blind Game»).

## identity-slice --explain

`scripts/identity-explain <cc> …` is its alias (prod's take-change `repro` lines printed it until a355c464e).

Prints, per matching cluster: the billing (title, clean/search title, year, runtime, directors, catalogue ids)
and venue page facts, listings billed alike collapsed; the **captured** model decision; the cluster
**re-resolved by the code** (family keys and why, the chain into its family, every candidate with its
signals, each acceptance rule's refusal, the blocker); the **agreement stage** by the code (basis, fill rule,
guards passed, signals); the take(s) and their verdict in the judgements.

- Selectors are substrings, case and accents aside. At least one of `--venue`/`--title`.
- With `--ref`, each ref's tree is laid out once under the cache (sources by `git archive`, compiled classes
  seeded from this checkout by APFS clone) and compiled incrementally — ~1.5 min per new ref, then ~17 s a call.
  This checkout's `IdentityExplain.scala` is dropped into each ref, so a ref from before the tool works.
- Both refs replay the SAME capture: the comparison is the code's, never the input's.
- Model decisions are CAPTURED (whole-corpus resolve at capture time); a model-side change shows in the
  "re-resolved" section, which resolves the capture's listings alone (neighbours outside the capture missing).
- Not in the capture → the model matched it: use `scripts/identity-slice` (any listing, model decisions re-resolved by
  the code against the whole corpus's context). `scripts/convergence-local.sh` only for what the pipeline itself does.

## identity-ratchet-report

Reads the `identity-ratchet` artifact (`ratchet-takes.tsv`: status, country, venue, rawTitle, film, title,
basis, ids, was, explanation) that the ratchet (`scripts.UnmatchedClustersRatchet`, and its spec) writes and the capture workflow uploads.
Statuses: WRONG, UNJUDGED, MOVED (an expected right take now takes another film; `was` names the old one),
LOST (takes none), NEW (right, not yet in expected-matches.tsv), RIGHT. A run from before the artifact
existed is parsed out of its pull-request job's log (no explanations then).

## identity-judge-cards

One card per (country, billed title, film taken): listing side vs record side (title, original title, year,
runtime, directors), the venue's catalogue ids, a synopsis snippet, why it was taken. Suggests a verdict ONLY
when decisive — RIGHT: venue catalogue id names it, or year ±1 and a shared director; WRONG: catalogue id
names another film of that database, runtime >30% off, a short billed as a feature, a record dated ≥2 years
after the year billed, or year AND directors both disagreeing. A card with reasons both ways stays open.

- Writes `cards.md`, `labels-draft.tsv` (decisive suggestions, each noted `— CONFIRM`) and `open.tsv`.
  The drafts are `identity-judgements.tsv` rows; it never touches the file itself: confirm a draft row, then copy it in.
- `--all` cards the judged takes too and prints how many decisive suggestions disagree with the labels —
  run it after changing the rules.
- Records the capture never read come from TMDB live when `TMDB_API_KEY` is set (`--live` reads it from the
  Touch ID vault); otherwise they stay unknown and the card stays open.

- It also shows each take's `SuspectTakes` reasons (fragment, era, runtime, sequel, feed id, weak fill route) —
  for the judge to weigh; they never decide a suggestion.
- Expect few decisive cards: most billings state no year or director (PR #230, 2026-10-13: 8 of 158 cards). The
  card's value is the evidence on one page; the suggestion is a bonus.

## Querying take-change logs (live, VictoriaLogs)

What prod's projection moved, and why, without a capture. The worker logs JSON, which Vector turns into
fields (`tools.JsonLineEncoder`, `services.identity.TakeChangeLines`), so filter and group on FIELDS, never a
regex over `_msg`. Every worker line carries `country`, `build` (the image's commit) and, inside a projection,
`projection_id` + `projection_mode` (whole / periodic / changed) + `projection_trigger` (`deploy`: a pod's first
projection, `periodic`: the hourly reconcile or the period's, `scrape` / `answer` / `film-change`: what asked for one of
what moved, joined by `+` when several did, `retry`: an unsettled one run again). Lines logged before 2026-10-14 are text
only and have none of these; `projection_trigger` and the take lines' ids below from the 2026-10-22 builds on.

- **`identity take change: <kind> …`** — one per listing whose TMDB film moved (up to 2,000 a tick): `kind`
  (lost/changed/gained), `venue`, `listing`, `film_before`/`film_after`, `tmdb_before`/`tmdb_after`,
  `title_before`/`title_after`, `basis`, `confidence`, `reason_first`/`reason_last`, `rules` (accept:/pooled:/
  veto:/join:/apart:/refused: ids), `blocker`, `runner_up`, `fallback`, `unanswered`, `previous_basis`/
  `previous_confidence`/`previous_reason` (the take before; absent after an index rebuild), and — ids and numbers, so
  "why did this listing change" is one query — `stage` (`model`, `relay`, `pin`, `agreement`, `poster`, `broadcast`,
  `fill`, `catalogue`, `correction`, `event`), `decided_by` (the one rule: `accept:sole-work`, `pooled:<rule>`,
  `veto:<id>`, a blocker such as `search:found-nothing` / `rule:<why>`, `agreed:imdb+wiki`, `fill:<rule>`,
  `correction:families+poster`, `withdrawal:filmweb`, `poster:vote`, `pin`), `title_rules` (`title:<title-rules.tsv
  id>` and `format:<tag>` the title took), `score` (the node's own probability of the film it weighed), `runner_up_tmdb`
  / `runner_up_score` / `margin` (the best other film it weighed, and score minus its score), `trigger` (the
  projection's, or `review` when a pin decided either side), `cause` (why it moved, `services.identity.TakeCauses`:
  `evidence` — a listing the take rested on left or was re-published otherwise, an answer was filed or a stored film moved;
  `code` — none of that, and the decision moved: a build's first projections, or its own decision replaced; `regrouped`
  — the store moved the listing; IdentityBuildNetLosses pages on `code` alone; lines from before 2026-10-25 have
  none), `previous_decided_by` / `previous_runner_up_tmdb` and
  `runner_up_won` (`true`: the film taken now is the one the take before beat), `listing_year`/
  `listing_runtime`/`listing_director`/`listing_original_title`, and `repro` — a ready
  `scripts/identity-slice <cc> --key 'venue|raw title' --ref <build>` line (any listing, matched or not; lines logged before
  2026-10-14 name `scripts/identity-explain`, now an alias of `identity-slice --explain`, which finds the listing only if
  the capture holds it unmatched).
- **`identity listing unplaced: …`** — one per listing still published that a projection's writes moved off its stored
  film onto NONE (`LiveProjectionIndex.unplaced`): no take change, so no `kind`; `event` = `unplaced`, and the take
  lines' own `venue`, `listing`, `film_before`, `tmdb_before`, `title_before`, the decision's fields (`basis`,
  `decided_by`, `rules`, …), `trigger`, `repro`. `_time:7d event:=unplaced | stats by (country, basis) count()`.
- **`identity take change: summary …`** — one per tick that moved any: `take_changes`, `lost`, `changed`,
  `gained`, `logged`, `by_basis`.
- **`identity projection: …`** — every written tick: `listings`, `films`, `written`, `retired`, `declined`,
  `take_changes`, `seconds`, `scoped`, `retired_films`, `declined_films` (first 50 ids).
- **`identity suspect takes: counted …`** — `suspected` and `suspect_<signal>` per signal, under the
  projection's id.
- **`identity rule firings: counted …`** — per written whole-corpus projection: `listings_counted`, `rules_fired`,
  `rules_<kind>` (title, accept, veto, …). The per-rule numbers are Prometheus counters, not log fields:
  `kinowo_worker_identity_rule_fires_total{country, rule}` (live listings each rule id fired on, added up per counted
  projection) over `kinowo_worker_identity_rule_counted_listings_total{country}` — Grafana "Identity rules" panels
  (worker-diagnostics). A rule's share: `sum by (rule) (increase(kinowo_worker_identity_rule_fires_total[1d])) /
  scalar(sum(increase(kinowo_worker_identity_rule_counted_listings_total[1d])))`. Dead in prod vs dead in the
  recordings, per title-rules.tsv row: `scripts/rule-firing-prod [--window 7d] [--country cc] [--all-kinds]`.

Run from a shell (or paste the query into https://logs.kinowo.net):

```
q() { ssh monitoring-1 "curl -s http://10.20.0.11:9428/select/logsql/query --data-urlencode 'query=$1' --data-urlencode limit=${2:-50}"; }
```

| Question | LogsQL |
|---|---|
| What moved, by kind and basis, per country | `_time:24h kind:* \| stats by (country, kind, basis) count() n \| sort by (n desc)` |
| Lost takes in one country, by basis | `_time:24h country:uk kind:lost \| stats by (basis) count()` |
| …and what took them before | `_time:24h country:uk kind:lost \| stats by (previous_basis, basis) count()` |
| The last 20 changes at a venue | `_time:7d kind:* venue:="Cineworld Leigh" \| sort by (_time desc) \| limit 20 \| fields _time, kind, listing, tmdb_before, tmdb_after, basis, previous_basis, repro` |
| Every change of one film | `_time:7d kind:* (tmdb_before:=550 or tmdb_after:=550) \| fields _time, country, venue, listing, kind, basis` |
| Changes since deploy X | `_time:24h build:=<sha> kind:* \| stats by (country, kind, basis) count()` |
| Before vs after a deploy | `_time:3d country:pl kind:* \| stats by (build, kind) count()` |
| Which rule took (or refused) them | `_time:24h kind:gained \| stats by (rules) count() n \| sort by (n desc) \| limit 20` |
| One tick, whole | `projection_id:="2026-10-14T09:12:03.120Z" \| fields _time, _msg` (any line's `projection_id`) |
| Why did this listing change — one line | `_time:7d kind:* venue:="Kino Muza" listing:="Lalka" \| fields _time, kind, tmdb_before, tmdb_after, stage, decided_by, previous_decided_by, score, runner_up_tmdb, runner_up_score, margin, trigger, title_rules, build, repro` |
| All changes caused by rule X (as the deciding rule) | `_time:7d kind:* decided_by:="accept:sole-work" \| stats by (country, kind) count()` |
| …by rule X anywhere in the trace (vetoes, cannot-links, refusals) | `_time:7d kind:* rules:"apart:learned-listing-listing-probability-below-the-cannot-link-cut" \| stats by (country, decided_by) count()` |
| …by a title rule | `_time:7d kind:* title_rules:"title:search-programme-prefix" \| fields _time, country, venue, listing, kind, decided_by` |
| Listings where the runner-up won after deploy Y | `_time:3d build:=<sha> kind:changed runner_up_won:true \| fields _time, country, venue, listing, tmdb_before, tmdb_after, previous_decided_by, decided_by, margin` |
| Which stages moved takes after a deploy, and by what | `_time:24h build:=<sha> trigger:deploy kind:* \| stats by (country, stage, decided_by) count() n \| sort by (n desc)` |
| Near-misses: changes decided by a thin margin | `_time:24h kind:* margin:<0.05 \| fields _time, country, venue, listing, decided_by, score, runner_up_tmdb, runner_up_score` |
| What a scrape vs a filed answer moved | `_time:24h kind:* \| stats by (country, trigger, stage) count()` |
| What build Y's code moved, apart from what left | `_time:24h build:=<sha> kind:* \| stats by (country, cause, kind) count() n \| sort by (n desc)` |
| Tick sizes over a day | `_time:24h "identity take change: summary" \| fields _time, country, take_changes, lost, changed, gained, logged, by_basis` |
| Retired / declined films | `_time:24h "identity projection:" retired:>0 \| fields _time, country, retired, retired_films, declined_films` |
| Suspect-take counts | `_time:24h "identity suspect takes: counted" \| fields _time, country, suspected, suspect_fragment, suspect_era, suspect_runtime` |

`\|` is the table's escape — type `|`. A field missing from a line (`tmdb_after` on a `lost`) is absent, not
empty; `kind:*` keeps only take-change lines (the summary has no `kind`).

## What they replaced (measured 2026-10-13)

"Why did DE CineStar's «Herr der Ringe - Rückkehr des Königs (ext.)» take the 2025 short, and does 3e5a58e16 fix
it?" — without the tools: fetch recording 38363428661's DE tree (370 MB, 5 GB unpacked) 189 s, lay out and compile
the old commit fresh and run an ad-hoc spec 142 s — 331 s of mechanics for ONE ref, before writing the spec or
reading the answer. With them: `scripts/identity-slice de --explain --venue cinestar --title "(ext.)" --fixture
origin/chore/identity-capture --ref 3e5a58e16~1 --ref 3e5a58e16` — 186 s cold for both refs, 37 s warm, and the
answer is on screen: `filled by venues.current … guards passed: …, title.anothersOwn …` before, no film after.

Judge cards for PR #230's 262 UNJUDGED takes (158 cards): ~40 s warm.
