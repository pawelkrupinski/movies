# identity-slice: one listing's identity, reproduced in seconds

`scripts/identity-slice` answers "why does this listing take (or not take) this film, and does commit X change
that?" for ANY listing — matched or not, model or agreement — from a recording, without booting the pipeline.
`--explain` (alias `scripts/identity-explain`) replays only the unmatched-cluster capture; `scripts/convergence-local.sh` replays a
whole country through the pipeline (10–90 min). The slice sits between them.

## What a slice is

A directory, cut from ONE "Record scrape fixtures" recording (`--recording RUN`, default the newest green one):

| file | holds |
|---|---|
| `rows.json.gz` | the recording's own scrape rows for the slice's listings (`CorpusFixture` format) — made listings again by each ref's own code, so a title-rule or normaliser change shows |
| `slice.json.gz` | the seeds (selected listings), the core and context keys, the recording and its `recordedAt` |
| `http.jsonl.gz` | every HTTP request the decision made of the recording, with the recording's outcome: body, bytes, remembered failure, or GAP |

- **Core**: the seeds' whole families as the whole-corpus resolve formed them (title, search-form, original-title
  and matched-film block keys: `Resolution.familyOf`). Resolved with `IdentityResolver.resolveRegion` — the
  incremental model's own A3 seam: a family decided against the corpus context decides as the whole resolve does.
- **Context**: every other listing whose node carries a `CorpusContext.Reads` key a core node reads (title key,
  title/search group, title shape). Never resolved; the core's `CorpusContext` is derived from core + context, so
  `recurringSegment`, banner spread, title groups and same-titled reach read as over the whole corpus.
- **Answers at the HTTP seam** (`tools.SliceHttp`): recorded below every client, so the slice holds whatever the
  code at ANY ref asks — TMDB search/movie/alt-titles, IMDb suggestions and GraphQL, Wikidata, Metacritic, RT,
  Filmweb, Cinemeta, Letterboxd, posters' bytes, venue detail pages — and never an answer the recording lacks.
  A recording GAP replays as the gap (the lookup reads `Unknown`, as the leg reads it) and is printed UNANSWERED.
  A request the slice does not hold FAILS LOUDLY (exit 3, named), unless `--recording` is given to widen from.
- **Filed answers** (`tools.FiledAnswers`, `filed.json.gz`): a recording holds NO family answers — prod files them in
  `identity_family_answers`, and no hermetic leg replays them (every leg's takes dump holds zero Agreed/Filled/Poster
  takes). Without them the agreement stage agrees on nothing. The slice reads prod's filed family answers, IMDb finds
  and the capture's live-filled TMDB answers from an unmatched-cluster capture (`--families`, default this checkout's
  `identity-unmatched/<cc>.json.gz`), only where the recording has no answer, keeps exactly those it read, and prints
  them as `FILED, NOT THE RECORDING'S`.
- **Clock**: the recording's `recordedAt` (`prod-coverage-<cc>.json`): season, anniversary and wait rules read it.

## How it decides

1. The recording opened Mongo-free (`tools.RecordedCorpus`: tree → remembered verdicts → gap leaf — the chain
   `IdentityShadow` and the capture use).
2. Once per (recording, country, CODE): the whole corpus resolved (`IdentitySlicing.index`, ~25 s for DE idle, ~50 s (probe: scripts/identity-slice <cc> --explain (the index build's wall time), base: 2026-10-15 bc85654ba, the figure as stated here)
   under load) and kept as `index-<cc>-<code key>.json.gz` — each listing's family and each node's context keys. The
   code key (`Keys.code_key`, scripts/identity_slice_cli_keys.py) hashes what resolves it: the ref's main code, `worker/src/fixtures`, the build,
   and this checkout's tool files dropped in — never the commit, so a commit or an edit changing no code (a judgement,
   a spec, a doc) reads the index another made. Measured 2026-10-15: recording 38547714686 held 252 indexes made under
   252 commits and worktree edits, 12 of them distinct.
3. Per slice: model (`IdentitySlicing.resolve`), then the agreement stage with its family question rounds, posters
   and catalogue fills answered through the same fetch (`IdentitySlice.decide`). Extraction decides through a NOTING
   fetch; what it read is the slice. A slice extracted at a second ref is merged (union), so one slice serves both.
4. Replay: the same decision through `SliceHttp.Replaying` — ~1 s a slice. (probe: scripts/identity-slice <cc> --venue V --title T (a replayed slice's wall time), base: 2026-10-14 c782ace82, the figure as stated here)

Each ref runs in ONE JVM with this checkout's tool files dropped into its tree (`identity_tree`, shared with
`--explain`), so a ref from before the tool works; both refs replay the same recording. Those files must therefore
compile against OLD code too — they may read nothing a ref from before them lacks (83b869548's `Capture.live` broke
every older ref until FiledAnswers read it off the file; 2026-10-17/18's `Listing.properTitle` and TitleFacts until the
tools reached them by name through `services.identity.OlderRefs`). `scripts/identity-slice --compiles REF` (and
`scripts/title-trace --compiles REF`) checks one; `scripts/identity-slice-old-ref-test.sh` checks identity-slice at
c2974e3aa (2026-10-12) and title-trace at its first commit e90d2b498 (2026-10-14; `OLD_REFS` for others) — run it after
changing a tool file.

## Modes

- two `--ref`s: side by side, then every moved listing with its labels.tsv verdict.
- `--batch FILE`: many slices in one JVM per ref, `--threads` at a time in the batch's order, moves tallied CURED / LOST /
  NEW-WRONG / WON / unjudged. Each slice's result is kept per (recording, ref, tool files, filed answers, the labels about
  its listings) and read back by every checkout (`--fresh` decides again); `--serve` keeps the ref's JVM, recording and
  index between batches.
- `--bisect A..B`: binary search over `rev-list --first-parent`, one ref compiled at a time.
- `--emit-case`: copies the slice to `test/resources/fixtures/identity-slices/` with the film labels.tsv calls right
  (never the current take; refused when unjudged); `IdentitySliceCasesSpec` replays every pinned slice.
- `--orders N`: the slice also fed to the INCREMENTAL model (`IncrementalResolver`, the worker's path) in N
  shuffled arrival orders, a few batches at a time, model and agreement — every listing whose take an order moves
  from the whole resolve's is named. The nondeterminism check.
- `--modes N`: the periodic projection's agreement against N CHANGED projections' — the same stage applied again
  after scrapes of a random half of the venues, every listing still read and the re-scraped venues' read again, as
  `IdentityProjection.tickChanged` hands it (`IdentitySlicing.changedRead`: the intake's `Read.Changed` keeps every
  venue it did not re-read) — every listing a changed projection flips is named.
- `--faithfulness capture`: the capture's agreement-taken listings (Agreed, Filled, Poster, Broadcast, Catalogue),
  as this code's agreement takes them over the captured model decisions, each sliced alone and compared — end to end,
  and the agreement stage alone over the captured model decisions.
- `--log '<json>'`: a prod take-change line → country, venue, listing, build.
- `--faithfulness RUN`: a sample of a convergence leg's listings, each sliced alone at the run's commit and pinned
  recording, compared with the leg's own final takes (`convergence-diagnostics-<cc>-convergence/<cc>-takes`).

## Incremental drift: `--drift`

`--orders` and `--modes` hold one slice to order independence; `--drift` holds the WHOLE recording to the property
production depends on: **the state kept event by event ends where a whole resolve of the same listings ends**
(`scripts.IdentityDrift`). It replays, per seed, what a worker meets:

- a boot (`IncrementalResolver.restore`) over 70% of the venues, with 15% of TMDB's searches, records and venue pages and
  of the families' filed answers not filed yet (`Gate`, `GatedDocuments`): a deploy's new questions;
- projections after every event — the agreement stage kept between them, with production's correction budgets — while
  answers are filed a part at a time (each an `AnswersChanged` event, as the fill files them), new venues arrive, half the
  venues are re-scraped (`republished`), 3% of the listings leave and come back;
- two deploys: a new model and a new stage over the stores, every family and verdict written as its BSON document and
  read back (`StoredAsWritten`), the second deploy under other rules (every family and verdict outruled);
- `settled` (every answer filed, the stage applied until it asks nothing and has no backlog), then twice a re-scrape
  tick, a deploy's first projection and the tick after it.

At each checkpoint every listing's film is compared with the whole resolve's (`IdentityResolver.resolve`, a fresh stage
asked to its fixpoint, past every partial wait). A divergence names its checkpoint kind and class (`deploy: incremental-
only take (whole BelowThreshold, incremental Agreed)`); `test/resources/fixtures/identity-drift-allow.tsv` lists the
intended ones with their reasons (none today). Each seed's SCENARIO -- what the harness drew: the arrangement and every
fill draw (`IdentityDrift.Scenario`) -- is written as `scenario-<cc>.tsv` and its digest printed, so the differential gate
can hold head and base to the same one (`scripts/ci/drift_scenario.py`; a mismatch is a harness error, never flips:
docs/design/identity-no-drift.md, "The scenario guard"). Every hermetic leg's `takes` row runs it on the pinned pair
(`scripts/ci/identity-drift-check.sh`) and fails on a divergence; production's live state gets the same comparison after
each nightly recording, on CI (`scripts.IdentityLiveDrift` in `.github/workflows/identity-live-drift.yml`: the recording
resolved whole against the films prod was screening as it was recorded, `kinowo_identity_drift_listings`, the
`IdentityIncrementalDrift` alert) — the worker's own nightly check (`IdentityDriftCheck`) OOM-killed worker-us.

FLIPS: an end state cannot show a take that moved and came back (A -> B -> A), and prod's regression watch counts exactly
those (`kinowo_identity_listing_flips`: UK "The Stranger" at Riverside Woodbridge, 1429348 <-> 848791; PL "Ktoś całkiem
obcy", a listing joining a corrected take served the model's film until its answers came in). So every listing's served
take is recorded at every projection of the replay, settle rounds included (`services.identity.TakeFlips`, only changes
kept), and a listing whose take goes back to a film it left, moves to another film more than once (no film between two
takes of one is a take lost while answers were missing, not a move), or changes at a step where none of its deciding
inputs changed (no answer filed, no rules changed, its model cluster the same — its members, and at a step that moved
listings the model's take of it, since a family reads the corpus beyond its listings: an interim take a pending
correction overrides) is a FLIP: one line naming its films, the steps and each take's deciding path, in `flips-<cc>.tsv`
and the report. Any flip fails the row; `test/resources/fixtures/identity-flips-allow.tsv` stays empty. The replay's stage
asks its families inline as the worker's does (`InlineFamilyAsks`), so a take the worker reads its answers for at its
first apply is not served the model's film here for a queue round.

What it found first (recording 573, 2026-10-22): the agreement's stored verdict kept an agreed film as its title and year
alone, so a stage brought up by a deploy took films its first decision had refused on the record's other facts — DE
Museum-Lichtspiele's "… Eröffnungskonzert - Raíces" ('Roots', whose original title is the billing's last piece), taken
by every deploy that kept the verdicts and lost by every one that outruled them (prod's Wawrczeck, Spieleabend and
Rückenwind alternated the same way, deploy by deploy). Verdicts now keep the whole record (`IdentityAnswerBson`, the one film format). And a model
take's correction read while TMDB had not answered the take's own record was kept as final: UK Chichester's "The Ties
That Bind Us" stayed the model's film after the record was filed, until a deploy read it again (seed 2). Such a
correction now waits, as a fill read blind does. Over all five countries, two seeds each, nothing else diverged; UK
"Notre-Dame de Paris" (the 1956 Hunchback by a same-title join) and DE "Rose" (model takes flipping while a deploy's
new questions were unanswered) did not reproduce as a settled divergence on the recording — the nightly production
check is what watches them.

## Answer coverage: every pinned slice holds what it asks

A pinned slice answers only what it was cut with. A resolver, title-rule or shape change that makes a listing ask a new
search -- a banner head, a proper-name search, the agreement's lookups for a listing it now leaves unmatched -- fails
`IdentitySliceCasesSpec` with "lacks answers", for the first five requests of the first case only; Unmatched C's banner
shapes turned main red twice that way (#2180: the Halstead, then the Keswick case), each found a push after the last.

`scripts/identity-slice-coverage` (`scripts.IdentitySliceCoverage`) replays EVERY pinned slice -- the cases under
`identity-slices/` and the drift slices under `drift-slices/<cc>/` -- at the checkout's code from its own answers alone,
and names every request each asks that its fixture lacks, all at once (exit 1, with the line to run). `--repin` tops each
lacking slice up from ITS OWN recording (the one in its `slice.json.gz`, fetched into the shared cache when absent):
decided again with the recording behind it, every answer it lacked noted, its `http.jsonl.gz` rewritten -- round after
round until it decides alone lacking nothing. Only the answers move: listings, context, filed answers and `expected.tsv`
stay as pinned (`scripts/identity-slice-refresh` re-cuts a case whole when its listings must move too). After a re-pin,
`IdentitySliceCasesSpec` says whether the takes still hold; commit the `http.jsonl.gz` files with the change.

The pre-push hook's identity area runs it FIRST (`scripts/hooks/local-tests.txt`'s `identity first` line), ~30 s warm, ~2.5 min under load, (probe: scripts/hooks/pre-push --range <A..B> (the identity first line's wall time), base: 2026-11-05 f3c72a0a6, the figure as stated here)
before the area's specs: a missing answer refuses the push naming every slice and request, not main a case at a time. A
drift slice is replayed by the whole decision here (its spec replays the incremental sequence, 12 seeds, and reads a
miss as unknown, saying so): a miss only the incremental sequence meets is `--emit-drift-slice`'s cut to close.

## A red seed becomes a slice

THE DRIFT GATE HAS TWO TIERS (the owner, 2026-10-31):

- **The fast gate: the committed drift slices, seeds 1–12, on every run.** `scripts.IdentityDriftSlicesSpec` (the unit
  suite's worker rows) replays every slice under `test/resources/fixtures/drift-slices/<cc>/<name>/` through the
  incremental sequence on seeds 1 to 12, each from its own answers alone, and fails naming the slice, the seed and the
  one line that replays just that:
  `sbt "worker/Test/runMain scripts.IdentityDrift <cc> --slice test/resources/fixtures/drift-slices/<cc>/<name> --seed N"`.
- **The wide net: the convergence legs' `takes-drift-1` / `takes-drift-2` rows, on ROTATING seeds.** Each row replays the
  whole pinned recording on its run's seed (`scripts/ci/drift_seeds.py`: run N replays seeds `2(N-1) mod 64 + 1` and the
  one after it, so every seed of 1..64 is replayed within 32 runs, and a rerun of a run replays the same two). Seeds 1
  and 2 alone let UK "Swan Lake" (red on seed 3 only) and a Cosi/Fishguard flip (seed 11 only) through; slices replaying
  seeds 1–12 found both. The job names stay; a red names its seed in the ::error title (`identity drift (de, seed 37)`),
  `verdict.txt`, the step summary and the leg's commit status, with its reproducer —
  `IdentityDrift de --seed 37` (`scripts/ci/identity-drift-check.sh` locally with `DRIFT_SEED=37`, or on CI:
  `scripts/identity-drift-ci --countries de --seeds 37`), and the drift slice of each red listing that already has one.
  `scripts/identity-drift-ci --for-red <run>` replays the red run's own seeds, `--against main` main's run's: a row is
  only ever held against the same seed.

**A red seed found anywhere is cut into a slice and committed**, so the fast gate covers it on every run from then on —
never left to the rotation to come round again in 32 runs:

1. Name the listing from the red (the step log's divergence or flip line: `venue | raw title`).
2. Cut it, with this checkout's code: `scripts/identity-slice <cc> --venue "<venue>" --title "<raw title>"
   --emit-drift-slice` — the listing, its families and corpus context and every answer the replay reads (cut closed:
   round after round until it lacks none), into `test/resources/fixtures/drift-slices/<cc>/<name>/`.
3. Check it reproduces BEFORE the fix: `sbt "worker/testOnly scripts.IdentityDriftSlicesSpec"` fails on it, naming a
   seed of 1–12. A slice is a few listings, not the corpus, so the corpus's red seed is not the slice's: the slice's 12
   seeds are what hold it. A slice that replays clean on all 12 does not pin the red: say so in the fix's commit (the
   red's seed and the corpus reproducer), and widen the cut (more context) until it does.
4. Commit the slice with the fix (`scripts/ci/commit_rules.py`'s driftguards refuse a drift red's `Fixes-Red:` without
   it, or `Drift-Slice: none -- <why>`). After the fix every slice passes on every seed; the slice stays, a regression
   test.

## Faithfulness, and what it does not cover

The slice is faithful when its take equals the whole leg's. Where it is not, the harness says which: the leg's
cluster holds listings outside the core (widen: `--widen 1`), or same members and a different take (context the
slice lacks — corpus-wide facts such as houses and venue titles learned across the corpus, agreement neighbours).
Measured 2026-10-14: model takes against the convergence legs (run 38529260149), 298 of 300 (PL, DE, UK, ES, US;
the 2 UK RBO misses agree one ring wider). Agreement takes against the unmatched captures' replays (recording
38363428661), the stage alone over the captured model decisions 180 of 180; end to end 170 of 180 — DE's 10 misses
are listings the CAPTURED model decided with an IMDb suggestion the capture asked live and kept nowhere (its
recording gaps it, the capture does not hold it), so this code's model leaves them unanswered and the agreement waits.
Captures from 2026-10-14 on keep those answers (`live`: every TMDB/IMDb response the whole resolve read live,
`LiveGapLeaf.answered`), and the slice answers its recording's gaps from them (`FiledAnswers.LiveLeaf`): the next
capture closes the gap; re-measure with `--faithfulness capture` on it.

Each DIFF whose model moved now says why: `[code]` (every question answered — the code decides otherwise), `[a: new
question]` (the capture keeps its live answers and still lacks it — recapture), `[a or b]` (a capture without live
answers cannot tell), and with `--prod-mirror` a prod DIFF of a slice at another build than the deployed worker's is
marked `[c]`. Measured 2026-10-14, DE, 60 listings, recording 38363428661: at main 51/60 end to end, the stage alone
60/60, prod 38/58; at the capture's own code (abea3a168) the same 9 misses — all unanswered `imdb`/`imdb-titled`
questions, so (b) unkept live answers, not new questions; at the deployed worker (afa874093) 43/60, 53/60, 33/56. An
earlier 43/60 read at main was a stale index: every checkout's own-code index was one shared
`index-<cc>-worktree` file (now keyed by checkout, commit and uncommitted edits).

UK CBeebies Panto (ca4059b55..9c8170f5e): without filed answers 0 moves (the recording's families answer nothing —
the CI view); with them ca4059b55 takes tmdb 1710881 by Agreed at 210 venues (WRONG) and both b5e156555 and
9c8170f5e drop all 210 — the forensics diff's 211 and prod's 213. At b5e156555 the first `--modes 4` flipped all 210
back to 1710881 in one changed projection — an artefact: it handed the changed stage only the re-scraped venues'
listings, so the cluster was digested and decided again on half of them, which no worker does (the intake's changed
read keeps every venue's listings; IdentityListingIntakeProjectedSpec). Fixed in `IdentitySlicing.changedRead`.

## Prod's state: `--prod-mirror`

`--prod-mirror` reads prod's own state from the LOCAL prod mirror (`scripts/local-mirror`, `<db>_prod_mirror` on
:28017; `tools.ProdMirror` refuses any other host — never prod): its filed family answers (`identity_family_answers`)
in preference to the capture's, the agreement stage's stored verdicts (`identity_agreements`, which the stage starts
from as prod's does: a verdict stands only while its listings, rules and every answer it read do) and the operator pins
(`identity_pins`, handed to the model). Beside each take it prints prod's stored take and why (`PROD …`: the model's
stored decision, the trace, the agreement verdict and correction, the stored titles) and `PROD TAKES OTHERWISE` where
they differ; with `--faithfulness` it also tallies the slice against prod's take now. `scripts/local-mirror/freshness`
runs first: a mirror synced before the recording, or more than `KINOWO_MIRROR_MAX_LAG_HOURS` (6) behind, is WARNed — the
slice mixes the recording's moment with the mirror's; no mirror at all refuses.

Measured 2026-10-14 (recording 38363428661, the capture of be6cc4142b59), `--faithfulness capture --sample 60`: DE 50 of 60
with and without it, UK 60 of 60. The DE misses are model-side — the captured model read an IMDb suggestion live that the
recording gaps — and family answers do not reach them (the next capture's live answers do, 83b869548). The tally against
prod's take (DE 12 of 57, UK 4 of 60) is not yet meaningful: the mirror held no `identity_agreements` (added in 692e96ee6,
synced once the daemon's checkout has it), so prod's take of every model-unmatched listing read as none.

Not covered: the projection itself (film ids, slots) — the slice decides takes, not films; the stored model a pod
restores, and its arrival order. A move prod logs that the slice does not reproduce at either ref, with `--prod-mirror`,
is that state's, not the code's.
