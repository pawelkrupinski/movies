# A filing id per TMDB search (design, 2026-11-30)

Status: STAGE 2 (the switch) DONE 2026-12-03: each TMDB search is filed under its own id; `QueryFiled` and the shadow
are gone. Stage 1 (measure and shadow) landed 2026-12-01; its 11 misses were two routes the shared filing lacked, fixed
2026-12-02. The switch went on the replay of section 4a, clean in all five countries before it and again over the
switched code, not on a week of prod (section 5). What watches prod now: section 4, item 6. The owner decided on
2026-11-30 to give each TMDB search its own filing id in place of the shared `QueryFiled`. The cost of re-deciding stored verdicts is no concern (owner, 2026-11-30). This document covers the
problem, the design, the expected saving, how equivalence is proved, and the rollout. (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: not yet measured)

## 1. The problem

### How a filing reaches a verdict today

A kept agreement verdict or correction carries a RECEIPT: each `Dependency` it read, with the digest of what it read
(`identity/.../vocabulary/Dependency.scala`; stored as `reads` in `identity_agreements`). The stage's `Memo` keeps a
dirty index keyed by each dependency's `filing` id. On each apply, `Memo.clean` takes the filings since an entry's
check. For every dependency whose `filing` is among them, it calls `again`, which re-reads that dependency now
(`AgreementEvidence.digestNow`) and compares the digest (`ClusterVerdicts.stands`, `AgreementCorrections`).

`Dependency.filing` maps every TMDB search, `Lookup(_, _, Question.Candidate(query))`, to ONE id:
`Dependency.QueryFiled = "tmdb|query"`. On the store side, `FamilyAnswerStore.agreementKeyOf` turns every
`tmdb_queries:<doc>` filing that is not a find into `QueryFiled`, as long as any kept verdict reads any search
(`TmdbReadTracking.reads`, `VerdictIndex.reads`). So one search document whose value moves does two things:

- it moves the stage's version;
- at the next apply, it makes `again` re-read **every** search that **every** kept receipt names. Each re-read is a
  `StoredTmdbLookups.candidates` call: one or more `tmdb_queries` documents and a film hit for each id the answer
  lists, BSON-decoded (prod reads them through Mongo).

### The numbers, re-verified (local prod mirror, read-only, 2026-11-30)

Every mirror was checked fresh with `scripts/local-mirror/freshness <cc>` (each synced under a minute before). The
probe is a read-only mongosh script; its method is in "Appendix: the probe". It reads `identity_agreements` receipts,
`tmdb_queries`, `tmdb_people` and the last 7 days of `identity_history`'s `answer:tmdb_queries` / `answer:tmdb_films`
entries.

| | DE | UK | PL | US | ES |
|---|---:|---:|---:|---:|---:|
| receipts (corrections among them) | 3,556 (2,377) | 1,875 (1,276) | 967 (636) | 1,587 (1,561) | 245 (228) |
| receipts naming a search | 1,161 | 1,174 | 687 | 482 | 32 |
| search reads in receipts / distinct searches | 7,349 / 7,144 | 7,298 / 6,880 | 6,477 / 5,883 | 2,099 / 2,022 | 196 / 194 |
| receipts per search, p50 / p99 / max | 1 / 2 / 5 | 1 / 3 / 22 | 1 / 4 / 14 | 1 / 3 / 4 | 1 / 2 / 2 |
| search filings a day (`tmdb_queries` docs moved, not finds) | 3,359 | 1,688 | 1,578 | 977 | 350 |
| hours with a search filing, of 168 | 169* | 167 | 151 | 164 | 142 |

\* One history hour straddles the window's edge.

What the table shows:

- **The lane's DE figure stands.** The lane counted ~8.9k searches re-read per tick, 7.1k of them distinct. The
  stored receipts alone name 7,349 (7,144 distinct). The remaining ~1.5k are the apply's own takes, which read searches
  afresh outside any receipt (`TmdbReadTracking.queried`). This probe cannot see those; only an in-process probe can.
- **A search is filed in essentially every hour in every country, and DE files about 140 an hour.** In practice almost
  every tick pays the full re-read.
- The lane's mirror probe priced that re-read at **~74 MB and ~87 ms a tick on DE**: about 8 KB and 10 µs per search. (probe: the read-only mongosh script of "Appendix: the probe", base: 2026-11-30 1df30ad88, the figure as stated here)
  That was 82% of the allocation and 84% of the time of a tick with a search filed (90 MB, 104 ms after 914e0174db).
  Prod's agreement phase costs ~7,400 s and ~932 GB a day, ~326 MB a tick. That is ~2,860 ticks a day, if every tick
  allocated alike, which is an estimate. The re-read is the largest single share of what is left. (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: not yet measured)
- **A search is almost never shared.** The median search is named by one receipt, the worst by 22 (UK). So the shared
  id costs ~7,000 re-reads to reach, on average, about one receipt that could have moved.
- A per-apply memo of search reads (the lane's alternative) saves only the ~20% of re-reads that repeat within one (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: not yet measured)
  apply (8.9k reads, 7.1k distinct). It leaves the fan-out itself in place.

## 2. The design

### 2.1 The key: the search itself

A search's filing id is **its question**: `tmdb|candidates|<queryId>`, where `queryId` is
`CandidateQuery.sortKey` with its NUL as a colon (`t:<title>`, `d:<name>`, `i:` / `a:` / `c:<title>`). This is the
same text the receipt already stores for the dependency (`Dependency.encode` of `Lookup(Tmdb, Answer, Candidate(q))`).
`Dependency.filing` for a `Candidate` lookup becomes this id, made via-independent. `QueryFiled` goes away.

Why no other parts in the key:

- **Normalised query:** `CandidateQuery` is already the normalised question the resolver asks. The title is
  normalised before the query is built, and a person's name is cut to its credit (`CandidateQuery.personName`) only
  where the store files it. Normalising again would merge searches whose answers can differ.
- **Country:** each stage, store and feed is one country's. The language lives in the store's document id
  (`movie|de-DE|<q>`), not in the question.
- **Year:** none. Every `CandidateQuery` is yearless (`Title` is "a yearless title search"); the year is a separate
  dependency (`Dependency.Year`), pushed, never filed.

**The stored receipts do not change by one byte.** `filing` is computed from the dependency when a receipt is indexed
(`Memo.counted`); it is never stored. So no stored receipt needs migrating (see 2.5).

### 2.2 A search answer reads several store documents

`StoredTmdbLookups.candidates` reads more than the search's own document:

| search | root document | documents below it |
|---|---|---|
| `Title(q)` | `movie|<lang>|q` | a film hit (`tmdb_films:<id>`) for each id |
| `Director(n)` | `person|personName(n)` | each person (`tmdb_people:<id>`, up to `MaxPersonCandidates`), each of their films' hits |
| `Imdb(t)` | `imdb|/<p>/<t>.json` (suggestions) | `find|<tt>` for each suggestion, each find's first film hit |
| `ImdbTitled(t)` | the suggestions | `imdbtitles|<tt>` and `find|<tt>` for each suggestion, their hits; `imdbrecord|<tt>` for a fallback |
| `TitleCredit(t)` | the suggestions | the credited director's person search, then as `Director` |

The filing KEY is the search. The store files DOCUMENTS. So the design needs a **document -> searches index**. Two
facts shape it:

1. Several searches share a document. `Imdb(t)`, `ImdbTitled(t)` and `TitleCredit(t)` share their suggestions, and
   many searches name the same film. One filing can therefore name several searches. The feed's view must become
   multi-valued: `AnswerFeed.view(read: String => Iterable[String])`, one log entry per search named.
2. Which documents lie below the root depends on what the root holds now, so it cannot be computed from the query
   alone. It must be **recorded as read**.

The index is the mechanism the model already uses for the same problem: **`ObservationReads`**. Each read of a store
document inside `asking(question)` records `document key -> question`, and a question asked again forgets what it read
before. The stage gets **its own instance** (`agreementReads`). It is threaded into the stage's TMDB lookups (today
`cutoverLookups()` with `ObservationReads.Untracked`). Every `candidates(query)` read the stage makes, whether
recorded into a receipt (`Noting`), re-read (`digestNow`), or read afresh by the apply's takes, runs inside
`asking(Question.Candidate(query))`. `StoredTmdbLookups` already calls `reads.read(TmdbStore.keyOf(...))` for every
document and hit it touches, an absent one included ("tracked whatever it holds").

The store side then reads as follows. `FamilyAnswerStore.agreementKeyOf(key)` maps a `tmdb_queries` / `tmdb_films` /
`tmdb_people` filing to the searches that read the document: `agreementReads.changedBy(Seq(key)).queries`. It keeps
those a kept receipt or the last apply's takes read (`VerdictIndex.reads(id) || TmdbReadTracking.reads(id)`), each as
its `tmdb|candidates|<queryId>` id. Finds and records keep their own ids (`find|`, `tmdb|record|`) for the
`Find` / `Record` questions the stage waits on. A find or film document can therefore name both a question and some
searches.

`TmdbReadTracking.queried()` becomes `queried(query)`, a set like `records` and `finds`. The apply's fresh reads then
announce exactly their own searches.

**This closes a coverage hole as well.** Today a film's hit (`tmdb_films:<id>`) or a person (`tmdb_people:<id>`) below
a search announces no search filing at all. A search's digest can move with no `QueryFiled`. It stays correct only by
accident: some unrelated search is filed nearly every tick and re-reads everything. Full validation would catch it as
drift. Per-search keys remove that accident, so the index MUST route the documents below the root. The probe measures
what they cost (section 3).

### 2.3 How a tick finds only the changed receipts

Nothing new in `Memo`. Its `readers` map now holds one entry per distinct search id (~7k in DE, UK and PL) instead of
one `QueryFiled`. `clean` compares `filed(read.filing)` per dependency as before. A receipt is re-read on a search's
filing only if it names that search. Then `again` re-reads that one search, not all of them.

A second effect: the stage's **version** moves only for a filing that names a search some receipt reads. Today it moves
for any search filed while any receipt reads any search: DE ~3,400 a day, against ~470 a day under this design.

### 2.4 Rebuilding the index on a restart

`ObservationReads` is in memory. Stage 1 found the premise this section first stood on wrong: a restored verdict is
NOT read at the first apply. The stage's first apply TRUSTS every verdict stored under its rules
(`VerdictIndex.trustStored`, checked at that apply's version; corrections alike), so nothing a restored receipt names
is read, and the index would never learn what its searches read: a film below one filed later would reach no search.
So the index is PRIMED: every search a kept receipt comes to name (`Memo`'s `held` callback, the first receipt naming
its id) that the index never saw asked is asked once, through the store's lookups alone (never live), at the next
apply's start (`SearchFilings.primed`) -- at a boot, every stored receipt's, about one tick's re-read today. The
restart spec (`AgreementCorrectionSpec`, "after a restart") restores a correction, files a search document before the
first apply and a film below it after, and counts it reached; `DependencyIndexSpec`'s per-search property restarts at
random. A filing before the first apply is read by neither the shared id nor per-search ids: the trusted check is at a
version that already holds it -- as for every other filing a boot's trust covers.

**Pruning.** An entry is dropped when its search is asked again (`forget`), and when the last receipt naming a search
id leaves `Memo`. That is the `readers` count reaching zero, which already happens in `Memo.counted` (`Memo` counts each
search's own id beside the shared one from stage 1 on); its `released` callback, and the searches the last apply's takes
read that this one's did not (`TmdbReadTracking.publish`), are dropped at the apply's end unless still read
(`SearchFilings.pruned`). The index therefore holds at most the searches that kept receipts or the last apply
name. `Memo.put` counts the new receipt before releasing the one it replaces, so a search both name is never dropped
between them.

### 2.5 Migration of stored receipts and verdicts

- **Receipts:** none. The stored `reads` ids are unchanged (2.1).
- **Verdicts:** the change touches `Dependency.scala` and the agreement package, so the `agreement-rules` stamp
  (`build.sbt`, `IdentityRulesSources.AgreementRoots`) may move. A moved stamp re-decides every stored verdict on the
  next boot. The owner accepts that cost. If the stamp moves, carrying it is still worth trying first: the change alters
  which verdicts are re-read, never what a re-read decides. So `scripts/identity-stamp-carry propose` over a recorded
  whole-corpus what-if showing no take moved can carry it. If that is refused, the stamp is simply bumped.
- **Feed logs:** in memory, nothing persisted. A rolling deploy starts each worker with an empty log.

## 3. Expected saving

probe: `AgreementSearchFilingCost` (below), base: 2026-12-03, b727bd6f4a^, 260.4 / 262.1 MB a search-filed tick; the estimate follows.

**Estimated, not measured in a prototype.** The perf-agreement lane's in-process mirror probe (DE corpus, budgeted
stage, 30 ticks with a search filed before each) was not kept: its branch carries only the landed change. Rebuilding it
in this design lane would have meant production-shaped code in a throwaway branch. Stage 1 below therefore starts by
committing that probe (`AgreementSearchFilingCost`, `worker/src/it/scala/`, beside `ModelTakeCorrectionCost`), so the
switch in stage 2 is measured before and after on the same harness.

**Probes, bases and after (the checkable-estimates rule, CLAUDE.md "Design rules"):**

- Per-tick allocation and time, the saving (~74 MB, ~87 ms, ~260 MB a tick in prod):
  probe: `scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30"`
  (after `scripts/local-mirror/freshness de`).
  base: 2026-12-03, b727bd6f4a^ (before the switch), DE search-filed tick 260.4 / 262.1 MB, 246 / 232 ms (table below).
  after: 2026-12-03 (b727bd6f4a, e092021abb), search-filed tick 90.2 / 91.9 MB then 89.8 / 90.0 MB; 2026-12-06, the
  answer snapshot's stage 5 lane, DE quiet ~24.4 MB and search-filed ~22.6 MB a tick (sha not recorded by the lane).
- Receipts, searches per receipt and filings a day (the tables above and below):
  probe: the read-only mongosh script of "Appendix: the probe" (not committed), over `mongodb://127.0.0.1:28017/kinowo_<cc>_prod_mirror`.
  base: 2026-11-30, local prod mirror, figures in "The numbers, re-verified".
  The differential replay of per-search against shared filings: `AgreementSearchFilingReplay`
  (`worker/src/it/scala/`, d766d8ff21, 2026-12-02): 0 missed in all five countries.
- Prod's ~326 MB a tick, ~932 GB a day and ~2,860 ticks a day: probe: the agreement phase's allocation series in
  Grafana (no command recorded); base: the perf-agreement lane's figures, no date or sha recorded; after: not yet measured (stage 2's deploy was to read it).
- Heap bound of the new index (below): probe: `PerformanceBudgets.AgreementSearchIndexHeap` (14 MB ceiling for 40k pairs), run by its spec through `scripts/sbt-warm`; base: not yet measured here (the ceiling is the only figure on record).

The estimate below uses the receipts and the filings each search reaches under per-search keys. Each search a
document filing names is re-read once for every receipt naming it:

| per day | DE | UK | PL | US | ES |
|---|---:|---:|---:|---:|---:|
| search filings reaching a receipt's search (root, find, imdbtitles documents) | 474 | 610 | 487 | 226 | 26 |
| receipt re-reads they cause | 653 | 823 | 645 | 280 | 36 |
| film filings reaching a search's hit (the hole of 2.2, newly routed) | 531 | 642 | 320 | 323 | 60 |
| receipt re-reads they cause | 818 | 1,100 | 596 | 434 | 76 |
| **re-reads a day, per-search keys** | **~1,470** | **~1,920** | **~1,240** | **~710** | **~110** |
| re-reads a tick today, when a search was filed | ~7.3k (+ takes) | ~7.3k | ~6.5k | ~2.1k | ~0.2k |

On DE, with ~2,860 ticks a day (derived from the lane's 932 GB/day at 326 MB a tick), per-search keys re-read **~0.5
searches a tick**, against ~8.9k. Each search re-read costs ~8 KB and 10 µs on the mirror probe, so the saving is (probe: the read-only mongosh script of "Appendix: the probe", base: 2026-11-30 1df30ad88, the figure as stated here)
essentially the whole re-read share of a tick:

- **Mirror-probe rates:** ~74 MB and ~87 ms saved per tick with a search filed, so up to ~210 GB and ~250 s a day on
  DE.
- **Prod's rate:** a prod tick allocates ~3.6x the probe's (326 vs 90 MB). If the search re-read keeps its ~80% share (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: not yet measured)
  there, the saving is ~260 MB a tick, which is **most of the 932 GB/day**. The lane's comment says "likely most of
  prod's remaining ~326 MB/tick". Stage 2's deploy confirms or refutes it from the agreement phase's allocation series.

Fewer version moves (2.3) let more ticks skip the stage, which this estimate does not count. (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: not yet measured)

### Measured after stage 2 (2026-12-03, DE mirror, `AgreementSearchFilingCost`, medians of 30 ticks, two runs each)

probe: `AgreementSearchFilingCost` (the command above); base: the "before the switch" row; after: the other two.

| | quiet tick | search-filed tick |
|---|---:|---:|
| before the switch (b727bd6f4a^) | 95.1 / 96.2 MB | **260.4 / 262.1 MB**, 246 / 232 ms |
| the switch (b727bd6f4a, origin/main) | 104.1 / 105.8 MB | **90.2 / 91.9 MB**, 84 / 71 ms |
| filing ids held once made (`Dependency.filing`) | 91.5 / 91.9 MB | 89.8 / 90.0 MB |

Runs agree within 2 MB. Wall times are on a laptop running other agents' work (load ~4x its cores), so they are (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: 2026-12-03 e092021ab, the figure as stated here)
noisy.

- **The saving is real and larger than estimated.** It is ~170 MB and ~160 ms per search-filed tick, not ~74 MB.
  That tick now costs what a quiet one does. The earlier "no saving" reading set the switch's search-filed tick
  (91 MB) beside its own quiet tick (105 MB). The right comparison is with the search-filed tick before the switch.
- **The estimate's floor was wrong.** It took the tick to fall to ~16 MB, because the lane had measured the re-read as (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: 2026-12-03 e092021ab, the figure as stated here)
  ~82% of a 90 MB tick. On 2026-12-01 the probe read a 24.8 MB quiet tick. By the switch,
  a quiet tick was ~95 MB: this harness hands three decisions over each tick, and since then the answer snapshot's
  keyed rounds (`HeldAnswers.rounds`, about half of the tick in the allocation profile) decide them. That floor
  belongs to the resolver answer snapshot, not to filing. The ~16 MB figure does not apply.
- **The switch itself cost ~10 MB on the quiet tick.** Every apply that a filing came before asks each kept receipt's (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: 2026-12-03 e092021ab, the figure as stated here)
  every read for its filing id (`Memo.unfiled`). A search's id was made afresh each time through a regex
  (`queryId`'s `replaceFirst`), and a family question's id by concatenation. The probe's JFR allocation profile put
  `Dependency.filing` at ~25% of the tick. Each read now holds its id once made (a lazy val), and `queryId` no longer
  compiles a regex. The quiet tick fell to ~92 MB. The heap that holds the ids is bounded by the receipts' reads: DE (probe: scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30", base: 2026-12-03 e092021ab, the figure as stated here)
  holds 60,130 reads with 1.8M chars of ids, about 4 MB.
- **Budget:** `PerformanceBudgets.AgreementReceiptFilingCheck` (`MemoSpec`). It covers 100 checks of a receipt of 40
  reads against a filing it does not read: 83 KB measured, a ceiling of 200 KB, and 1.79 MB before the ids were held.
  The tick figures themselves come from the mirror and cannot be a CI row.

**Heap bound of the new index** (the memory-budget rule: every new signal gets its bound):

- (document, search) pairs: DE 19,020 root and second level + 10,973 film hits, about 30k; UK about 40k (the
  largest); PL about 23k; US about 19k; ES about 1.6k.
- At ≤150 bytes a pair (`ObservationReads` shares one key string per document, and a `Question.Candidate` is held once
  per question), the cap is **≤6 MB in UK** and ≤5 MB elsewhere.
- `Memo.readers` grows from one entry to ≤7.2k ids, under 1 MB.
- The feed's log stays bounded by `FiledAnswerFeed.Kept` (100k entries). The fan-out to several searches per filing is
  ~2 a day per reaching filing, far from that bound.
- Stage 1 pins the bound in a `PerformanceBudgets` heap row (`tools.costs`, as `AgreementStandingClusters` pins its
  allocation).

## 4. Equivalence and risk

The change alters WHICH receipts are re-read, never what a re-read decides: `again` and `stands` are untouched. A take
can move only if the index misses a route, so that a receipt whose search answer moved is never re-read. The proofs,
cheapest first:

1. **The dependency-index property** (`DependencyIndexSpec`): after any change, an entry is clean exactly when every
   dependency still digests as recorded. It is extended with multi-document searches: a hit's film filed, a person
   filed, a suggestion's find and `imdbtitles` filed, two searches sharing one suggestions document. It also gains the
   converse, which is the point of the change: a search filed that no receipt names re-reads none. The commit gate's
   fail-before test is that converse. Today filing search A re-reads a receipt naming only search B; after the change
   it does not.
2. **Shadow before switch** (stage 1). With `QueryFiled` still deciding, every apply also computed the per-search
   filings and counted MISSES: receipts that the global re-read found MOVED and that the per-search filings would not
   have reached. It was the soundness check on prod's own filings, including the routes this design had not listed.
   Stage 2's precondition was no longer a week of it reading zero, but the replay of 4a, which reaches the same
   evidence in minutes. After the switch no shared re-read is left to compare against, so the shadow, its counter
   (`kinowo_worker_identity_agreement_search_filings_total`), its alert (`IdentityAgreementSearchFilingMissed`) and its
   dashboard panel were removed with it; item 6 watches instead.
3. **The what-if over all five countries** (`scripts/identity-what-if`, whole-corpus, the base vs the switch): no take
   moves. Its verdict is published, and with it the stamp carry (2.5).
4. **The drift seeds** (`takes-drift-1|2`, `drift-gate-seeds.tsv`) at head and base. A cost change adds no flip.
   `IdentityDriftSpec` and `AnswerFeedSpec` name `QueryFiled` today and move to the search ids in the same commit.
   Under the `driftguards` rule, the drift-harness side carries a capture-replay case proving the replay files searches
   as the worker does.
5. **Convergence on main** after landing, as for every identity change. The `identity` area's local tests run in the
   landing check.
6. **In prod: full validation stays.** `pass.validating()` re-reads verdicts whole on its budget, and its drift count
   (`Memo.verified`, `kinowo_worker_identity_agreement_validated_total{result="drifted"}`) must read zero; the
   `IdentityAgreementValidationDrifted` alert fires on any rise in an hour. This is the standing alarm for a missed
   route after stage 2. It reads cluster verdicts only, never corrections, so the replay of 4a (re-runnable in
   minutes over any window) is the check for a route a correction reads.

Risks:

- **A missed route.** Some store read of a search goes outside `asking` (a prefetch thread, a `StoredFirstLookups` live
  ask that files and re-reads), or a document kind is not in the table of 2.2. The shadow count (2) finds it before it
  decides anything. The defence by construction is that the stage's tracked lookups are the one path its search reads
  take.
- **A restart window.** Covered by 2.4 and its spec.
- **Heap.** Bounded in section 3 and pinned in stage 1.
- **The feed's multi-valued view** touches every view's reader. The model's own subscription (`subscribe`) is
  untouched.

## 4a. Stage 2's precondition: the replay (minutes, not a week)

`AgreementSearchFilingReplay` (`worker/src/it/scala/`) is a differential proof over prod's own recent filings. For
each country:

1. Freshen the local mirror (`scripts/local-mirror/freshness <cc>`).
2. Run:

   ```
   scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingReplay --country <cc> [--hours 24] [--tick-seconds 30]"
   ```

What one run does:

- Rewinds the mirror `--hours` back (`MirrorWorld.at`: each answer as `identity_history` says it stood then).
- Builds the live stage as the worker does (`LiveAgreementStage`, shared with `AgreementSearchFilingCost`), loads
  prod's kept verdicts, and settles it.
- Writes each TMDB and family answer entry since then, in order, and announces it as its store would, with an apply
  every `--tick-seconds`.
- Before the switch it ended with one more search filing, so the shared id re-read every kept receipt: the shared
  filing re-read every receipt's searches on each search filing, so it was the oracle, and the shadow counted each moved
  receipt as reached by its search's own filing, or MISSED.
- Since the switch (2026-12-03) the oracle reads, outside the stage's index (the store's lookups untracked), what every
  search a kept receipt names answers before and after each tick's writes. A search whose answer moved is REACHED when
  the tick's filings name its own id, else MISSED: a route from a document to the searches that read it that the index
  lacks. It no longer needs the shared id, and it sees corrections, which full validation does not read.

The tool prints `CLEAN` or `MISSED` (runMain fails on a miss). A run takes a few minutes a country.

**Verdict, 2026-12-02, 24 h, 30 s ticks, with the fix of "The shadow's misses" (the shadow's oracle):**

| | pl | us | uk | de | es |
|---|---:|---:|---:|---:|---:|
| answers replayed | 4,081 | 5,385 | 4,413 | 9,826 | 2,441 |
| applies | 433 | 366 | 428 | 819 | 142 |
| moved receipts, reached | 49 | 50 | 114 | 88 | 6 |
| **missed** | **0** | **0** | **0** | **0** | **0** |

**It is sensitive.** With the class-B fix reverted, the same 24 h miss 4 receipts in UK and 1 in DE, so the replay
catches what prod's shadow caught.

**What it cannot see, which prod can:**

- **Deletions.** The store's retention sweep deletes documents (2,239 in DE's day) and announces none. The replay does
  not apply them; neither filing would see them.
- **The live answers' fresh reads.** Live TMDB and IMDb asks are refused, so a gap stays a gap.
- **Concurrency.** Filings race with an apply on prod; here they are serial between applies.
- **A real restart.** The boot here is artificial: today's verdicts over answers a day older. In this run it counted no
  move, so the restart class is proved by `AgreementCorrectionSpec` ("the worker before it filed unread") and the
  `DependencyIndexSpec` property, not by the replay.
- **Its window.** It covers only what the window's history holds. A rarer route needs a longer `--hours`, which is
  cheap.

**Verdict over the switched code, 2026-12-03, 24 h, 30 s ticks (the reading oracle):**

| | pl | us | uk | de | es |
|---|---:|---:|---:|---:|---:|
| answers replayed | 4,173 | 4,813 | 3,563 | 9,770 | 1,354 |
| applies | 433 | 361 | 418 | 807 | 130 |
| searches the kept receipts name | 6,282 | 2,078 | 7,322 | 7,270 | 179 |
| moved searches, reached by their own filing | 65 | 64 | 158 | 114 | 9 |
| **missed** | **0** | **0** | **0** | **0** | **0** |

**It is sensitive.** With the route from a document below a search removed (a hit's film or a person filing no
search), the same 24 h miss 76 searches in UK and 44 in DE.

Before the switch, prod's shadow counter watched what the replay cannot see; since, full validation's drift count and
its alert do (section 4, item 6).

## 5. Staged rollout

1. **Measure and shadow** (no take can move).
   - Commit the in-process probe (`AgreementSearchFilingCost`).
   - Add the stage's `agreementReads` index, the multi-valued feed view and the shadow MISS counter, a metric with its
     alert row once proven.
   - Add the heap budget row and the restart spec.
   - Deploy, then watch MISSES and heap. The 11 misses of the first 36 hours were root-caused and fixed (2026-12-02;
     "The shadow's misses").
   - Run the replay of 4a in all five countries until it is clean: this precondition replaces the week's wait.
2. **Switch** (DONE 2026-12-03).
   - `Dependency.filing` for a `Candidate` is its search id; `Memo` counts that one id.
   - `FamilyAnswerStore`'s view files a TMDB document under the own id of each search that read it
     (`searchFilingsOf` over the index, `SearchFilings`); `agreementKeyOf` no longer names searches;
     `TmdbReadTracking` answers by its set of searches alone.
   - `QueryFiled` deleted. `DependencyIndexSpec`'s property now decides by `Memo.clean` over the per-search filings,
     with its converse (a filing re-reads no receipt naming only another search).
   - The drift harness routes its fill's filings through an index of its own, as the worker does
     (`IdentityDrift.SearchReads`; `IdentityDriftSpec`'s capture case holds it to the worker's stored lookups).
   - The what-if over all five countries; then the stamp carry or the bump.
   - Deploy and compare the agreement phase's s/day and GB/day against today's 7,400 s and 932 GB.
3. **Clean up** (done with the switch).
   - The shadow, its counter, alert and panel dropped (section 4, item 2); the index kept as `SearchFilings`.
   - The comments that cited `QueryFiled` rewritten (`ClusterVerdicts.stands`, `CorrectionSource.clean`,
     `FamilyAnswerStore.agreementKeyOf`), and `identity-no-drift.md`'s "One dependency index" pull paragraph.

## The shadow's misses (2026-12-01/02)

Stage 1's first 36 hours counted 11 misses: de 4, us 4, pl 2, uk 1, es 0. Each worker logs one line per miss,
`agreement search filings: MISSED receipt <id>, its search <search id> ... since version <n>`. All 11 came after the
boot-trust fix (9e9e2f904e) was live. Each miss was traced to the store document that moved its search, using
`identity_history` on the mirror (its `build` and `at`) and comparing that with the pod's start. They fall into two
classes:

| class | misses | what moved the search | why no filing reached the receipt |
|---|---|---|---|
| **A. restart window** | de *Moulin Rouge!*, *O Agente Secreto*, *Love & Murder*; us *Rebecca*; uk *Pressure*; pl *Pociąg* | a root, or a hit's film, filed by the PREVIOUS pod 7 to 103 s before it stopped, after its last apply | the restart trusts the stored receipts as of the boot (`VerdictIndex.trustStored`), and nothing filed since the boot names the search. The primed search counted as filed at the first apply's version, which a receipt checked at or after that version (0, or advanced unread to 1, 7, 11) does not see |
| **B. a document below a search** | de *d:Matt Jaissle*, us *d:Chris Columbus*, pl *d:Józef Robakowski* (a person); us *t:* and *i:November 1963* (a hit's film) | a person or a film hit, filed in-pod | under the shared id, a person or hit filing moves no version: the coverage hole of 2.2. Each receipt's check then advanced past the filing unread, and only another search's filing re-read it. The shadow counted the search as filed before that advance |

Both classes are real routes the shared id covers only by accident. Class A would also be missed under per-search
ids. The fix is in the filing:

- **A:** the first apply files, by its own id, every search that a stored receipt names. Steady state is unchanged: a
  search the index never saw is filed once primed.
- **B:** a filing of any document below a search that a receipt reads also files the shared id.

The alerts `IdentityAgreementSearchFilingMissed` and `IdentityAgreementValidationDrifted` (`identity-agreement.rules`)
fire on any rise of either count in an hour.

## Appendix: the probe

A read-only mongosh script over `mongodb://127.0.0.1:28017/kinowo_<cc>_prod_mirror` (PL: `kinowo_prod_mirror`):

1. Every `identity_agreements` document's `reads` ids starting `tmdb|candidates|`: the counts, and readers per search.
2. Each search's root document: `movie|<lang>|q`; `person|<personName>`; `imdb|/<p>/<URLEncoder(t)>.json`, where `p`
   is the title's first ASCII letter lowercased, else `x`.
3. Each IMDb search's suggestion ids as `find|<tt>` and `imdbtitles|<tt>`.
4. Each root document's `ids` as film hits, and a person search's people with their `directed` / `wrote` films.
5. The last 7 days of `identity_history` entries `answer:tmdb_queries` and `answer:tmdb_films`, matched against that
   document -> searches index. The history writer coalesces a document's queued changes into its latest, so these
   filing counts are a floor.

Its known limits:

- An `Imdb` search's finds' films are not followed to their hits.
- A suggestion list is not cut to what `ImdbClient.suggested` keeps, so the second-level pairs are an upper bound.
- The apply's takes' own search reads are not seen.

Stage 1's in-process probe replaces it.
