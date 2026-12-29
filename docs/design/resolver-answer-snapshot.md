# Deciding over an answer snapshot (design, 2026-11-30)

The owner decided on 2026-11-30 to plan this as a design project: the identity resolver stops asking its lookups while
it decides, and decides over a frozen snapshot of answers instead. The owner also asked what problem this solves. This
page answers that first, with evidence, then gives the design, how to prove it equivalent, and the stages.

Status: stage 1 landed (2026-12-01): `AnswerSnapshot` and `AnswerSource` (`identity/.../AnswerSnapshot.scala`), the
lookups' fetch adapter (`LookupsAnswerSource`), and `CandidateGeneration`'s rounds read eagerly while it is built --
pages, searches, then the record of every hit. Round 4 (`filedSince`) folded into round 3: a region's families read
every record its hits name anyway (`CopiedTitleDenial` reads `recorded`), so a region's record and the one it scores
are now one read. A page read outside the rounds is a miss, asked and counted (`CandidateGeneration.misses`).
Stage 2 landed (2026-12-01): `IdentityLookups` answers a round at once (`fetch`, the `AnswerSource`); every
`IncrementalResolver` batch and take-up reads through one `BatchAnswers`, shared by `LiveCorpus`'s refresh (its events
take the batch's lookups) and every region, on every thread, each question asked once a batch
(`OneVersionPerBatchSpec`); `TrackedLookups`' per-thread prefetch holdings and in-flight sharing are gone (its `fetch`
asks a round side by side and holds nothing). `ObservationReads` is still filed when a question is asked, not from a
ledger at commit: filed at commit, a change announced between the ask and the commit would wake no reader (the keys
are not filed yet), unless the snapshot carried the change feed's position at fetch and the commit replayed the
changes since -- not built. Stage 3 landed (2026-12-01): `CandidateGeneration` is a value over its rounds
(`CandidateRounds` gathers them as a generation is built; its methods read no lookup), and a read outside them throws
`AnswerSnapshot.Missing` -- the rounds gather exactly what the generation reads, so a miss is a fault of the code.
`Mutation.LazyLookups` is gone; A1's teeth are a gather asking a search conditionally on another's answer
(`IdentityResolverPropertiesSpec`). Stage 4's first step landed (2026-12-01): every apply of the agreement stage reads
through one `AgreementSnapshot` (`identity/.../agreement/AgreementSnapshot.scala`) -- the families' answers and their
freshness, the posters, the catalogue, TMDB's finds of IMDb ids and TMDB's searches and records (with their release
day, cast and overview) -- each read once and held for the apply, shared by every reader of it: a verdict's decision,
the check of a kept verdict's receipt (`AgreementEvidence.reread` reads the snapshot, never the store), a take's
posters, a correction's programmes (`AgreementPass.Read` is gone). An inline ask is the apply's own fetch round: what it
asked is read again (`refetched`). A unit of work besides an apply -- one listing's questions for the model's input gate,
a look at the waits -- reads a snapshot of its own. `OneVersionPerApplySpec` is its fail-before. The reads are still
made on first use, not gathered in rounds before deciding, so the agreement's `mixed` rows stand: their fall is the
gather step below, not built. Stage 4's second step began (2026-12-02): what the stage reads besides the answers is read
before anything decides -- the stored verdicts once, as `VerdictIndex` is made (no decision or filing reader reads the
store from inside it); what an apply stores is a value (`AgreementPipeline.storedOf`) the commit writes; an inline ask's
next round a pure decision (`InlineAsker.Rounds`), timed by the asks' own stopwatch; the apply reads the time once. Six
rows fell (four `mixed`, two `clock-reads`); the ~46 left reach IO only through the answers -- the families', posters',
catalogue's and TMDB's, read on first use through `AgreementSnapshot` -- and fall only with the rounds gathered before
deciding (not built: the decisions also mutate the pass and the memos as they read, so a miss cannot simply be fetched
and decided again; each stage must return its changes as a value first). Of stage 5, the fetch's position on the change
feed (2026-12-02): a round's questions are read from `ObservationReads.position` taken as the fetch began, so a filing
between the round's batched store read and a question's ask wakes it (`TrackedLookupsSpec`), and `ObservationReads` is
two concurrent maps, no monitor. Still to build: the keys returned by the stores and filed at commit (the `asking`
thread-local goes), `TrackedLookups.round` off its lock (it needs each round's holding as a view of its own through
`StoredFirstLookups` and `StoredTmdbLookups`), the snapshot carrying the record aspects and venue pages' presence for
`LookupLedger` and `ReplayLookups`, and drift slices stored as snapshots. Stage 5 is design. Stage 4b began (2026-12-02): a
decision's rounds, one unit at a time. A decision reads a `HeldAnswers` value (`identity/.../agreement/HeldAnswers.scala`)
and a read of an answer not held ends the round (`HeldAnswers.Unheld`); its thin orchestrator (`HeldAnswers.decided`)
reads that one of the apply's snapshot and decides again. A decision is a function of what it reads, so it ends holding
exactly the answers reading them on first use read (an early stop reads no further), each read of its source once:
no take can move, and the receipts and questions asked are the same sets. Converted: the catalogue take
(`Catalogue.named`, `take`), the venues' programmes (`VenueListings`) and a relay's house productions
(`AgreementCandidates.productionsOf`); six `mixed` rows fell. Its second step (2026-12-02): the decisions that changed
the stage's state while they read -- a cluster's verdict (`ClusterVerdicts.decided`: the full validation's turn, the
backfill budget, the index's checks, the waits) and a model take's correction (`CorrectionRounds.decided`: the
fresh-read budget) -- return what they change as a value (`ClusterVerdicts.Changes`, `CorrectionRounds.Outcome`),
the budgets and the validation's turn read as values before deciding and spent by the orchestrator after; their keys
(`VerdictKey`, `CorrectionKey`, read of `VerdictSource` and `CorrectionSource`) include the index's check of a kept receipt and the inline asks, each a reading
made once however many rounds the decision takes, so no round checks a receipt, files a shadow's finding or asks inline
twice. Eight `mixed` rows fell. Its third step (2026-12-02): a family's own resolve (`FamilyIdentification.decided`) is
decided over its held answers (`FamilyResolveKeys.resolved`): `FamilyLookups` reads a `FamilyResolveKeys.Held` -- the
family's searches (`Titled`, `Directed`) and records, and the venues' pages and their presence (`HasPage`, `Page`) -- and holds each of the
resolver's candidate rounds whole before it is asked (`HeldAnswers.hold`: a round not held is read in one, so a resolve
takes four rounds, not one a question). What it ends holding is its receipt: `FamilyVerdicts` keeps a verdict by those
keys (`Read`, the key read again to check it), and notes them as reading them afresh did (`FamilyVerdicts.noted`); the
recording wrappers and the question strings' parse there are gone. Two `mixed` rows fell (`FamilyIdentification.verdict`, `FamilyLookups.candidates`).
Its fourth step (2026-12-03): a cluster's verdict reads no
whole key but its inline ask. Each family's verdict is a key (`ResolveKeys.Verdict`, read a round at once and joined
by `Noted.all`); TMDB's vote and the fill are decided inside the verdict over keys of TMDB's and the venues' lookups
(`HeldLookups`: a search, a record's answer, release day, cast or overview, a page and its presence, each through its
`Dependency.Via`), the families' answers (the house productions), the question memory's attempts
(`ResolveKeys.Attempted`) and the listings as their pages state them (the venues' pages as keys). A decision reads
them through a `HeldLookups` -- an `IdentityLookups` over what it holds, its resolver's rounds held whole, noting each
read in its receipt as `AgreementEvidence`'s noting lookups do -- so its receipt is the one the noting lookups noted.
The only resolve left in the read is TMDB's evidence nodes (`ResolveKeys.Nodes`, `VerdictSource.nodesOf`): the
resolver over a `HeldLookups`, decided in rounds of its own by the orchestrator, as a family's resolve is. A source
reads a round of any of these keys without asking what each is (`HeldAnswers.SourcedKey`, `KeySource`): TMDB's fetched
side by side first (`HeldLookups.fetched`, which notes the apply's TMDB reads), each then read once. A verdict reads
its venue page once, where its stated listings, the fill's measure and the venue's names each read it before
(`OneVersionPerApplySpec`). `ResolveKeys.Families`, `Stated`, `Vote` and `Fill`, `VerdictSource.vote` and `fill`,
`FillTake.filledOf`, `AgreementEvidence.tmdbNodesOf` and `castOf`, and `AgreementCandidates.undated` are gone; one
`mixed` row fell (`FillTake.filledOf`), none rose. Its fifth step (2026-12-03): a model take's correction read afresh
(`CorrectionKeys.ReadAfresh`, `CorrectionReading.read`) is decided in rounds of its own over TMDB's and the
venues' lookups as keys -- `CorrectionRecords`, one a reading, over `HeldLookups`: the records (`named`, `record`, `title`,
`contradicts`, `sharesDirector`), the titles' searches (`titledFilms`), the relay's release days and the posters' edition
check (`relayTakeOf` and `posterDistances` take the lookups they read; a take's `lookedPosterDistances` reads the
apply's) -- and the cluster's candidates as a key the orchestrator reads (`CorrectionKeySource.Candidates`, read of the
reading's own `KeySource`): their `Memo` and its read moved out of `AgreementCandidates` into `ClusterCandidates`
(`read`: the memo checked, else the candidates decided in rounds, `HeldLookups.knownRead`, the one helper the fill's
evidence nodes use too). Each part holds the records and
searches it reads together, so a reading takes a few rounds (the take's record, its titles' searches, their films'
records: three, `AgreementCorrectionSpec`). A reading's receipt and whether it read blind are its own values: the
thread-local receipt (`AgreementEvidence.receipting`, `noted`, `notedKept`, `venuesLooked`, the noting lookups' receipt
-- `Noting` is now `Tracked`, tracking the apply's TMDB reads alone) and the shared `blindReads` counter are gone, as is
`VerdictSource.nodesOf`; `KeySource.read` is the one round reader of `VerdictSource` and `CorrectionKeySource`, and
`KeySource.lookups` the one choice of lookups by `via`. Two `mixed` rows fell (`CorrectionRecords.named`,
`FamilyCorrection.pickedFilm`; 274 -> 272), `AgreementCandidates.titledFilms` 4 -> 3, `AgreementCandidates.candidatesOf`
(5) moved as `ClusterCandidates.read` (4), and `AgreementCandidates`' fan-out 19 -> 18. Its sixth step (2026-12-03): the
correction's other parts read keys too, so a reading reads nothing of the apply but through its rounds. The posters are
`PosterKeys` (a venue's hash, a film's, whether one was given up on or is fresh, read of the apply's answers) beside the
question memory's say (`HeldAnswers.Attempted`, and `Tried`: answered or attempted, read of any `KeySource` -- the
verdict's `ResolveKeys.Attempted` folded into it); a `PosterReading` reads them as held -- a poster by the settle rule
(`read`), a cluster's venue posters' distances to its films (`distances`, the record of a film read by a function,
`recordOf`) -- and holds a round of posters with what reading each reads beside it (`hold`), so the correction's
posters take two rounds, not one a poster (`AgreementCandidates`' `posterRead`, `posterDistances` and `filmDistances`
moved there): a take's distances and the model input gate's posters are decided over their own snapshot's poster keys
(`PosterReading.decided`), the take's candidates and records still read through the tracked lookups
inside those rounds; a unit of work besides the apply reads them of its own snapshot (`AgreementEvidence.over`). The programmes read the listings site's `FamilyKeys` (`ProgrammeCorrection`: the venues'
programmes held in one round, the records their showings name in the next, what `VenueListings` read noted as a family's
verdict notes it, `FamilyVerdicts.notedAs`); the families' verdicts are a key each (`CorrectionKeySource.Verdict`, read
of `AgreementEvidence.notedVerdict`, which `VerdictSource.verdict` reads too), TMDB's finds of the IMDb ids their picks
take `HeldAnswers.Found` (tracked among the apply's reads in `HeldLookups.fetched`, as its searches and records are); the
relay's undated records ask the memory (`Attempted`) and its listings' venue pages are held (`CorrectionRecords.pageOf`).
`PosterCorrection`, `ProgrammeCorrection`, `FamilyCorrection` and `RelayCorrection` read over the reading's
`CorrectionRecords` alone, made for each reading: functions of what it holds; `AgreementCandidates.relayTakeOf` and `supersededBy` are gone, and `titledFilms` takes the search it
reads by (the correction's held, the synopsis' tracked lookups). Eleven `mixed` rows fell (193 -> 182: the three of
`PosterCorrection`, the two of `FamilyCorrection`, `CorrectionReading.correctionOf`, `FamilyVerdicts.noted`, and
`AgreementCandidates.posterRead`, `posterDistances`, `filmDistances` and `titledFilms`), none rose. Its seventh step (2026-12-03): the inline asks are rounds of their decisions. A correction read afresh is read in
`CorrectionRounds.decided`'s own rounds (`CorrectionReading.correctionOf` over its held answers; `ReadAfresh`, `AskedInline`,
`Unasked` and `AllTried` are gone, `CorrectionSource` the reading's `CorrectionKeySource` too; whether a wait's
gaps were all tried is one key, `HeldAnswers.AllTried`, a verdict's `ResolveKeys.AllTried` folded into it, while a
reading asks a key a question, `HeldAnswers.allTried`), and a cluster's verdict
asks inline in `ClusterVerdicts.decided`'s (`FamiliesAskedInline` is gone), both through `InlineAsker.decided`: each round
of the ask a key its orchestrator makes (`InlineAsker.Asked`, read of the decision's `InlineAsker.Source`: the asks made,
what they asked refetched), then the reading read again over what an ask can change -- the keys marked
`HeldAnswers.AskedAgain`: the families' answers (`FamilyKeys`) and verdicts (`ResolveKeys.Verdict`,
`CorrectionKeySource.Verdict`) and the memory's say (`Attempted`, `Tried`), read as `HeldAnswers.AfterRound(key, round)`
through `HeldAnswers.afterAsking(round)` -- while TMDB's and the venues' lookups, the posters, the finds and the
candidates stay held, read once (before, the ask read the whole correction again of its source, each part's rounds over).
A verdict asked inline is weighed over the answers as they stand after its last round. `InlineAsker.askedInline`'s loop is
gone; a round of keys with no lookup among them makes no round of lookups (`HeldLookups.fetched`). A correction read
afresh is filed as one value made of its read (`CorrectionFiling.of`), an inline ask's unasked families read by
`CorrectionKeys.unasked`, a family's key one shape (`HeldAnswers.AskedAgainSnapshotKey`): the rounds under the data
limits, `ClusterVerdicts`' fan-out 12 -> 11. Measured over the DE mirror (`AgreementSearchFilingCost`, medians of 30
ticks, two runs each, 2026-12-03): a quiet tick 23.2 / 23.7 MB, a search filed 21.2 / 21.7 MB, against
main's (8324692722) 23.1 / 23.2 and 21.2 / 21.3 MB: no growth past the runs' noise. Its eighth step (2026-12-04): a
take's venue poster distances and the model input gate's posters of a listing alone are decided in rounds over keys
(`PosterReading.distancesOver`): the posters, the cluster's candidates (`CorrectionKeySource.Candidates`) or the
listing's searched films (`HeldLookups.knownIn`, which replaced `searchedFilms` there), and TMDB's records of the
candidates, held a round at once (`PosterReading.distances` takes the candidates and a records reader alone);
`FamilyLookups`' and `HeldLookups`' round holding is one base, `HeldRoundLookups` (each names its keys: `presenceOf`,
`roundOf`). Measured over the DE mirror (`AgreementSearchFilingCost`, medians of 30 ticks, 2026-12-04, base 6ace3fc7b1 vs head): a quiet tick 22.5 MB at the base, 23.2 / 23.2 MB at the head (two runs); a search filed 20.7 MB at the base, 21.3 / 21.2 MB at the head; the first apply 9792 MB at the base, 9823 / 9788 MB at the head. A steady +0.5 to +0.7 MB (about 3%) a tick, a little past the runs' own noise (0.5 MB) and far inside the budget's 1.5x ceilings; wall time unchanged (31-35 ms). Its cause (2026-12-04): the distances read TMDB's records through a `HeldLookups` made for each round, which noted every record's digest into a receipt no one read; read as held (`PosterReading.distancesOver`, a take notes no receipt of them), a quiet tick is 22.4 / 22.7 MB and a search filed 20.5 / 21.0 MB, the base's again, and `TakePosters`' fan-out 11 -> 9 (its exemption gone). What is left, in order:
(1) the takes' remaining reads outside their rounds: `BroadcastTake` with `uncatalogued`, `VenueText.synopsisAgainst`
with `titledFilms`, and `CatalogueTake` -- what a take changes is a value (step 9, 2026-12-04: `AgreementTakes.Took`, its
questions, wait and a poster's veto, applied by its caller, `AgreementTakes.applied`), and the whole `verdictTake` is
decided in rounds over its keys (step 10, 2026-12-04: `TakePosters.takeRounds`): the posters' distances, the agreed and
filled films' TMDB finds (`HeldAnswers.Found` / `Attempted`, `AgreementEvidence.filmNamed`, the one reader the
corrections' share) and the poster vote's record (`HeldLookups.Record`);
`uncatalogued` (behind `CatalogueBlind`) reads its resolve's answers up front, in the resolver's own rounds, and takes no
film over a gap among them (`IdentityResolver.knownEvidenceOf`, `CandidateGeneration.gap`: `UnknownNoting` gone,
2026-12-04, section 7);
then stage 5 (5a: the stores' keys filed at commit and `TrackedLookups.round`
off its lock; 5b: the snapshot carrying the record aspects and venue pages' presence for `LookupLedger` and
`ReplayLookups`; 5c: drift slices stored as snapshots). A decision's cost is its rounds times its own work, so a decision
reading many keys holds them a round at once: the house productions (`AgreementCandidates.productionsIn`), read a
question a round, re-parsed every hit before it each round, and the DE quiet agreement tick went from 26 MB
(2026-12-01) to 105 MB; 28.6 MB once a family's searches were a round and their records the next. Since 2026-12-04 they
are read first, two batched reads and no rounds ("Steps 1-10 reviewed", section 7). The cost of re-evaluating identity (stamp bumps, re-resolves on boot)
is not a concern (the owner, 2026-11-30), so the stages below are not shaped around carrying stamps.

**From 2026-12-04 the order of work is section 7's plan**, under the owner's two resolver rules (no temporary wrong
resolves; purity and rounds only where they simplify). Stage 4b step 11 was dropped (section 7).

## 1. The problem, with evidence

### How the resolver reads answers today

A decision reads its inputs through `IdentityLookups` (search answers, film records with their release day, cast and
overview, venue detail pages) and, in the agreement stage, through `FamilyAnswerStore` (family sources, posters,
catalogue). In the worker, the lookups are a chain of wrappers:

- `TrackedLookups` names each question to `ObservationReads` while it is asked, prefetches on `identityPrefetchPool`,
  keeps a thread-local holding per prefetch, and shares an ask in flight between threads (`once`).
- `StoredFirstLookups` answers from the store, and on a gap asks TMDB or IMDb live, files the answer and reads it back.
- `StoredTmdbLookups` reads Mongo, from a prefetch's batched holding when there is one, else one document at a time.

Stage A of a resolve already gathers its questions up front (`CandidateGeneration`: pages, then queries, then the
records of every hit, A1 in `IdentityResolver`). But several of those reads are lazy: `records`, `recorded` and
`context` are `lazy val`s, and `candidateOf` reads a record live through `filedSince`. They run the first time a
decision touches them, which is in the middle of `ClusterVoting`, `Families`, `FamilyScope` or `ConstraintEdges`. Three
more readers keep their own copies: `LiveCorpus` (the corpus context every region resolve reads), each region's
`CandidateGeneration`, and the agreement stage (`AgreementEvidence`, `FamilyLookups`, `AgreementPass.Read`).

### (a) Answers can change during one decision: REAL, rare, seen in production and on Main

A single `CandidateGeneration` memoizes each answer it reads (`answers`, `details`, `held`), so one resolve's stage A
reads one version of each question. A model batch has three readers, though, and they read at different moments:

1. **The corpus context against the region.** `LiveCorpus` read an answer at link or refresh time. The region resolve
   reads the same question again (`CandidateGeneration.ask`, `filedSince`). If a filing lands in between, the decision
   combines two versions: the context's ranked answers and records, and the region's own hits.
2. **A live ask inside a decision.** On a store gap, `StoredFirstLookups.storedFirst` fetches from TMDB, files the
   answer and reads it back while the resolve runs. Whether it asks at all depends on `QuestionMemory`'s backoff, which
   depends on the clock (`asks.due`). The filing changes the store that other regions, running at the same time, are
   reading.
3. **A prefetch against an ask one by one.** `StoredTmdbLookups` serves a prefetched document as it was when it was
   batch-read, and reads anything else when it is asked. A record whose two responses are filed separately can be
   prefetched half-filed. The comment in `StoredTmdbLookups.film` covers this case.
4. **The agreement stage re-reads to compare.** `AgreementEvidence.reread` and `digestNow` read `FamilyAnswerStore`
   again to check a receipt. `AgreementPass.Read` memoizes posters and programmes for one apply, but not `titled`,
   `directedBy` or `fresh`.

The evidence that this happens and costs takes:

- **Main #2712, #2716, #2717** (fixed by ade4be4d81 and 2349b62c12, 2026-11-20). In `HardClusterConvergence`'s UK outage
  pass, a model drain fell inside the recovery fill round. A family's resolve asked a film's record for itself
  (`CandidateGeneration.records`, via `CopiedTitleDenial`) and got it live. Meanwhile `LiveCorpus.records` kept the
  `Unknown` it had read before, and the filing was excused from waking it. So the two readers held two versions of the
  same record, permanently. 359 UK records stayed gaps, the fill re-asked 718 responses every round, and Odeon Cabot
  Circus's "Catching Fire (2026)" took the wrong film. It failed 1 run in 8.
- **KINOWO-35** (worker-uk, 2026-11-16, fixed by ce2c3d9c93). A release on one thread cleared the holding another
  thread's prefetch was loading. The drain threw, and the model rebuilt from its store.
- **bd250e9980** (2026-11-05). Two regions asked one question at once. The second ask's `ObservationReads.asking`
  forgot the keys the first had read, so a later change to them woke nothing.

Each fix was local: a wake rule, a holding swap, an in-flight share. The cause is the same in all three: when an answer
is read depends on how the decision runs.

**The drift backlog and slices are not explained by this.** The 6 open rows of `identity-flip-backlog.tsv` are the
Ratzeburg Grinch family (5 rows: `ClusterVoting.familyMajority` near 50/50, which is a rule-side contest) and the UK
"PFF: Hen" population walk. Both are population or rule shapes, not answer timing. The drift harness cannot show this
problem by construction: its `Gate` releases answers only between steps, each release with its event. The prototype
(section 5) confirms it. Over all 35 slices, 0 of 111,104 reads inside a resolve saw a different version from the
context's earlier read of the same question, and no resolve read two versions of one answer. So the problem lives
where production differs from the harness: concurrent filings, live asks, and threads.

### (b) The same question asked several times in one resolve: NOT a real problem

Measured over all 35 drift slices, seed 1 (section 5): 142,555 asks inside 4,062 resolves, about 35 a resolve. Only
3,006 of them (2.1%) repeat a question within the same resolve. All the repeats are searches, at most 14 times for one
question. Records and pages never repeat, because the memos hold. The repeats are the three readers above, each with
its own memo (`CandidateGeneration.ask`, a `LiveCorpus` link, `AgreementEvidence.candidates`). Across the model's life
the counts are much larger: each question is asked in 19.8 resolves on average (at most 264), and outside resolves
75,691 asks cover 5,846 questions. But that is re-resolution, which is by design, and the prefetch and memo layers
already absorb its cost. A snapshot removes the cross-layer repeats as a side effect. It is not a reason to do this
work.

### (c) Decisions cannot be replayed without the lookup machinery: PARTLY real

Replay works today, but it takes a large set of tools: `RecordingLookups` and `LookupLedger` to learn what a family
read, `FamilyIndex.ReplayLookups` to answer from it, `ReadSetClosureSpec` to prove the recording missed no read,
`MemoLookups`, the drift harness's `Gate`, `FillingLookups`, `StubIdentityLookups`, `ProdLookupInputs` and
`WhatIfAnswers`. 82 test, it and fixture sources use `IdentityLookups`. A decision's inputs are never a value you can
hold. They are whatever the wrapper chain answered while it ran, so every replay rebuilds that chain.
`FamilyIndex.Recorded` (members, context reads, and `answers: Map[Dependency, Answer]`) is already a snapshot in all
but name, built after the fact.

### (d) The mixed rows: REAL, and countable

`scripts/quality-report --out` was run at 977f8584e, and every identity row's effect chain was classified from
`effects.tsv`. Of the 107 identity `mixed` rows:

| Reaches IO through | Rows | Where |
|---|---:|---|
| `IdentityLookups` (TMDB, IMDb, venue pages) | 52 | the resolver core: `ClusterVoting` 7, `ConstraintEdges` 5, `SourceCannotLinks` 4, `Families` 3, `ResolverDecisions` 3, `ClusterDecisionFacts` 3, `FamilyScope` 2, `Deciding` 2, ... |
| `FamilyAnswerStore` and the agreement's answers | 30 | `AgreementEvidence` 7, `AgreementCandidates` 6, `ClusterVerdicts`, `Catalogue`, `FamilyVerdicts`, `VenueListings`, `PosterCorrection`, ... |
| the clock | 14 | slots, projection indexing, verdict stamps |
| other stores, executors and triggers | 11 | `VerdictIndex` (5), staging, film-id counters, `Regions`, `EventTrigger` |

So 82 rows are answer reads, which confirms the brief's "about 80". The 52 resolver-core rows reach IO through only
four entry points: the lazy `CandidateGeneration.records`, `recorded` and `context` (each a chain that ends in
`TrackedLookups.prefetch`'s `invokeAll`), `candidateOf → filedSince`, and `pagePending` / `detailOf`. A decision
method is "mixed" because the first touch of a lazy value does IO, not because the method itself fetches anything.

### (e) The prefetch executor's complexity: REAL, and the source of three bugs

`TrackedLookups` is 125 lines of thread-locals, an in-flight map with `CompletableFuture`s, a lock around the inner
prefetch, and per-kind stopwatches. `StoredTmdbLookups.prefetch` and its `Holding` add another 100 or so, and
`ObservationReads.asking` attributes store reads to a question through dynamic scope. All of this exists to recover
batching that the call shape loses: a decision asks one question at a time, so the adapter must guess the batch ahead
(`prefetch`) and serve the asks that follow. Three concurrency fixes in three weeks (bd250e9980, ce2c3d9c93,
2349b62c12 with ade4be4d81) were in this layer.

### Ranking

1. **(a) answers moving under a decision.** Rare, but it produced a wrong take, 359 permanent gaps and a production
   crash. Fixes so far have been case by case.
2. **(e) the prefetch machinery.** It has the same root cause and has been the place where those bugs lived.
3. **(d) 82 mixed rows.** Real and measurable, though the measure follows from (a) and (e) more than it causes harm on
   its own.
4. **(c) testability.** Partly solved today, at the price of a set of wrappers.
5. **(b) repeated questions.** Not a problem: 2.1% within a resolve, all searches, already memoized.

## 2. The design

### Question rounds

A decision is a pure function of a value: `decide(listings, inputs, snapshot): Outcome`. The orchestrator runs
compute-then-commit (`docs/design/compute-then-commit.md`) in rounds:

1. **Gather.** A pure function lists the questions the next step needs: `questions(listings, snapshot): Set[Question]`.
2. **Fetch.** One adapter call answers all of them: `AnswerSource.fetch(questions): AnswerSnapshot`. This call does the
   batching, parallelism, live asks on gaps, the question memory's backoff, and the attribution of store document keys
   to each question. It is the only effect.
3. **Decide.** Purely, over the merged snapshot.
4. **Repeat** when deciding needs questions the snapshot does not hold. A read outside the snapshot returns `Missing`,
   which is distinct from `Unknown` ("asked, no answer yet"). The decide step records it, and the orchestrator fetches
   those questions and decides again. The round count is bounded (4 for the resolver core: pages, searches, records,
   records reached through the context; more for the agreement's family walks) and counted as a metric. A miss after
   the last round fails a spec and is counted in production.

For the resolver core, the rounds are the ones `CandidateGeneration` already runs: pages (with `hasDetail`), then
searches, then the records of every hit. The change is that these become eager rounds before any decision, not lazy
values touched in the middle of one. `filedSince` becomes the fourth round: the records of a region's own hits that the
context does not hold, a set that is known before deciding.

### What the snapshot holds

`AnswerSnapshot` is an immutable map keyed by the `Dependency` kinds identity-no-drift already uses. Every value is an
`Answer` (`Known`, `Unknown` or `Failed`), and the snapshot also carries the read ledger:

| Key | Value | Read today by |
|---|---|---|
| `Lookup(Tmdb, Answer, Candidate(query))` | the hits | `CandidateGeneration.ask`, `LiveCorpus.link` |
| `Lookup(Tmdb, Answer/Release/Cast/Overview, FilmRecord(id))` | record, day, cast, overview | `records`, `filedSince`, `AgreementEvidence` |
| `Lookup(Venues, Answer, VenuePage(key))` and the page's presence | detail facts | `detailOf`, `pagePending`, `LiveCorpus.derive` |
| `Answer(family question)` | family hits, records, showings | `FamilyLookups`, `AgreementEvidence.familyAnswer` |
| posters, catalogue | hashes, links | `AgreementPass.Read`, `Catalogue` |
| `Attempted(question)`, given up | `Known(bool)` | `QuestionMemory` via `StoredFirstLookups` |
| `Year` | `Known(year)` | the clock |
| ledger: question → store keys read | strings | `ObservationReads.asking` today |

It also records where it was taken: the answer feed's position when the fetch began. Every filing after that position
reaches the model as an event, which the next batch handles.

### Incremental state and caches

The incremental model works in batches (`IncrementalResolver.batch(seen, gone, answered)`). Each batch gets one
snapshot, shared by the `LiveCorpus` refresh and every region resolved in the batch, on every thread. This one rule
closes the #2717 class structurally: the corpus and the region cannot hold two versions, because both read the same
value.

- **`LiveCorpus`** stays as it is: a cache of a pure function of the listings and the answers, so `LiveCorpusSpec`'s
  equality with `CorpusContext.of` still holds. It reads the batch's snapshot instead of calling the lookups.
- **The per-resolve memos** (`answers`, `details`, `held`, `records`), the prefetch holdings, `MemoLookups` and
  `AgreementPass.Read` become the snapshot, and are deleted.
- **`ObservationReads`** is filed in the commit step, from the snapshot's ledger and the read set each family's decision
  reports. That is data, not a thread's dynamic scope, so the `asking` race in bd250e9980 cannot happen.
- **Memory.** One snapshot is alive per batch, and it is dropped after commit. A take-up streams its regions in slices
  of one round set each, as the prefetch does today, because holding documents too long once cost UK's take-up 72% of
  its time in full GCs (857aa5ac76).
- **The agreement stage** follows the same shape for each apply: questions, then fetch, then decide over
  `AgreementSnapshot`, then commit verdicts, waits and wanted questions. Its budgets (`fresh`, `backfill`) are not
  answers. They stay incremental state, audited as now.

### Effect on drift and the differential gate

- **No-drift principle.** Inputs or caches only: the snapshot is the inputs made into a value. A receipt becomes the
  snapshot restricted to a family's read set, digested by `Dependency.digest`, so recording and comparing still go
  through one function.
- **The differential gate does not change.** Head and base each replay their fixed seeds. The `Gate` that withholds a
  share of answers becomes an `AnswerSource` that withholds the same share at fetch, drawn per question id
  (`Share.filed`), so the scenario guard compares the same draws. A head asking one more question still draws only
  that question's number.
- **The harness gets closer to production, not further.** Production's batches will read one version, as the
  harness's already do. The gap that let #2712 through (concurrent filings that the harness never makes) closes on the
  production side.
- **Replay can use the same snapshot.** A drift slice is "every answer the incremental sequence reads", which is a
  union of batch snapshots. `FamilyIndex.Recorded` and `replayAlone` take an `AnswerSnapshot` directly, and
  `RecordingLookups`, `LookupLedger` and `ReplayLookups` go. A new option follows: the worker could log each batch's
  snapshot digest beside its take changes, so a production flip found by `scripts/flip-timeline` can be cut as a slice
  of exactly the answers that batch read, not of the mirror's later state.

## 3. Equivalence plan and risks

Every stage moves no take on the harness's inputs, where answers do not change mid-batch. A stage that moves a take is
wrong. Per stage:

- **Unit and spec layers:** `IncrementalWholeEquivalenceSpec`, `LateInputEquivalenceSpec`,
  `ScopedProjectionEquivalenceSpec`, `LiveCorpusSpec`, `IdentityResolverCasesSpec`, `IdentityResolverPropertiesSpec`,
  `FamilyIndexCompletenessSpec`, `ReadSetClosureSpec`, `DependencyIndexSpec`, `NoDecisionKeyedByMutableIdSpec` and the
  teeth tests. `Mutation.LazyLookups` is restated as "a question gathered conditionally on another's answer" and must
  still be caught.
- **A new spec, `OneVersionPerBatchSpec`:** an `AnswerSource` whose answer to a question changes after the first fetch
  (a filing mid-batch, as in #2717). It asserts that every reader in a batch sees one version and that the filing wakes
  the next batch. It must fail at the base, which makes it the stage's fail-before test.
- **`ratchets.testsupport.Equivalence.assertEquivalent`:** the frozen copy of the lazy path against the snapshot path, over
  `FamilyIndex`'s recorded families, byte for byte, with a deliberately broken reading caught first.
- **Drift slices:** `IdentityDriftSlicesSpec`, all 35 slices on 12 seeds, plus `PopulationMonotonicitySpec`.
- **What-if, all five countries:** `scripts/identity-what-if de pl uk us es` from the stage's head, expecting 0 moved (probe: scripts/identity-what-if de pl uk us es, base: not yet measured)
  model takes. That is minutes a country against the mirror.
- **Drift seeds and convergence:** `scripts/identity-drift-ci` on the gate seeds of `drift-gate-seeds.tsv`, and
  `scripts/identity-measure --full` (convergence, the takes rows, `HardClusterConvergence` including the UK outage
  pass that #2712 failed). Main runs these after landing too.
- **A/A:** stage 5 touches the drift harness, so its push runs the `takes-drift-aa` and `takes-aa` rows.

Risks:

- **Over-fetch.** Laziness avoided some reads: a region resolve never builds `records`, and reads the context's. Eager
  rounds must gather the same set (the region's own hits minus the context's), not every hit. Measure it with
  `TrackedLookups.render`'s counts before and after, per take-up.
- **More fetch rounds.** A question the gather function misses costs a round, not a wrong answer. The miss counter
  shows it, and specs assert 0 misses on the fixture corpus.
- **Live asks move earlier.** They move from inside a decision into the fetch step, with the same `QuestionMemory`
  backoff. A take-up then asks all its gaps before deciding, where today some asks happen only if a decision touches
  them. Bound it with the live-ask budget the fill already has.
- **Agreement re-read semantics.** `reread` compares a receipt against the store now. Against a snapshot it compares
  against the batch's fetch, which is the same thing one fetch earlier. The validation counts
  (`FullValidationEvery`) must not change.
- **The scope is large.** 82 rows across about 30 classes. Stages keep each push reviewable.

## 4. Staged migration

Each stage lands on its own, green, with the checks above. The stages run in this order:

| Stage | What | Lands as | Estimate |
|---|---|---|---|
| 0 | A permanent counter, the section 5 probe made production-safe: asks, repeats and versions per batch, as gauges (`kinowo_identity_batch_reads`). It gives prod's numbers for (a) and (b), which the harness cannot. | metrics plus a spec | 1 day |
| 1 | `AnswerSnapshot` and `AnswerSource` values. Make `CandidateGeneration`'s rounds eager, with `filedSince` as round 4, behind an `IdentityLookups` adapter over the snapshot that is lenient (a miss is asked and counted). Resolver core only. The ~52 lookup rows fall. | refactor, 0 moved takes | 3 days |
| 2 | One snapshot per model batch, shared by `LiveCorpus` and the regions. Replace `TrackedLookups`' prefetch, in-flight and thread-local machinery with the fetch adapter. File `ObservationReads` from the ledger at commit. Carries `OneVersionPerBatchSpec`. | the structural fix of (a) and (e) | 4 days |
| 3 | Strict mode: decision classes take `AnswerSnapshot`, not `IdentityLookups`. A miss fails specs. Remove `Mutation.LazyLookups` in favour of the restated teeth test. | refactor | 2 days |
| 4 | The agreement stage per apply: `AgreementSnapshot` over family answers, posters and catalogue. `AgreementPass.Read` and the `reread` store calls go. The ~30 answer rows fall. | refactor | 5 days |
| 5 | The harness: `Gate`, `MemoLookups`, `RecordingLookups`, `LookupLedger` and `FamilyIndex.ReplayLookups` become `AnswerSource` and `AnswerSnapshot`. Drift slices stored as snapshots. Optionally, batch snapshot digests in prod's take-change log. | harness change with the A/A rows | 3 days |

Stage 1 goes first: it is the smallest, it moves the most rows, and it builds the types every later stage uses. Stage
2 is the one that fixes the problem in section 1, so it follows directly. Stage 0 can run in parallel with stage 1.

**Probes and bases for the estimates in this document** (the checkable-estimates rule, CLAUDE.md "Design rules"):

- The stage table's agent-days, "about 18 agent-days" and the what-if / convergence times: probe: `scripts/agent-time`
  over the stage's lane; base: not yet measured.
- Allocation per agreement tick (sections 5 to 7: "no growth", the quiet tick, the search-filed tick):
  probe: `scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de --ticks 30"`
  after `scripts/local-mirror/freshness de`. Base, DE, medians of 30 ticks: 2026-12-01 quiet 24.8 MB (search-filing-ids.md);
  2026-12-03 quiet 23.1 / 23.2 MB, search filed 21.2 / 21.3 MB (main 8324692722); 2026-12-04 quiet 22.5 MB, search filed
  20.7 MB, first apply 9792 MB (6ace3fc7b1). After, the stage 5 lane, 2026-12-06 (sha not recorded by the lane): quiet
  ~24.4 MB, search filed ~22.6 MB a tick.
- The first-apply fixes' "about 23%" (section 6): probe: `RoundAllocationBudgetsSpec`
  (`identity/src/test/scala/services/identity/agreement/`, run with `scripts/sbt-warm "identity/testOnly *RoundAllocationBudgetsSpec"`),
  with a JFR allocation profile for the shares. Base: 2026-12-03, before 050045ca6d, the table in section 6 (130.5 MB
  cluster verdicts first apply). After: that table's "After" column (103.7 MB, 21%), and DE's first apply about 1.1 GB either way.
- Section 5's counts (142,555 asks, 3,006 repeats, 0 versions): probe: temporary, not committed, over
  `IdentityDriftSlicesSpec`'s slices; base: 2026-11-30, 977f8584e7. Stage 0's gauges (`kinowo_identity_batch_reads`)
  are its permanent form: after: not yet measured.
- The UK burst, "~2k asks take ~35 min a round" (section 7): probe: not yet measured (derived from 2k asks at the fill's
  60 a minute, `WorkerWiring.DefaultLookupFillRate`), base: not yet measured.

Total: about 18 agent-days. Each stage also needs a what-if over five countries (about 10 minutes) and a
convergence measure on CI (1 to 4 hours of runner time), with Main's runs after each landing.

## 5. Prototype measurement (2026-11-30)

A temporary probe, not committed, measured the drift slices at 977f8584e. These were the changes:

- `ResolveStages` marked a resolve's start, and `IdentityResolver.run` marked its end, in a thread-local.
- `IdentityDrift.memo` wrapped the replay's lookups in a counting `ForwardingIdentityLookups`. For each ask it recorded
  the question, the answer's hash, the asking site (the first `services.identity` frame), and whether a resolve frame
  (`ResolverRun`, `ResolveStages`, `CandidateGeneration`) was on the stack.
- A driver ran `IdentityDrift.SliceRun(dir).run(Seq(1), 15)` over every slice under
  `test/resources/fixtures/drift-slices/` (35 slices, 64 s).

| Measure | Value |
|---|---:|
| resolves that asked anything | 4,062 |
| asks inside resolves | 142,555 (35 a resolve) |
| ...of which repeat a question within the same resolve | 3,006 (2.1%), all searches, at most 14 for one question |
| resolves that read two versions of one answer | 0 |
| in-resolve reads with an earlier outside read of the same question | 111,104, of a different version: 0 |
| asks outside resolves (the corpus context, the agreement stage) | 75,691 over 5,846 questions |
| resolves asking each question, over the replay | mean 19.8, max 264 |

The largest ask sites were: `AgreementEvidence.film` 29,094 and `.detail` 25,365 (both inside the agreement's family
resolves), `CandidateGeneration.records` 24,337, `.detailOf` 21,698, `.ask` 18,251, `AgreementEvidence.reread` 21,559
(14,127 records and 7,432 searches), and `LiveCorpus` links 28,220.

The probe answers the harness-side questions only. On the harness's inputs, the lazy path already reads one version.
That is why every stage must move no take there. It also shows what the harness cannot measure: production's
concurrent filings. Stage 0 measures those.

## 6. The rounds' rebuild: measured, kept (2026-12-04)

A first apply decides each cluster in rounds (`HeldAnswers.attempt`). Every attempt runs the whole resolve again
over the answers held so far (up to 5 attempts per resolve), and each of a cluster's 4 families resolves the same
listings. So every attempt builds its own `ResolveStages`: `CandidateGeneration`, each listing's `Evidence`, its
`MeasuredListing` shapes and its search queries. A JFR of `RoundAllocationBudgetsSpec`'s verdict fixture taken before
the first-apply fixes put `CandidateGeneration.<init>` at 28% of the sampled allocation, `MeasuredListing.shapes` at 19%
and `searchQueries` at 16% (inclusive, overlapping). If each listing's Evidence and queries were shared across the
attempts and the families, the fixture's apply would fall by about 23%.

The six first-apply fixes (050045ca6d: ASCII skips ICU, one `searchQueries` per evidence, a lazy `billedStageWorks`,
`SameFilm`'s respelling check computed only when needed, the title rules compiled once, one shared `PinConstraints.None`)
took the waste out of each attempt instead. Medians of the fixtures' first applies, before → after:

| Fixture | Before (MB) | After (MB) | New ceiling (MB) |
|---|---:|---:|---:|
| cluster verdicts | 130.5 | 103.7 | 156 |
| catalogue | 125.0 | 104.5 | 157 |
| inline asks | 127.0 | 99.9 | 150 |
| posters | 116.9 | 108.6 | 163 |
| corrections | 138.0 | 131.5 | 197 |
| fill | 40.8 | 38.8 | 58 |

On the DE mirror the first apply is about 1.1 GB either way. DE mostly re-checks stored verdicts, so few clusters
take the fresh path.

**Why the rebuild stays.** An attempt's Evidence is not a fact of the listing alone. `Evidence.of(listing, detail,
decorations)` reads the listing's detail page, and that answer is exactly what a later attempt may hold where an
earlier one held `Unknown`. Sharing across attempts would therefore need a memo keyed by the value (listing, detail
facts, decorations), created per cluster apply and threaded through `HeldAnswers.attempt`, `KeySource.read`,
`FamilyResolveKeys`, `IdentityResolver.resolveScored`, `ResolveStages` and `CandidateGeneration`. Every replay path
(`FamilyIndex`, the drift harness, the what-if) would need it too. That cache would cross the round boundary, the one
place where each attempt is a pure function of the answers it holds. It would also hash whole `Listing` and
`DetailFacts` values on every lookup, which pays back part of the gain. A gain of about 23% on a path that prod meets
mainly on a fresh corpus does not justify a stateful cache across the decision's purity line. The rebuild is inherent
to rounds. Section 2's snapshot, which holds a cluster's answers before it decides, is the route that could
remove it: with a cluster's detail pages held before it decides, each listing's Evidence is one value for all its
attempts.

## 7. Resolver rules and the simplification plan (2026-12-04)

The owner, 2026-12-04: "Do 1-8 as long as wrong movies are not resolved temporarily (when data missing), make that a
rule - no temporary wrong resolves, also function purity is not useful if it increases complexity or introduces extra
passes unnecesarily, so only apply if things are made simpler and more maintainable"; and "maintainability and code
simplicity, easy to reason is paramount" (CLAUDE.md, Design rules, "Simplicity first").

### The rules

- **R1: no temporary wrong resolves.** Missing data never produces a take the full data would not. On a gap a listing
  keeps its previous take or stays undecided (Pending) until the data is there. Every step that touches gaps carries a
  test showing one of the two. **Cluster joiners** (the owner, 2026-12-05: "keep current take for everyone including new
  one until it changes"): a listing the resolver admits to a cluster with a settled take is served that take with the
  rest of the cluster until the agreement settles; every listing then changes once, straight to the settled take. A
  listing with no settled cluster take still shows none while data is missing, never a provisional film.
- **R2: purity and rounds only where they simplify.** A step lands only when the result has fewer lines, classes and
  paths, easier tests, and no extra passes, rounds or allocation, with no new layer left over an old one. Each step's
  report gives lines, classes and paths removed and its `scripts/ratchet-diff` rows; a step that fails this is
  redesigned or dropped, whatever `mixed` rows it would take down.
- **R3: new facts always update identity** (the owner, 2026-12-05: "new facts should always update identity"). A fact
  that arrives after a question was answered "not found", or given up on, reaches the take. Audited 2026-12-05: every
  identity question (`Question`, remembered by `QuestionMemory`) is keyed by the parameters that decide its answer (a
  search's text and language, a director's name, an IMDb or TMDB id, a family's question), so a new director, original
  title or id forms a NEW question, due at once with its own budget (8 failures / 24 h of turn-aways for settling, its
  kind's waits for asking); a fact that does not change a question's answer (a better year: searches are yearless) needs
  no re-ask, as the decision re-scores the answers it holds on every resolve. The one lookup reading facts outside a
  key, the IMDb-id ladder (`ImdbIdQuery`: every reported year, the venues' titles), is re-asked by `MergeRetrigger`
  when any of them changes; before 2026-12-05 the reported years and venue titles were missing from that list
  (`MergeRetriggerSpec`). The record #232 case (six PL films gaining IMDb ids on day 2) was the recording's own gap: its
  legs ran without TMDB's `external_ids` answers (746cba7030); prod holds all six ids.
  **No arriving fact is missed** (the owner, 2026-12-05: "as a rule never allow a relevant fact arriving to be missed -
  for it not to kick off reevaluation"): a change to anything a decision read wakes that decision unless the decision
  already read that exact version -- the change's position on the feed is at or below the position its read observed.
  Only "already seen this version" suppresses a wake-up; origin never does (same round, same asker, same thread). Held
  by `ObservationReads.changedBy` (step D below).

### Items 1-8 against stages 5a-c, under R2

| Item | Verdict | Why |
|---|---|---|
| 1 versioned answers | **already built; dropped as a step** | A receipt records each dependency's digest when it is read, and `Memo.clean` already checks it by version: the change feed's filings since the verdict's version (`filedSince`), comparing by value only the keys filed since, so a same-value refiling wakes nothing. Every Nth check reads all again (`stands` / `verified`, full validation), which is the drift detector, not a re-read to compare. Comparing versions alone would re-decide on every same-value refiling: more passes, so it fails R2. A compare-and-set on the stored verdicts closes no race, because the applying thread is their one writer. What is left is a cleanup that rides with item 5: `AgreementEvidence`'s paired overloads (`digestNow` / `readNow` / `answered` / `tried` / `staleOf`, each once over the apply's answers and once over a snapshot, plus `triedNow`) fold into one reader over a snapshot. |
| 2 live asks out of decisions | **keep, after the R1 audit** | `StoredFirstLookups` (`worker/.../lookupfill/ModelLookups.scala`) asks TMDB live mid-resolve, gated by `QuestionMemory`'s clock. `LookupFill` (model) and `AgreementAsker` (agreement) already fill gaps as jobs, so the live path is a second way to get the same answer. It goes: a gap is `Unknown`, the fill files it, and its filing wakes the next batch. This deletes `StoredFirstLookups`, `LiveAsks` and the clock read inside a decision, and makes the decision's answers the store's alone, which is item 3's precondition. |
| 3 one batch adapter (stage 5a) | **keep: the core step** | `TrackedLookups` (114 lines: per-kind stopwatches, a lock around `round`), `StoredTmdbLookups`' `Holding`, and `ObservationReads.asking` (the thread-local that attributes store keys to a question) collapse into one adapter. Its `fetch(questions)` returns the answers and the store keys each read, and the commit files those keys. Item 8 is a by-product: the adapter knows what it fetched and the commit knows what was read. |
| 4 one round engine | **keep, R2-gated** | `HeldAnswers` (`rounds`, `hold`, `afterAsking`), `HeldLookups`, `HeldRoundLookups`, `FamilyLookups` and `KeySource` are five names for one idea: read a round of keys, decide again. Fold them into one small API with one cost model (rounds times the decision's own work) and one generic round-count assertion in `PerformanceBudgets`. It lands only if it deletes more than it adds: no per-part rounds (step 11's `apart` was that, and cost +10%). `UnknownNoting` went without it (2026-12-04, "Step 11 reworked" below). |
| 5 orchestrators that only dispatch | **keep where item 4 makes it fall out** | `AgreementPipeline.decide`, `AgreementStage.decidedAll`, `AgreementStageComposition.apply`, `ClusterCandidates.read` and `FamilyVerdicts.verdict` shrink as item 4 removes their per-kind round plumbing. No separate pass, and no new "plan" type that only re-describes a call. Item 1's overload fold lands here. |
| 6 the region resolve's lazy reads | **done already; dropped** | Stage 3 made `CandidateGeneration` a value over its rounds (`CandidateRounds`). `records`, `recorded` and `context` are no longer lazy, and `filedSince` folded into round 3. Only two derived `lazy val`s of its own values are left, which read no lookup. |
| 7 golden replay (stages 5b-c) | **reshaped** | A decision's rounds already end holding exactly what it read, which is its receipt (`HeldAnswers.rounds`). Replay then reads that receipt: `FamilyIndex.ReplayLookups`, `RecordingLookups` and `LookupLedger` go, and `ReadSetClosureSpec` becomes the strict miss of the one engine (a read outside the receipt throws). Drift slices are stored as those receipts (5c). The fixture-specific specs stay: they state judged behaviour a golden replay cannot. |
| 8 fetched-but-never-read counter | **folded into item 3** | One budget assertion in the batch adapter's spec and one worker gauge. It is not a standalone wrapper: a read-tracking layer of its own on the hot path would add allocation for a diagnostic. |

### The order, what each step deletes, and what R1 needs

0. **R1 audit spec** (first, before anything touches gaps). Over the drift slices' gated replays (`IdentityDrift`: the
   `Gate` withholds a share of answers), assert that every intermediate take is the full data's take, the previous
   take, or undecided. It measures today's state first. A violation found is a bug fixed on its own, under "a rule
   change is identity design", before step 1.
1. **Item 2, live asks out.** Deletes `StoredFirstLookups`, `LiveAsks`, and the
   clock read in the decision path. R1: the audit spec stays green with live asks off, and a spec shows a listing whose
   best candidate's record is a gap keeps its previous take (or is Pending), never the runner-up.
2. **Item 3 + 8, one batch adapter (5a).** Deletes `TrackedLookups`' lock and stopwatches, `StoredTmdbLookups.Holding`,
   and `ObservationReads.asking`. Its fail-before test is `OneVersionPerBatchSpec` with a filing between the fetch and
   the commit. R1: unchanged gaps semantics; the audit spec re-runs.
3. **Item 4, one round engine.** Deletes the `Held*` / `FamilyLookups` / `KeySource` split. R1: a key read as `Unknown` ends in Pending exactly as today (the audit spec).
4. **Item 5 (+ item 1's overload fold).** Deletes the orchestrators' per-kind round plumbing and the paired overloads.
5. **Item 7 (5b-c).** Deletes `RecordingLookups`, `LookupLedger`, `FamilyIndex.ReplayLookups`, and the read-set
   closure's own machinery.

Every landing: fail-before, the R1 spec where gaps are touched, DE allocation with no growth
(`AgreementSearchFilingCost` on the DE mirror), `scripts/identity-what-if` over pl us uk de es with 0 takes moved, and
the report's lines, classes and paths removed.

### R1 in the stage: keep the last good take or show none, and every wait ends (2026-12-04)

The owner, 2026-12-04: "keep the last good take or show none, and make every wait end", "make sure all waits end - by
retrying etc and failing if actually unavailable (after several tries)". Step 0's audit found 77 violations over the
drift slices; three changes take them to 0, and the audit (`TakeFlips.wrongTakes`) fails `IdentityDriftSlicesSpec`:

- **While waiting** (`StandingTakes`, from tag `experiment/r1-standing-undecided`): a cluster whose take waits is served
  its take only when it takes no film or the film it last settled on; any other film waits behind the last settled take
  over the same listings, else no film, Pending. "Waits" is ONE set (`StageWaits.waitsOf`): what the stage types Pending
  is what it serves as waiting, so a verdict stored and trusted at boot still waits on the questions its receipt asked
  unanswered, and a restart serves it as before. No bound: `HoldAtMost` (10 min) is gone, since past it R1 could only
  swap the last good take for none, and every wait ends by the question memory's give-up (below); the stage's holds left
  the input gate's held gauges and alerts with it.
- **Every wait ends** (`StageWaits.unsettled`, `QuestionHandOver`): the retries and the give-up were already the question
  memory's (`QuestionMemory`, `QuestionPolicies.giveUpFailures`: 8 failures in a row on a 5 min to 6 h backoff, or 24 h
  turned away). What never ended was the stage's wait on a question given up on: a correction keeps every question it
  asked as its wait, the attempted ones too, and nothing dropped one that SETTLED (tried and given up on), so its take
  stayed Pending for good (UK Prince Charles "Some Like It Hot (1959)", ten IMDb and Wikipedia searches failed for good);
  and a give-up read no decision again (`attemptedSince` saw only a first attempt). Now a settled question is no wait,
  and an awaited question given up on reads the decisions again. A question settled unavailable is counted by reason,
  `kinowo_worker_identity_questions_settled_unavailable_total{reason="failed"|"turned-away"}`.
- **The audit's attribution**: a decided take is the population's when a listing event ends it, a wait included, and a
  listing the input gate takes in is a listing event (`admit`) as a scrape is.

### Stage 4b step 11: dropped

Step 11 (branch `snapshot-4b11`, tag `experiment/snapshot-4b-step11`, 0d4b41b2c7; entry
`docs/identity-experiments/2026-12-04-snapshot-step-11-parts-in-rounds.md`) decided a take's synopsis, broadcast and
catalogue parts over held answers, each part in rounds of its own (`HeldAnswers.apart`, an immutable `Holding`,
`holdTogether`, `AgreementTakes.Once`). It removed `knownNodesOf` and `UnknownNoting` (18 lines). Its production diff
was +306 / -220 lines: net +86, with four new concepts and a second round loop beside `rounds`. A DE quiet tick went from
24.7 to 27.3 MB (+10%). It fails R2 on every count. Its one real gain, `UnknownNoting` gone, comes back in step 3 as a key
of the one engine. Its `agreedOrFell` fix only repaired a read its own restructuring introduced: main already decides a
billed piece before the agreed take.

### Step 11 reworked: read first, no rounds (2026-12-04)

The owner asked for step 11 again, "simple and as IO free as possible": each take's reads gathered up front, then a pure
decision, with at most one explicit second read where a key depends on an answer.

- **Broadcast (`uncatalogued`): done.** Its catalogue-blind resolve already gathers its answers up front, in the
  resolver's rounds (`CandidateRounds`: pages, then searches, then the records of every hit, the one dependent read).
  The gap check now reads that gathered value (`CandidateGeneration.gap`, `IdentityResolver.knownEvidenceOf`) instead of
  wrapping the lookups to watch each answer go by: `UnknownNoting` and `AgreementCandidates.searchedFilms` are gone,
  `AgreementEvidence.knownNodesOf` is one line, and nothing is scored over a gap. Each round is one batched store read
  per kind (`StoredTmdbLookups.prefetch`, `$in` per kind); the kinds are dependent (pages, then the searches they shape,
  then the records the hits name), so none can run beside another. Live TMDB asks on a gap still come from
  `StoredFirstLookups` below the stage: plan step 1 (item 2) removes them. R1: `AgreementBroadcastSpec`, "a relay
  one of whose catalogue-blind searches is not answered yet" (no film until every search is answered).
- **Synopsis (`VenueText.synopsisAgainst`): left as it is.** Its decision is already pure (`SynopsisEvidence.veto`), and
  it reads the apply's snapshot, each answer once. Its keys chain twice: the film's description gates everything, then
  the namesakes (the cluster's candidates, else its searches' answers), then their descriptions and records. Read up
  front, it would either read every namesake's description and record where the venue has no words or the film no
  description (more reads), or carry the same two branches into a gathering step plus a value of what was read, a
  second shape of the same code. Neither is simpler.
- **Catalogue (`CatalogueTake`): left as it is.** Its keys chain three times (the page's linked ids, the films they map
  to, the family record that must not contradict the listings, TMDB's find of its IMDb id), past the one second read
  this step allows, and it is already decided over held keys (`CatalogueKeys.decidedOver`) with no IO in `Catalogue.take`.

### The in-between values, held (2026-12-05)

The owner, 2026-12-04: a listing's served value changes at most once on the way to its settled take, with no value in
between (`TakeFlips.unsteady`). Measured on the drift legs' seed group 2 (pl 2, us 2, uk 37, de 64+581, es 2+47; Identity
takes 47399692495 before R1, 47449987865 after): 236 unsteady listings before R1 (pl 3, us 66, uk 84, de 81, es 2), 206
after (pl 3, us 5, uk 5, de 1, es 192); the convergence takes rows' cold starts 0 at both sides in every country; the
drift slices 1511 (seed x listing). After R1 every one has the same shape: a film, then NO FILM while waiting (Pending),
then the same film again -- not one serves a film in between. So the gates now HOLD the rule, but for that shape
(`TakeFlips.Unsteady.inBetween`): the drift slices (`IdentityDriftSlicesSpec`) and legs (`identity-drift-check.sh`) fail
on any value served in between -- a film, or a decided none -- whatever the base did, and the takes rows fail on a
listing the head newly serves more than one value at all (the what-if's judge, `identity_what_if_transient.py`).

The shape left was R1's own gap: `StandingTakes` held a settled take only over the same listings, so when a listing
joined a cluster mid-wait (the input gate admitting it at a settle, `admit+settle`; es "Cars: 20 aniversario" over ~190
Abc venues, pl "Pojedynek" when Helios Jurowiecka joins) the whole cluster showed no film until it settled, the listings
that had the film included.

### Cluster joiners keep the take (2026-12-05)

The owner, 2026-12-05: "keep current take for everyone including new one until it changes". `StandingTakes` keeps a
cluster's settled take when listings JOIN it (none left): the take stands over the grown cluster, the newcomer included,
until the agreement settles, and every listing then changes once, straight to the settled take. Two edges keep R1: a
joiner another cluster serves another settled film holds nothing (the merged cluster waits with no film), and a cluster
a listing LEFT holds nothing either. The newcomer's film while the cluster waits is the owner's accepted exception to
R1 (UK Keighley's "The Ladykillers (1955)" joins Nerve Centre's 2004 cluster and is served 5516 until it settles on
5506): `TakeFlips.Served.standing` marks a take Pending on its cluster's settled film, which neither the R1 audit
(`wrongTakes`) nor the in-between rule (`Unsteady.inBetween`) counts.

The in-between gate fails a wait with no film too. Until 2026-12-05 it let one known cause pass, a wait a RESTART
began (film -> none from the deploy -> film: `StandingTakes` keeps nothing over a restart; 1158 cases at `deploy-rules`,
6 at `deploy` over the drift slices). The next section closes it, and the exception is gone: only a cluster's settled
film standing while it waits is not counted (`Unsteady.inBetween`).

### A deploy holds only the blanking writes, per cluster (2026-12-05)

After a worker deploy, listings that showed a film were blanked on the site: in three days of prod logs
(`trigger:deploy event:=unplaced`) 614 UK, 75 PL, 75 US, 33 DE and 10 ES listings still published moved off their
stored film onto none, 299 in one UK tick (2026-12-04T06:54, build 85126cf5), nearly all `basis OwnMatch, decided_by
accept:joined`, and back once their clusters re-settled. The chain: `StandingTakes` holds no settled take after a
restart, a rules-stamp bump outrules every family (`IncrementalResolver`) and re-keys every verdict
(`AgreementPipeline`), so many clusters wait; R1 serves a waiting cluster with no settled take no film
(`StandingTakes.undecided`), and the projection wrote that none over the film the site showed.

The owner, 2026-12-05, option 2, "hold only the blanking writes, per cluster": after boot the projection never writes
"film to none" for a listing whose cluster has not settled since the worker started. The read model is the memory: no
new store, no seeding. `StandingTakes.settledSinceBoot` (a `ConcurrentHashMap` key set) marks each cluster served a take
with nothing open since boot; `AgreementStage.unsettledSinceBoot` asks it of a take the stage served (a hand
judgement's withdrawal is none). The projection's index (`LiveProjectionIndex.update`) clusters the served takes through
`BlankHolds.held`: a take of no film of an unsettled cluster keeps each listing on the TMDB film the store shows it on,
a listing on none staying on none. New listings, other films, new screenings, removed listings and a settled none are
written as before, so each listing changes at most once, from the old film straight to the re-settled take. The drift
replay judges what users see the same way (`IdentityDrift.Worker.project` serves through `BlankHolds.held` over the
films its store showed, kept across a deploy).

### Step 1 audited: not a deletion, folded into step 2 (2026-12-05)

Step 1 assumed the fill jobs already ask every gap a decision leaves, so the live path was "a second way to get the same
answer". The audit (lane `live-asks-out`, before any code) found three things that make deleting it a redesign:

- **The live path is the asker, the fill a trickle.** Prod, `kinowo_worker_http_total` over the last 7 days:
  `path="live"` 66.6k requests (UK 26.4k, DE 16.6k, PL 10.7k, US 8.1k, ES 4.8k); `path="fill"` 218 (DE 132, PL 78,
  US 8, UK and ES none). UK's live asks peak at 438 a minute; the fill runs at 60 a minute
  (`WorkerWiring.DefaultLookupFillRate`), each round after a 30 s - 2 min drain debounce
  (`MovieChangeStream.Debounce.Worker`), one dependent round (pages, searches, records, director walks) per drain. Moved
  to the fill as it is, a UK burst's ~2k asks take ~35 min a round instead of the take-up's seconds, and under R1 every (probe: scripts/identity-measure --base <main> --head <change> (a UK burst's fill round), base: not yet measured)
  new listing behind them shows no film meanwhile. Raising the fill to the live path's throughput keeps the same
  requests on the same chain: the asking only moves.
- **The agreement stage's own TMDB reads are orphaned.** The stage reads TMDB through `cutoverLookups`
  (`AgreementWiring`: `tmdb = ... cutoverLookups(...)`), and its cluster-alone resolves (the fill take's
  `VerdictSource.nodes`, `ClusterCandidates.read`, the broadcast resolve) ask searches and records the model's whole
  resolve never asks. Those are answered only by the live path: `LookupFill` asks `LiveCorpus.gaps` alone (the model's),
  `AgreementAsker` skips every model-kind question (`Candidate`, `FilmRecord`, `Person`, `VenuePage`), and
  `AgreementQuestions.enqueue` / `OutstandingQuestions` keep `QuestionSystem.Agreement` only. A blind read's wait
  (`ClusterWait(gaps = Set.empty, blindAt)`) names no question either, so nothing would ever ask it: an R1 wait that never
  ends. Routing them needs a new published set (the stage's unanswered TMDB reads) read by the fill.
- **Every replay answers its gaps through the same live path.** The fixture boots (`FixtureTestWiring`, e2e and the
  snapshots), the convergence legs (`ArchiveReplayWiring`), the live drift check and the slice
  (`ProdLookupInputs.lookups`), the drift harness and the what-if (`WhatIfAnswers.live`) start from a store that lacks
  what the recording holds, and fill it by asking the recording "live" inside the take-up. Without the path each needs a
  fill-until-quiet loop (projection tick, fill round, drain, again: one take-up per dependent round, whole-corpus) or a
  test-only store-or-recording stand-in -- either a harness rework touching the drift harness (`Drift-Harness-Refactor:`),
  not the deletion the step promised.

Under R2 the step as written fails: it adds a published set, a harness loop per replay and slower settling to delete
~120 lines. What it was for -- no network, clock or other threads' filings inside a decision -- falls out of **step 2**
instead: the one batch adapter's `fetch(questions)` reads the store in one batch per kind, asks live what the question
memory says is due among the gaps (the clock read once there, at the adapter, an effect leaf), files, and hands the
decision a snapshot. The decision then reads values only; `StoredFirstLookups`' per-question `storedFirst` and the
`LiveAsks` trait fold into that fetch (`LiveAsks.Counted`'s failure count becomes the fetch's own outcome), the replays
keep their recording as the live side unchanged, and the stage's TMDB reads keep their asker. Step 1 is dropped as a
separate step; step 2 carries its deletions and its test (a gap met in a round is asked in that round's fetch, never
from inside a decision).

### Step 2a: the batch adapter's round (2026-12-05)

Landed first, as the plan's step (a) (lane `batch-adapter`): a round of questions is ONE path through two adapter
classes, each a value-in, value-out step.

- **`StoredTmdbLookups.fetch`**: one batched store read per kind of document (questions, the people and finds they name,
  their films and hits), held as the fetch's own value -- no shared holding another round replaces under it -- and each
  question answered from it with its reads named as that question's, from the round's position on the change feed.
- **`StoredFirstLookups.fetch`**: the store's round, then its gaps checked against the question memory at ONE instant
  (the clock read once per round, not once per question), the due ones asked live side by side on the model's pool, read
  back from the store in one batch (`// reread:`), those left unanswered remembered at that instant, and a gap given up
  on read `Failed`. A question asked alone reads the store (a replay's memo still announces its round to the store's
  holding), a gap a round of one.
- **Gone from `TrackedLookups`**: its pool, the one-round-at-a-time runner, the per-kind stopwatches and store-batch
  timer, and its per-question `asking` wrappers: it counts and times reads, and forgets released questions. The
  agreement's search index names searches only (`ObservationReads.ofSearches`), as `AskedSearches` did.
- **The never-read counter** (item 8): `kinowo_worker_identity_store_unread_total`, the documents and hits a round's
  batch fetched that no answer read. Its spec pins a director walk at 1 (the hit of a film he only wrote). It found
  one waste at once: a person search's own ids, its people, were fetched as films' hits; they are not any more.

Left for (b)-(c): `ObservationReads.asking` itself (the thread-local now lives inside the store's fetch and the live
ask only: the stores still name keys through `read`, so the snapshot does not yet carry each question's keys; gone
2026-12-06, "Step 2a, the reading handed down"),
`StoredTmdbLookups`' prefetch holding (kept for the replays' memo, `tools.MemoLookups`, which compiles into older refs),
`LiveAsks` as a trait, and the agreement stage's blind waits naming their questions (R1, every wait ends).

### Step D: the round is the unit; a wake is suppressed only by the version read (2026-12-05)

The owner's "D: make the round the unit", with its gap fixed. `ObservationReads` did two jobs through its thread-local:
it named each store read as the asking question's (the read side), and it named the question whose live ask filed a
change (`changed()` read the thread-local), which `changedBy` then excused. The second is gone: a change is a POSITION
on the feed, nothing more, and a reader of its key is woken unless its read began at or after that position (or the
model holds it open, below). The round's batched read-back (`StoredFirstLookups.fetch`, `// reread:`) begins after
every filing of its live asks, so it observed them: no self-loop, and no cross-gap wake either -- a gap reading what a
neighbour of its round filed read it after that filing (TmdbStoreSpec, "a round whose gaps' live asks file what each
other reads", 0 families resolved again). A filing after the read-back (a slow ask, a retry) wakes the question, whoever
filed it (ObservationReadsSpec; under the filer tag it was excused, and missed unless the corpus held it open).

Gone: `ObservationReads.Change` (its `newestFiler`, its `filed` flag and the merge rule Main #2716 needed), `announced()`
apart from `changed()` (a venue page read and a TMDB filing are one kind of change), `IdentityModelService.filed` beside
`observed`, and the live asks' `asking` wrappers in `StoredFirstLookups` with its `reads` parameter. A reader no longer
holds who filed what, which merge keeps which filer, or which changes wake every reader regardless of position.

Kept, and why:
- **A question the model holds open is woken whatever its position** (5b2ca1662b, Main #3325). It is the same rule, not
  an exception to it: the model keeps one question's answer in more than one place (the corpus's records beside a
  family's own `CandidateGeneration.records`), but the index keeps ONE position per question, the latest read's. A
  family's round reading a record back after filing it does not refresh the corpus's `Failed` copy, which never read
  that version; "held open" is that copy saying so. TmdbStoreSpec's "a record given up on in an outage and filed by
  another round once TMDB is back" fails without it.
- ~~**The read side's thread-local** (`asking` / `read`).~~ Gone 2026-12-06 ("Step 2a, the reading handed down", below).
- `VenuePageIndex.rescan` now swaps its answers in before announcing what moved, as `rereadOne` always did: a read at or
  after a change's position must see its content, or the position rule would excuse a read of the old answer.

### Step 2a, the reading handed down (2026-12-06)

The leftover (a) of step 2: `ObservationReads.asking`, the thread-local naming each store read as the question this
thread was asking (dynamic scope: a read filed under whatever ask was open around it, nested asks saving and restoring
the outer one). Now the reader begins a reading of the question it answers (`reads.reading(question, at)`, or
`readingSearch` / `readingRecord`: forgets what the question read before, records the feed position) and gets back a
`Reading` (`String => Unit`) naming each key it reads, filed at once as before --
so a filing in the middle of an ask still finds its reader (the agreement's `SearchFilings` asks the index on the filing
thread, at once). `StoredTmdbLookups` passes its reading beside its holding to each document reader; a venue page's
key is named by `VenueDetails.detail`, which knows the listing and its enricher's detail group (the page reader
`IndexedPageReader` no longer takes `reads`). Gone with it: `AskedSearches` (a second, outer asking of a search
the store's own lookups already read into the same index), `askingSearch` / `askingRecord` / `askingPage`, and the
anonymous `ofSearches` / `Untracked` overrides (a `Keeps` enum: every question, searches, nothing; a page reader asks
`keepsPages` before it builds the page's question and key, or an untracked reader's page reads cost DE +1 MB a tick).
A reader no longer holds which ask is open on which thread, or why a search is asked twice. Measured on the DE mirror
(`AgreementSearchFilingCost`, 30 ticks, base vs head back to back): quiet tick 24.4 vs 24.3 MB, search filed 22.6 vs
22.5 MB.

### Steps 2b, 2c-fold and 3: judged, not done (2026-12-06)

- **(b) `StoredTmdbLookups`' prefetch holding stays.** The adapter's `fetch` does not make it redundant: the replays'
  memo (`tools.MemoLookups`, a tool file compiled into older refs, which have no `fetch`) announces each round through
  `prefetch` and then asks one by one, and `PrefetchedRecords` and `CorrectionRecords.titledFilms` do the same. Without
  the holding every one of those asks is a single store read (against "batch reads"); moving them onto `fetch` first needs
  the memo off older refs.
- **(c) `LiveAsks` stays a trait.** Folding it into `StoredFirstLookups` swaps a three-method port for the concrete
  `QuestionMemory`, and it leaves the hidden state that matters untouched: the per-thread failure count behind
  `LiveAsks.read` / `Counted`, which the agreement's asks share (`AgreementQuestions.hostsNoted`). There is nothing for a
  reader to drop.
- **(c') The failure count is the ask's own (2026-12-06, the owner's "do it").** Each live ask's lookups are built over
  its own `LiveAsks.Requests` (`LiveAsks.perAsk`: the counted fetch, TMDB's and IMDb's clients over it, one
  IMDb-suggestions flight shared across the asks as before), and `LiveAsks.read` returns what they came to, a
  `Requested` value (failures, the latest failure, the host last requested). The two thread-locals behind it
  (`LiveAsks.failed`, `lastFailure`) and the live read's `RequestedHost` recording go: a reader sees from
  `StoredFirstLookups`' `live: LiveAsks.Requests => IdentityLookups` what a remembered failure depends on. Behaviour is
  unchanged for every read the asking thread makes (all of TMDB's and IMDb's, synchronous `get`s); a read that failed on
  another thread, unseen before, now counts as its ask's (`LiveAsksSpec`). The replays' and the what-if's lookups
  (`ProdLookupInputs.lookups`, which the what-if's tool files reach in older refs too) hand the same lookups to every ask
  and count nothing: a failed read there is remembered as a non-answer. The agreement's and the fill's asks kept
  `AgreementQuestions.hostsNoted` (`RequestedHost`, the host breaker's noting in every chain) for the host of a failure
  that names none, until the HTTP thread-local sweep (2026-12-06): the host breaker now marks each failure with its host
  (`tools.RequestedHost.mark`), and the fill's budget keeps each failed read with the host it asked.
- **The identity and worker thread-locals (2026-12-06, the owner's "remove all thread locals wherever possible").**
  `BatchReads`' scope: `TrackedLookups.inBatch` hands the batch the lookups it reads through, a view counting to the
  batch's `BatchReads.Reading`, and `inResolve` a resolve's (`BatchAnswers` sharing the batch's answers with it), so a
  read counts by the lookups it went through, not the thread a scope was set on. `RuleAblation`: a value of the
  resolve, made by `ResolveStages` from the rule names the ablation harness hands `IdentityResolver.resolve`, held by
  its `Acceptance` and constraint edges (and no longer handed to `Regions.inOrder`'s threads). `LookupGaps`: gone --
  its one recorder threw `LookupGap` as it recorded,
  so the per-thread count only repeated the failed read's `Unknown`, and the fill's round recorded none. Kept:
  `CreditRelation`'s per-thread ICU transliterator, a cache of an instance that locks itself per call.
- **Step 3 (item 4), one round engine: already done.** `HeldAnswers.rounds` is the one round loop, with one held map
  (its receipt). `HeldRoundLookups` is already the shared base of `HeldLookups` and `FamilyLookups`, and
  `FamilyLookups`' numbering and `worthReading` are domain logic. `KeySource` is the source side, not a second engine.
  A further fold deletes about 26 lines and adds about as many back as `fetch` / `prefetch` overrides, plus a hop. Its
  one wart, `KeySource.read` calling `HeldLookups.fetched`, is not worth a landing on its own.

### Step 2c: the blind waits name their questions (2026-12-05)

The owner's option A ("3 A", 2026-12-05): a wait names what it waits for, so the one retry and give-up path ends it. The
agreement's fill read blind (`ClusterVerdicts.weighed`: the fill's evidence nodes met a TMDB page, search or record not
answered) kept `ClusterWait(gaps = Set.empty, blindAt)`: due only once something was filed, never settled (`settles`
required `blindAt.isEmpty`), and its TMDB questions -- asked by nothing but the stage's own resolve -- retried by no one
meanwhile. Measured on the prod mirror's staging records (`identity_staging`, the last day kept): UK 471 clusters sat in
such a wait, naming no question (436 of them for 45 min, all ending together), PL 1 (65 min), DE, US and ES 0;
none open at the measurement.

- **Named**: `HeldLookups.knownIn` returns the questions it read `Unknown` with its none (`Noted.asked`), so the fill's
  wait carries them as its gaps and the apply hands them on (`wanted`): `QuestionHandOver.attemptedSince` reads the
  decisions again once they are given up on, as for every other wait, and `StageWaits` types the take Pending on them,
  so `StandingTakes` serves the last good take meanwhile (R1).
- **Retried**: a blind wait is due, besides on a filing, once each question was tried (the one settle rule,
  `settles`): read again, its live read asks what the question memory's backoff lets, so the failures count up to the
  give-up.
- **Ended**: given up on whole (`ResolveKeys.AllGivenUp`: tried, and answered or given up on), the verdict is kept with
  no fill -- "keep the previous take or none", never a fill decided without them -- its receipt holding the reads
  unanswered, so a later filing decides it again. Where the store's lookups read a given-up question `Failed` (fix 4b),
  the fill is decided on the rest as everywhere else.

No deadline was needed: every blind wait names at least one question (its none comes from a read that gave `Unknown`).
