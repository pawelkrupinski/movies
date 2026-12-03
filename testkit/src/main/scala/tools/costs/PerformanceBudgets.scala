package tools.costs

import tools.costs.PerformanceBudget.{Band, bytes, ceiling, operations}

/**
 * Every hot path's cost budget, in one place: what it measured when its budget was set, and what its
 * spec holds it to. Each names the spec that reads it, and `PerformanceBudgetsSpec` fails on one no
 * spec reads.
 *
 * An allocation budget (`bytes`) is a two-sided RATCHET around `measured` (`PerformanceBudget.DefaultBand`,
 * 0.85x to 1.15x unless it names a wider band): its spec fails when the path costs MORE (a regression) and
 * when it costs LESS (a stale figure). So `measured` is always today's cost, never a number from months
 * ago that a regression can hide under. A `ceiling` only bounds from above (and is what a figure under ~10 KB
 * must be, or carry a wide `Band`: PerformanceBudgetsSpec, "small figures are noise"); an `operations` count is exact.
 *
 * HOW TO UPDATE ONE — deliberately, never to make a red build green:
 *  - It went red ABOVE its band (a regression):
 *    1. Find out WHY the path costs more. A regression is fixed, not budgeted: a cache that stopped
 *       hitting, a copy per element, a read of rows nobody keeps.
 *    2. When the cost is a deliberate trade (a page that now shows more), re-measure on the parent
 *       commit and on yours with the spec's own `info` lines (each prints `name: actual, held to
 *       floor..limit`; every check also appends to `target/performance-budgets.tsv`), two runs on an idle
 *       machine, to see what moved and by how much.
 *  - It went red BELOW its band (the path got cheaper): the same, in the commit that made it cheaper, so
 *    the gain is held from then on.
 *  - THE FIGURE WRITTEN DOWN IS CI'S, NOT A LAPTOP'S. A Mac's JVM lands ~3-5% off CI's Linux one, and
 *    figures re-measured locally turned Main red twice on 2026-10-24. Every row of ci.yml that runs a budget
 *    spec uploads its `performance-budgets.tsv` as a `performance-budgets-<row>` artifact, and
 *    `scripts/adopt-ci-budgets <run id>` sets each `measured` here to the median of that run's figures (a
 *    figure outside its band only with `--out-of-band`, for a deliberate trade). After a red Main run on a
 *    budget you moved on purpose, adopt that run's figures in the fixing commit (`Fixes-Red:`); after a green
 *    one, they recalibrate a figure that drifted.
 *  - Either way, say in the commit message what moved and both numbers, and add a dated note here.
 *  - A path whose runs genuinely spread wider than the default band names its own `band =` with a comment
 *    saying what spread was measured — never to quiet a regression.
 *
 * Allocation is per thread (`AllocationMeter`), warmed and the median of several runs, so it holds on
 * a loaded machine; operation counts are exact.
 */
object PerformanceBudgets {

  private def kb(n: Double): Long = (n * 1024).toLong
  private def mb(n: Double): Long = (n * 1024 * 1024).toLong

  // ── Web renders over the fixture corpus (Poznań, `RenderBudgetSpec`) ──────────────────────────
  // Measured 2026-10-04 on e3a5b22ef, two runs within 1%, through the production actions in `Mode.Prod`
  // (its memoising minifier renders the shared stylesheets once; a test-mode controller re-renders them
  // per page, which put the warm film page at 3.64 MB) — the gzip-accepting request whole, body bytes
  // included. NOT the same scope as the commit-message figures for these pages: 0e2630b9b's "film page
  // 3,718 -> 1,731 KB" is one Warsaw film rendered and written; the budget here is Poznań's HEAVIEST film
  // (196 showtimes), and its cost grows with the showtimes (Warsaw's 524-showtime film writes ~2x).
  // "Cold" includes filling the minifier's memo, which is why the film page's cold is above its warm.
  // Lowered 2026-10-11 when the listing, film and facet pages stopped embedding every country's city
  // catalog (`KINOWO_CATALOG`, then the `/` landing's alone), measured against parent ee9c28631:
  // listing warm 2.03 -> 1.30 MB, film page warm 4.00 -> 2.81, cold 5.83 -> 4.63, facet warm 2.14 -> 1.30.
  // Re-measured 2026-10-24 on f4d30dacc when budgets became two-sided ratchets (four runs, one in a fresh
  // JVM, every figure within 2.2% across them; Main's `chrome / stable` rows, Linux, printed within 5% of
  // these — film page warm 2.89, /api/repertoire cold 12.84 — well inside the 15% band): listing cold 20.0 -> 18.3 MB, warm 1.30 -> 1.26, film page
  // cold 4.63 -> 4.50, warm 2.81 -> 2.75, facet warm 1.30 -> 1.26, landing 990 -> 1,040 KB, /api/repertoire
  // cold 14.3 -> 13.4, warm 1.35 -> 1.28, /api/details cold 4.15 -> 4.13, warm 651 -> 663 KB; blob hit 7.0 KB.

  /** The city listing with every controller cache empty: schedules, cards, JSON-LD all built. 18.3 -> 20.4 MB on
   *  2026-10-24 for the cards' curated search spellings (846a6b572, then dbee52416's leaner fold): Main measured 19.49
   *  before them, 20.43 / 20.44 after. */
  val ListingCold = bytes("listing render, cold caches", measured = mb(20.4))
  /** The city listing with the controller's caches full and the response blob missed (`?diag=`). 1.33 -> 1.46 MB on
   *  2026-11-21 when shared.js became 18 modules: the 18 more `routes.Assets.versioned` tags cost ~7 KB each HERE, every
   *  one a classpath lookup for a `.md5` digest the test classpath has no copy of (Play caches a digest only once it
   *  finds one). Back the same day when the modules became one bundle again (`js/shared.bundle.js`,
   *  `project/JsBundle.scala`): two tags, `i18n.js` and the bundle, as before the split. 1.33 -> 1.35 then: Main's own
   *  figure, 1.35 both before the split (run 44871402282, 7174d3d16) and with the bundle (run 44941552101, 8b1aa6ee6);
   *  the 1.33 was October's, drifted within its band. */
  val ListingWarm = bytes("listing render, warm caches", measured = mb(1.35))
  /** The city listing served from the gzipped blob. A ceiling, not a ratchet: at 7.2 KB the JVM's allocation granularity
   *  moves the figure more than the default band (the rule for every figure under 10 KB, PerformanceBudgetsSpec), and
   *  what it guards against, a hit that rebuilds the page, is three orders of magnitude over. */
  val ListingBlobHit = ceiling("listing render, response blob hit", limit = kb(10))
  /** The heaviest film page, cold and warm. */
  val FilmPageCold = bytes("film page render, cold caches", measured = mb(4.61))
  val FilmPageWarm = bytes("film page render, warm caches", measured = mb(2.87))
  /** The facet page of the country the most films list. 1.27 -> 1.40 MB on 2026-11-21, the 18 module tags as for
   *  [[ListingWarm]], and back the same day with the bundle: 1.34, Main's figure both before the split (run
   *  44871402282) and with the bundle (run 44941552101), and a laptop's at both within 1 KB. The 1.27 was not what the
   *  page cost before the split: it was October's figure (a6cc38c66, Main run 2519), drifted within its band. */
  val BrowseWarm = bytes("facet page render, warm caches", measured = mb(1.34))
  /** The `/` city-selection landing. It embedded every country's city catalog, so it grew with the roster
   *  (2.95 -> 5.21 MB when the US went from 468 metro pages to 2,003 town pages); it now carries only its
   *  own country's pane, rendered once per process (`PickerFragments`), and fetches the rest after load:
   *  5.21 MB -> 990 KB, measured 2026-10-11. */
  val Landing = bytes("landing render", measured = kb(1043))
  /** `/api/repertoire` and `/api/details`, every film's JSON built (cold) or kept (warm). */
  /** 13.4 -> 15.3 MB on 2026-10-24 for the films' curated search spellings, which the apps' payload carries: Main
   *  measured 14.67 before them, 15.55 after (15.00 locally). */
  val ApiRepertoireCold = bytes("/api/repertoire render, cold caches", measured = mb(15.6))
  val ApiRepertoireWarm = bytes("/api/repertoire render, warm caches", measured = mb(1.29))
  val ApiDetailsCold    = bytes("/api/details render, cold caches", measured = mb(4.18))
  val ApiDetailsWarm    = bytes("/api/details render, warm caches", measured = kb(657))

  /** Schedules a second render over an unchanged read model builds again: none, in every fixture city
   *  (`RenderBudgetSpec`) and in a city with a venue on an earlier clock (`ScheduleCacheBudgetSpec`). */
  val ScheduleRebuildsOnRepeatRender = operations("schedules rebuilt by a repeated render", limit = 0)

  /** `FilterDescriptionSpec`: an unfiltered listing's description over 600 films, which must not build the
   *  filters' universes (~1 MB a New York render when it did). 4.0 -> 2.9 KB re-measured 2026-10-24 on
   *  f4d30dacc (three runs, identical). A wide band: at ~2.7 KB the JVM's allocation granularity alone moves it
   *  ±15% (CI read 2.9, 2.6 and 2.5 KB on Main runs 2519, 2540 and 2602 the same day, no change on its path),
   *  and what it guards against is three orders of magnitude off. */
  val UnfilteredListingDescription =
    bytes("unfiltered listing description, 600 films", measured = kb(2.7), band = Band(upper = 1.5, lower = 0.6))

  // ── The browser (`PageJsBehaviourSpec`, real Chrome) ──────────────────────────────────────────

  /** DOM queries one listing filter pass makes — the same on the fixture listing and with
   *  10,500 more pills, so a query per pill or per cinema group cannot come back. */
  val FilterPassDomQueries = operations("DOM queries in one listing filter pass", limit = 20)

  // ── The identity projection over the settled fixture corpus (`IdentityCutoverEndToEndSpec`) ───

  /** A scoped tick with nothing moved, and a whole one, on the projecting thread. The quiet tick measured
   *  6.52 MB on 7f10382ca, the commit that first set it (at 5.62, which no run reproduces): six of its seven
   *  runs within 0.2%, the seventh the hourly whole read; 7.50 MB with C2 off (`-XX:TieredStopAtLevel=1`).
   *  5.02 MB (5.00 and 5.02, two runs) once the agreement stage stopped reading each of the 3,459 questions it
   *  waits on every quiet tick (9.35 MB: 4.4 MB of `QuestionMemory` reads, read only once the memory marks).
   *  5.33 -> 3.98 MB on 2026-10-30 with agree-or-none (aed6950bb): Main's e2e row measured 3.98-4.13 on every run since
   *  (#2617..#2647, 3.98 on run 3932, adopted), 5.21 / 5.85 before; locally 5.32 with its src/main reverted, 4.35 with
   *  it. Still no venue slot built (`QuietProjectionSlotsBuilt`).
   *  3.98 -> 5.02 MB on 2026-10-31, agree-or-none removed (identity-flips-structural step 6, the owner: decide from the
   *  inputs as they stand): a deliberate trade, the fixture's clusters whose records its recording never files serving a
   *  provisional film the stage reads, as before aed6950bb. Main's e2e row on github.com printed 5.02 (run 41234591191);
   *  locally 4.35 on its parent d9261accb, 5.34 with the step's model commit alone and 5.31 at the step's tip.
   *  5.02 -> 5.90 MB on 2026-11-27 when the film id counters moved onto the keyed store (2c880a9d61): a deliberate trade,
   *  the in-memory store now decoding every read from its BSON bytes as a Mongo read does, where it handed back its map.
   *  Every tick reads the whole map (`FilmIdMapping.load`), so the fake now pays what production's Mongo store always
   *  paid: 483 KB a read of 613 counters, 373 KB of it the BSON decode, the store layers above it ~110 KB. Main's e2e row
   *  printed 5.90 (#2966, run 45910538517); locally 5.32 on its parent e717c5f48c, 6.28 at it. */
  val QuietProjectionTick = bytes("quiet identity projection tick", measured = mb(5.90))
  /** The whole tick: 34.1 -> 36.1 MB, re-measured 2026-10-24 (35.92 / 36.71 / 36.07 locally on quiet-tick-alloc's
   *  3ef51dd60; Main's e2e row printed 35.01 on ff779d962 — CI's Linux JVM runs ~3% under a Mac's here). */
  val WholeProjectionTick = bytes("whole identity projection tick, nothing moved", measured = mb(36.1))
  /** Venue slots built by projections over a corpus where nothing moved. */
  val QuietProjectionSlotsBuilt = operations("venue slots built with nothing moved", limit = 0)

  // ── The projection's listing read, on the wire (`ListingReadBudgetIntegrationSpec`, real Mongo) ──

  /** Whole listing rows fetched beyond the venues the read keeps: a venue no longer live, or the archive's
   *  copy of a venue with an accepted listing, is never fetched. */
  val ListingReadRowsBeyondKept = operations("listing rows fetched beyond the venues kept", limit = 0)
  /** A read over archives nothing was written to since (60 archived venues, 15 accepted, 40 live): no whole
   *  row and no id scan: the two archives' stamp reads alone. */
  val QuietListingReadRows      = operations("listing rows fetched by a quiet read", limit = 0)
  val QuietListingReadCommands  = operations("Mongo reads sent by a quiet listing read", limit = 4)
  val QuietListingReadDocuments = operations("documents returned to a quiet listing read", limit = 75)

  // ── Fixed ceilings: a bound the path must stay under, not a measured cost ────────────────────

  /** `ShareCardPostersSpec`: refusing an 8000×12000 progressive JPEG before decoding it, which would
   *  take hundreds of megabytes of raster. */
  val GiantProgressivePosterRefusal = ceiling("refusing a giant progressive JPEG", limit = mb(4))

  /** `AgreementStageSpec`: an agreement apply over 150 clusters whose verdicts stand, the version moved by a filing that
   *  reached none of them. 2026-11-30: 7.2 MB (48 KB a cluster) while every apply parsed each standing cluster's
   *  billing again for the posters it shows and the piece it names; 0.66 MB (4.4 KB) once both were kept with the
   *  model's decision. The ceiling sits between the two, past a laptop's spread. */
  val AgreementStandingClusters = ceiling("agreement apply over 150 standing clusters", limit = kb(15 * 150))

  /** `DecisionRoundsSpec`: a cluster's house productions decided in rounds (`AgreementCandidates.productionsIn`), five
   *  families' 16 searches of a relay's titles and their 80 records. 2026-12-03: 106 MB in 160 rounds while each search
   *  and record was a round of its own, every round parsing every hit before it again for a house's banner (DE: a quiet
   *  agreement tick 26 MB on 2026-12-01, 105 MB after stage 4b); 3.4 MB with the searches and records a round each but
   *  every hit parsed again in each; 1.3 MB with each title parsed once a decision. The ceiling sits between the two. */
  val AgreementProductionRounds = ceiling("house productions decided in rounds, 16 searches and 80 records", limit = mb(2))

  /** `SearchFilingsSpec`: the heap the agreement stage's index of what each TMDB search read holds
   *  (docs/design/search-filing-ids.md, section 3, the memory-budget rule) at the largest country's size: UK's ~40k
   *  (document, search) pairs, 7,000 searches each reading its root and five of 10,000 films. Held by what BUILDING it
   *  allocates on the spec's thread, an upper bound of what it holds that no other spec in the JVM moves: 11.96 MB
   *  (2026-12-01; a used-heap reading after collections put what it holds at 3.6 MB alone, ~90 bytes a pair, under the
   *  design's 6 MB, but read 6.7 MB beside the other specs). The ceiling sits past a laptop's spread. */
  val AgreementSearchIndexHeap = ceiling("agreement search index, 40k (document, search) pairs built", limit = mb(14))

  /** `MemoSpec`: 100 dirty-index checks of a kept receipt of 20 TMDB searches and 20 family answers against a filing it
   *  does not read -- what each kept verdict costs an agreement apply a filing elsewhere came before
   *  (docs/design/search-filing-ids.md, section 3, "Measured after stage 2"). 2026-12-03: 1.79 MB while each check made its
   *  reads' filing ids afresh (a search's through a regex), 83 KB once each read holds its own (the iterator's pairs
   *  alone). On the DE mirror probe that took the quiet tick from ~105 to ~92 MB. The ceiling sits past a laptop's
   *  spread. */
  val AgreementReceiptFilingCheck = ceiling("100 checks of a 40-read receipt against a filing it does not read", limit = kb(200))

  // ── The agreement stage's decisions decided in rounds, a first apply over 100 clusters each (`RoundAllocationBudgetsSpec`) ──
  // Measured 2026-12-03 on 641b65f555 (one apply on the applying thread, a laptop; 20 clusters cost a fifth, so it is linear,
  // ~1.3 MB a cluster on a fresh stage). Each is a CEILING at 1.5x its figure: the spec proves every row by doing the same
  // work twice, which lands at 2x and must fail it, while a laptop's 3-5% off CI's figure stays green. Born from the
  // 2026-12-03 incident: a refactor made each search and record a round of its own and an apply allocated 105 MB for 26.
  // A figure that falls is lowered here with it (the ceiling follows `measured`), so a gain is held too.

  /** 100 clusters of one billing the four families agree on: each verdict, and the families' resolves under it, in rounds
   *  over the answers, TMDB's find and the question memory. Measured 130.5 MB. */
  val AgreementClusterVerdictRounds = ceiling("agreement: 100 cluster verdicts and their families' resolves decided in rounds", limit = mb(196))
  /** 33 clusters of three venues' billing of one title only IMDb holds, the selected fill rule taking it, read through TMDB's
   *  records and the venues' pages. Measured 40.8 MB. */
  val AgreementFillRounds           = ceiling("agreement: 33 fills over TMDB's records and the venues' pages decided in rounds", limit = mb(61))
  /** 100 unmatched clusters whose venue poster matches one of two TMDB candidates. Measured 116.9 MB. */
  val AgreementPosterRounds         = ceiling("agreement: 100 clusters' venue posters decided in rounds", limit = mb(176))
  /** 100 model takes the venue posters and two families contradict, each correction read afresh. Measured 138.0 MB. */
  val AgreementCorrectionRounds     = ceiling("agreement: 100 model takes' corrections decided in rounds", limit = mb(207))
  /** 100 unmatched clusters naming their film by a catalogue id, mapped through Wikidata. Measured 125.0 MB. */
  val AgreementCatalogueRounds      = ceiling("agreement: 100 clusters' catalogue ids decided in rounds", limit = mb(188))
  /** An apply past the first meeting 100 clusters of a new shape, each asked inline and read again. Measured 127.0 MB. */
  val AgreementInlineAskRounds      = ceiling("agreement: 100 clusters of a new shape asked inline and read again", limit = mb(191))
}
