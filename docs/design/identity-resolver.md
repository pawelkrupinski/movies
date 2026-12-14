# Identity resolver: film identity as a function of the listing set

> **How to read this file.** §1–18 are HISTORICAL — the design and rollout record of the old film pipeline, the shadow
> run and the per-country cutover; the classes they name (`ScrapeLanding`, `FilmCanonicalizer`, the staging fold, …)
> are deleted. **Current reference:** §14 (calibration tooling), §19 (the paced lookup fill), §20 (the unified evidence
> model) and §21 (the consolidated rules). For investigating takes today use the tools in
> `.claude/skills/identity-investigation/SKILL.md`; what was tried and not landed is in `docs/identity-experiments.md`.

Status: implemented and the ONLY path. Every country is cut over; ea3d56300 (2026-10-03) removed
the cut-over switch and the shadow run, and 43e8ed84c (2026-10-04) deleted the old film pipeline
(`ScrapeLanding`, the staging fold, `FilmCanonicalizer`, `MixedFilmSplitter`, `SideCollectionMove`,
`TmdbCandidateSearch`, `UnresolvedTmdbReaper`, …). Sections 1–18 are the design and rollout record:
the old-pipeline classes, the shadow run (§17) and the switch (§18) they name are gone. §19 (the
lookup fill) and the calibration tooling (§14) describe what runs today.

Original status: design, 2026-09-25. Prerequisites (a) to (d) below were on branch `identity-prereqs`.
The shadow prototype is on `identity-resolver-proof` (test code only). The proof report is the
source for every number marked *(proof)*.

Related: `docs/read-model-convergence.md`, `docs/promotion.md`.

---

## 1. The problem

> *Historical (§1–18): the old pipeline and the rollout. Current reference starts at §19; §14 is still current.*

Today no single place decides which film a listing belongs to. Identity is decided a little at a
time by stages that each mutate stored state, and each stage reads what the previous ones wrote:

| stage | code | what it decides |
|---|---|---|
| decoration stripping | `TitleNormalizer`, `ScrapeListing.cleanTitle`, `FormatTags` | the title a slot and a row are keyed by |
| landing | `ScrapeLanding`, `ListingLanding`, `CorpusIndex`, `MovieCache.recordCinemaScrape` | which row a scraped listing is written to, or whether it is diverted to staging |
| staging fold | `StagingFold.planGroup`, `MongoStagingFolder`, `FoldOnStagingEnriched` | which newcomer rows become which film, and which retire |
| settle | `FilmCanonicalizer.groupByFilm` / `clusterByFilm`, `MixedFilmSplitter`, `SettleReaper`, `MovieCache.collapseCluster` / `settleResolved` / `backfillEmbeddedYears` | merges and splits after the fact |
| re-key / backfill | `MovieCache.rekey`, `RekeyReason.*`, `SideCollectionMove`, `ReadModelBootHeal.healMissingCards` | moving a row, with its slots, screenings and card, to a new key |
| TMDB resolution | `MovieService.resolveStagingRecord` / `lookupTmdb`, `TmdbCandidateSearch`, `ResolutionCache` | which film a row *is* |
| reapers | `UnresolvedTmdbReaper`, `StagingReaper`, `EnrichmentReaper` | re-asking, and concluding "no match" |
| vetoes | now `ListingConstraints` (prerequisite b): the venue-denied candidate, the decoration veto, the bare-listing home, the Faust containment refusal, the same-title slot split | refusing a merge one of the above would make |

State is keyed by derived strings. `CacheKey` is `sanitize(displayTitle)|year`. A slot is
`CinemaShowing(cinema, sanitize(cleanTitle))`. `FilmId` is minted from the key a row was first
created under. Each of those strings is a function of mutable state (the dominant spelling, TMDB's
year), so the output of the pipeline depends on the order listings arrive in and on the stored
history. Every bug below is one of four shapes: **order-dependence**, **churn** (a fixpoint that
is never reached), **data loss on re-key**, and **wrong merges**.

### 1.1 Incidents

From the proof report's historical replay and `git log origin/main --since=2026-09-23`: 584
commits, of which about 50 are identity fixes. A selection:

| incident | shape | fix on main |
|---|---|---|
| "A Star Is Born" 1954/1976/2018, three US venues, no published year, unioned into one row | wrong merge, order | `StagingFold` files differently-resolved rows at TMDB's year (5572eb461, b51a0194d) |
| Met "Samson i Dalila" 2026 folded onto DeMille 1949 because a bare listing resolved the title | wrong merge | `MixedFilmDetector.deniesFilm` in the fold, stitched evidence (c155fd983) |
| Kino Amok's bare "Samson i Dalila" moved between two rows every tick | churn | the bare listing's one home (c155fd983) |
| Kinoteka's Wong Kar Wai "Happy Together" bound to Kim Jeong-hwan's 2018 film by a yearless IMDb rung | wrong resolve | venue-denied candidate in `lookupTmdb` (4bfe094b2) |
| "It Ends with Us" landed on "It Ends" when it arrived second, but resolved alone when both arrived together | order | `listingDeniesFilm` on decoration landing (95f17ad40) |
| "Zärtlich kreist die Faust" (1990) adopted onto Murnau's "Faust" (1926) by containment | wrong merge | venue-denied containment fold (b2d308432) |
| Belle 2013/2021 (Arc Blackpool), Sinn und Sinnlichkeit 1995/2026 (Cinema-Arthouse) shared one slot, so one film showed the other's showtimes | data corruption | same-title slot split by year (338af3edf) |
| Marion Theatre Ocala's "Planet of the Apes" (Schaffner, no year) and "Planet of the Apes (2001)" (Burton) still shared one slot: one year among two is no year *disagreement* | data corruption | the same-venue fold also splits on directors crediting no common person, `ListingConstraints.venueCreditsApart` (branch `slot-key-collisions`) |
| "It" 1990/2017: yearless rows folded by title | wrong merge | unresolved groups filed at their bracketed years (e96dbf496) |
| Avengers rerelease and new arrival orders | order | 3ddc1a100 |
| A late-resolving row's showtimes lost when TMDB's year re-keyed or folded it | data loss | ce90509fd |
| A re-scraped slot's landing depended on the row's other venues | order | 617681c45 |
| A fold's retired rows collided with the survivor (E11000); duplicates deleted before the survivor landed | data loss | bc640f6ea, 4eb3ec7dd, 8983eced0 |
| A forced re-resolve re-keyed off the stored title key | churn | 5e1667746 |
| A doubted TMDB match stripped and rebuilt by every sweep | churn | 0719191cd |
| Vue showtimes deleted on re-key (UK); read model 4.5 h short after an id-scheme change; BackfillRM wiped screenings | data loss | earlier, the FilmId phases (removed with the old pipeline in 43e8ed84c) |
| 9 days of logs, 1,211 key moves, 122 ping-pong pairs (`99seasonthematrix` ↔ `cineworld30thematrix`, 12× each way) | churn | FilmId phase 1 (743dd9f37) |

Each fix is local: it adds one more veto, window or tie-break to one stage. The hard-cluster
ratchet (`HardClusters`, `expected-hard-clusters-*.txt`) keeps them fixed, but three merge
bugs found in the 2026-09-16 audit are still open, and each new cluster has so far exposed a new
order. The fixes also compose badly. The same predicate was asked five different ways (see §4),
and at the time of writing another branch is narrowing those vetoes because they over-fire:
Poland lost 8 TMDB matches.

### 1.2 What the proof established

The proof checked each assumption on 5 hard-cluster corpora, 5 full recorded corpora (recorder run
36153174348) and 150 generated corpora, and gave each check a mutation that shows it can fail.

| claim | held? |
|---|---|
| A1: the lookup multiset is a function of the listing set | yes: 21 presentations of every corpus were identical, and the lazy-lookup mutant was caught |
| A1: the recorded trees answer every resolver query | **no**: gaps of PL 200, UK 140, US 18, DE 2 (→ prerequisite d) |
| A2: constraint resolution is order-independent | yes: 5,000 random graphs × 20 orders; the first-wins mutant was caught |
| A3: a title-derived family key is complete | **no**: every one leaks edges; only the block closure is complete (→ prerequisite c) |
| A4: assignment by overlap gives stable IDs | the rule held; its input (unique listing IDs) did **not** on DE (→ prerequisite a) |
| P1: order independence, P3: no cannot-linked pair in a cluster | yes |
| P2: fixpoint | 9 of 10 corpora; failed on DE through the listing-identity collision |
| P4: no key derived from title or year | yes for *derived* years; a page-less venue's own published year must be in its listing key |

---

## 2. Target architecture

```
  scrapes ──► EVIDENCE STORE ──► RESOLVE ──► ASSIGN IDS ──► PROJECTION
              listings, keyed     clusters =   stable FilmId   movies / slots /
              by ListingKey,      resolve(E),  by overlap      screenings / read model,
              + cached lookups    pure         with previous   all keyed by FilmId
                                                               and ListingKey
```

1. **Evidence store.** Append/replace per venue scrape. One document per listing
   (`ListingKey` → the listing exactly as the venue published it, and its showtimes), plus the
   lookup cache: the venue's detail answer per `(venue, page)` and the TMDB answer per
   `Evidence.key`. `cinema_scrapes` (`ScrapeArchiveRepository`) already holds the raw rows; the
   store is that archive with a listing-level key, plus the answers `EnrichmentCache` and
   `ResolutionCache` already persist. Nothing in it is derived from another listing.
2. **Resolve.** `clusters = resolve(E)`. It is a pure function of the listing set and the cached
   lookups, per family (§5). The steps: enumerate the lookups in sorted order, collapse identical
   evidence into nodes, draw edges only within blocks, and solve (§3). No stored film is read. It
   replaces the identity decisions in `ScrapeLanding` / `ListingLanding`, `StagingFold`, the settle
   (`FilmCanonicalizer`, `MixedFilmSplitter`, `collapseCluster`, `settleResolved`,
   `backfillEmbeddedYears`) and the "no match" concluding in `UnresolvedTmdbReaper`.
3. **Assign IDs.** `IdAssigner` (§6) maps each new cluster to the previous FilmId it overlaps
   most. It never reads a title or a year.
4. **Projection.** A film document is a *view*: displayTitle, year, TMDB/IMDb ids, ratings and
   the merged fields, computed from its cluster's listings and lookups (today's
   `MovieRecordMerge` / display-title picker, moved). `movie_slots` and `screenings` are keyed by
   `(FilmId, ListingKey)`. `ReadModelProjector` reads films and slots exactly as today. A cluster
   change moves slot rows between FilmIds by ListingKey, so it never re-derives a slot key.

Enrichment (ratings, posters, synopsis) stays keyed by FilmId and hangs off the projection,
unchanged. Rating lookups are per-film, not per-listing, and have nothing to do with identity.

### 2.1 What gets deleted at the end

- `CacheKey` as an identity (it stays a display/lookup string, as `key` already is on `movies`);
- `ScrapeLanding`'s divert / redirect / variant-rekey logic, `ListingLanding`, and `CorpusIndex`'s
  decoration and search-key lookups;
- `StagingFold`, `MongoStagingFolder`, the staging collection and `StagingReaper`;
- `FilmCanonicalizer`'s clustering and `MixedFilmSplitter`, together with `SettleReaper`,
  `MovieCache.collapseCluster` / `settleResolved` / `backfillEmbeddedYears` / `rekey`, every
  `RekeyReason`, and every `MergeReason` except the reporting of `IdAssigner`'s merges;
- `SideCollectionMove` (slots move by ListingKey inside the projection write);
- `UnresolvedTmdbReaper`'s concluding (a no-match is simply a cached lookup answer, re-asked on TTL);
- `ScrapeListing.prepare`'s per-title fold, which erases the very rows listing identity needs;
- the per-film re-resolve paths `MovieService.resolveTmdbOnce` and `retryUnresolvedTmdb`, in
  favour of the resolver's per-evidence resolve (`resolveStagingRecord`'s body, without a stored
  row).

---

## 3. The constraint model

There is one module, `services.evidence.ListingConstraints` (prerequisite b), and one solver.

**Edges** are drawn only between two nodes that share a block key (§5):

| kind | tier | rule | source today |
|---|---|---|---|
| must | 1 | same TMDB id | the write-time tmdbId fold, `groupByFilm` |
| must | 2 | same sanitised title | the landing's same-titled rows, the sanitize group |
| must | 3 | same search form (decoration / programme banner stripped), or one side's original title is the other's title | `FilmCanonicalizer.searchKey`, `TitleContainment`, `keysForAlias` |
| cannot | – | different TMDB ids | – |
| cannot | – | `VenueDeniesFilm`: a venue's own year AND director contradict the other's film | `ListingConstraints.slotDeniesFilm` |
| cannot | – | `OriginalTitleNamesAnotherFilm` | `ListingConstraints.originalTitleNamesAnotherFilm` |
| cannot | – | `CinemasDescribeDifferentFilms` | `ListingConstraints.cinemasDescribeDifferentFilms` |
| cannot | – | different instalments | `SequelMarker.differentInstalments` (to be routed through `ListingConstraints`) |
| cannot | – | different bracketed years, with no shared film | `EmbeddedYear` (to be routed through `ListingConstraints`) |

**Solving** (`ConstraintSolver` in the prototype). Cannot-link wins: two components never unite
while a cannot-link joins them, so P3 holds by construction. Nor while they hold two different
films: a node's film is a cannot-link to every node of another film, kept per component, because
edges are drawn only between nodes sharing a key and must-links chain through nodes that share
none (PL recording 36321731194: a festival's spellings joined "Kumotry", "Ścieżki życia" and
"Niesamowite przygody skarpetek 3" into one cluster and the resolve failed its own invariant).
Must-links are applied tier by tier,
and within a tier in the order `(min key, max key)`. A node whose tier edges reach two components
that are cannot-linked to each other, or hold different films, is **ambiguous** and is left alone for that tier. That is the
bare "A Star Is Born" beside 1954 and 2018. Alone means joined to neither side, not split from its
own kind: ambiguous nodes that are no side of their ambiguity (hold no film, are cannot-linked to no
component they reach) join each other by their must-links, in components holding no other node, so
the bare spellings of one title form ONE component that still takes neither side. Only in the FINAL
partition: the round-A partition the family votes over leaves each ambiguous node alone, so each
votes on its own evidence and the grouping moves no take (a pooled vote took a film or none by how
many spellings had arrived: UK "Romeo and Juliet" relays, PopulationMonotonicitySpec). PL "André Rieu. Pada śnieg!" (2026-11-12): three
venues took the concert's record by its original title, Cinema City's 30 venues denied it, and every
bare spelling at ~60 other venues reached both; each was left a component of its own, and the
projection drew each as a web film of its own (20 for one concert). The sides themselves were two
thin readings of the record (2026-11-13): Cinema City's denial was the probability cut on its facts,
a country mismatch (billed Holandia, TMDB's US: -4.31) outweighing the year (+3.40); and Kino Muza
Myślenice's original title "André Rieu's Christmas Concert: Let It Snow" read as an overlap of the
record's "Andre Rieu's 2026 Christmas Concert Let It Snow". A concert's record crediting no director
(`Film.concertRecord`: TMDB fetched its credits and they name none, and it files it under Music or
its title calls it a concert) dates it by its uploader's or distributor's country, so a mismatch
against it is `concert-mismatch`, weighed half (-2.16) and read by every learned rule a mismatch is;
a stage relay's record names no concert and keeps the full weight. And an original title matches a
record whose title adds only the record's own year as a bare word. With both, no listing denies the
record and the 109 listings of the slice take it as one cluster (recording 43331601375; 6 web films
left, each a billing whose own title names no searchable work). Option A, an ambiguous node joining
the film's side past a cut-only denial, was measured and dropped
(`docs/identity-experiments/2026-11-13-thin-denial-joins-film.md`). Because the solver reads its
input only through sorts under a total order, the partition is a function of the set.

**Must-links that are not edges.** Today's bare-listing rule
(`ListingConstraints.keepsIncumbentHome`) exists only because the incremental pipeline has an
incumbent. In the resolver a bare listing is a node whose only edges are title must-links: it
joins its title's film when that film is unambiguous, and otherwise it stays alone.

**Rule discipline.** A new rule goes into `ListingConstraints` with its reason, and must come
with a block key (§5), or the family check fails. `ListingConstraintsRoutingSpec` fails any
production file that asks a `MixedFilmDetector` veto directly.

---

## 4. Listing identity

A **listing** is one row of one venue's scrape. Its key is `ListingKey`
(`common/src/main/scala/models/ListingKey.scala`, prerequisite a):

- `Native(venue, page, rawTitle)` when the venue publishes a page (`filmUrl`). The page alone is
  not unique: KinoPort, Kino Studio Opole and DK Łapy link a whole month's films to one programme
  page.
- `Published(venue, rawTitle, ownYear, sortedDirectors)` when it does not. The raw title alone is
  not unique: Cinema-Arthouse and Schauburg Karlsruhe each list "Sinn und Sinnlichkeit" twice
  (Ang Lee 1995 and Georgia Oakley 2026), and Club Manufaktur lists "Bad Apples" twice (2018 and
  2025).

`ListingKeyCorpusSpec` checks uniqueness per distinct listing over 15 corpora (185,439 listings,
all five full recorded corpora included when `KINOWO_IDENTITY_CORPUS_DIR` is set), and shows that
every naive key fails somewhere: venue + raw title, venue + page, the prototype's `ListingId`, and
the production slot key.

Consequences:

- A year in a `Published` key is the venue's own published year, never a derived one. When a
  page-less venue corrects its year or director, the listing gets a new key, and its film keeps
  its FilmId only through overlap with its other listings (§6). A page-bearing listing survives
  any such correction.
- Slots and screenings keyed by ListingKey make the Belle class structurally impossible.
- **The slot-key finding.** The proof counted production slot keys `(venue, sanitize(title))`
  holding listings of two resolver films: 13 in UK and 234 in US *(proof)* (Candyman
  1992/2021 at the Regals, Halloween 1978/2007 at the Prince Charles, Resident Evil 2002/2026 at
  Cannock). That count reads *raw* rows, and the slot key alone is indeed not unique. What
  decides whether two films share a slot is `ScrapeListing.prepare`'s same-title fold, and after
  338af3edf it keeps every one of those bracketed-year pairs on its own slot. Re-checked over
  all five full corpora (`ListingKeyCorpusSpec`, "the production slot fold"), exactly one pair
  was still folded: Marion Theatre Ocala's yearless "Planet of the Apes" (Schaffner) with
  "Planet of the Apes (2001)" (Burton), because one year among two is no year disagreement.
  The fold now also splits on the venue's own directors crediting no common person
  (`ListingConstraints.venueCreditsApart`; the landing's `ownCopy` reads the same rule), which
  is `ListingKey.Published`'s discriminator. On the five corpora every same-venue, same-title
  pair with disjoint directors also differs in year or runtime, so the rule splits no film.
  The fold's discriminator is therefore the listing key's, and a (film, slot key) pair holds
  one published film. Keying storage by `ListingKey` itself stays phase 2's job: it re-keys
  every stored slot, which is the migration phase 2 plans.
- The proof's shadow diff mapped each listing to a pipeline film through a `Map` keyed by that
  same non-unique slot key, so where two films share it the listing lands on whichever the map
  kept. Its UK category-2 "pipeline merged two films" cases (Halloween, Poltergeist, Belle, …)
  and the category-4 Belle / Sinn und Sinnlichkeit artifacts are that mapping, not evidence of
  a merge. The next shadow diff maps by `(film, ListingKey)`.
- `ScrapeListing.prepare` folds a venue's rows per sanitised title before anything sees them,
  which hides every collision. The evidence store must keep raw rows, and that fold moves into
  the projection's display merge.

---

## 5. Families: the block closure

A resolve is scoped to a **family**: the union-find closure of every listing's block keys. The
block keys are the sanitised title, the search form, the original title (both forms) and the
TMDB id once resolved. `services.identity.FamilyClosure` (prerequisite c) implements
`blockKeys`, `families` and `crossings`.

- The closure is **complete by construction**: every edge is drawn between nodes that share a
  block key, so a family-by-family resolve equals the global one. Checked on 10 corpora and 150
  generated ones *(proof)*.
- No title-derived key is complete. First-token families leak 293 / 45 / 7 / 2 must-links on
  PL / UK / DE / US *(proof)*. A programme banner puts the real title anywhere in the string, and
  a shared TMDB id joins any two strings.
- The closure is only complete *relative to the rules*. A rule whose endpoints share no block key
  (raw-title containment, which is the Faust bug) breaks it silently. `FamilyClosure.crossings`
  returns the crossing edges, and the resolver then **fails rather than scopes**: it throws
  `IdentityResolver.FamilyCrossing`.
- The cost is family size: the largest are 3,179 listings (US) and 657 (UK). But a family is one
  wide release's venues, and its node count is small.
- Routing a new listing to its family needs only its own keys, so an incremental resolve
  recomputes only the families it touches.

---

## 6. ID assignment

`IdAssigner` in the prototype works over every (previous cluster, next cluster) pair that shares
a listing. It sorts the pairs by `(previous id asc, overlap desc, next cluster's smallest
ListingKey asc)` and matches greedily. The result:

- **Merge**: the older (smaller) id survives, even when the newer side is 6× larger.
- **Split**: the id stays on the larger half. On an equal split it stays on the half holding the
  smallest ListingKey, a property of the data rather than of input order.
- **Fresh**: every unmatched cluster gets a new id, in order of its smallest ListingKey.
- A previous id that matches no cluster is **retired**. Its card is removed by the projection, as
  the prune does today.

FilmIds stay opaque. New ones come from a counter (smaller is older). Existing `FilmId`s,
including legacy `title|year` strings, are carried over by the migration (§8, phase 2). This is
the property the stable-FilmId work wanted and the incremental fold could not give: two replays
in different orders assign the same ids.

---

## 7. What is guaranteed, and what is not

**Guaranteed, by construction and by property tests:**

- *Determinism*: clusters, and therefore FilmIds, are a function of the listing set and the
  cached answers (P1). Neither arrival order, chunking, a restart nor a replay can change them.
- *Fixpoint*: re-resolving an unchanged set changes nothing (P2). The churn class is gone.
- *No cannot-linked pair in one film* (P3).
- *Data safety*: showtimes are keyed by ListingKey, so a resolution change moves a slot between
  FilmIds and never re-keys, rewrites or deletes it (P4). Only a venue withdrawing a listing
  removes its showtimes.

**Not guaranteed: correctness.** The resolver is *wrong but stable* where the evidence is thin.
From the shadow diff:

- *Under-merge* of decorated and programme-bannered spellings that have no must-link: the 18
  decorated "Lalka" spellings, "Casino Royale (20th Anniversary)" vs "Throwback: Casino Royale",
  "100 dni: Misja Zeus 2D PL", "Matilda (30th Anniversary)", and "Mockingjay – Part 2 (2026)"
  cannot-linked to the 2015 film by bracketed years. The pipeline joins these through containment
  and group-level resolution, which the resolver does not yet have (§7b).
- *Undecidable from the evidence*: a listing that publishes only a title naming two or more
  films. Examples are Kino 1410's "Opętanie | klasyka w 4k", Amok's bare "Samson i Dalila",
  "Throwback: The Hunger Games", Alamo's "IT (2017)" with no sibling bracketing a year, the bare
  "Resident Evil" / "Sense and Sensibility" / "The Omen", and every yearless, directorless listing
  of a remade title (Crash, Renoir, Mira, Kura, Digger). Every rule that places such a listing is
  guessing. The resolver makes the guess stable (P1/P2) and visible: the ambiguity rule leaves a
  truly two-sided node alone. A prior such as "at a first-run venue, a bare title is the current
  release" would be a policy, and is an open question.
- *Opera and event broadcasts*: a broadcast is a production — (house, season, work) — not a
  film. Where its title names a SEASON ("Met Opera 2026-27: Macbeth"), the resolver takes the film
  database's record of that season's production of the work (a `segment` title relation, accepted
  on the season alone when it is the one such record; two houses' records of one work in one
  season are left ambiguous) and cannot-links any film or listing of another season or dated
  outside the season's two years (`ListingConstraints.seasonsApart`), which also stops a
  conductor's or stage director's credit walking to another production. Broadcasts whose titles
  name no season (NT Live, concert and stage captures, live viewings) still fall to the general
  title and walk rules; the house is not read from a banner's words.

---

## 7a. What the shadow diff found

The proof booted the real pipeline (`PipelineReplay`: every venue arrives in sorted order,
staging advanced between venues, then the full settle and projection) over each recorded corpus
and the same recorded answers, and compared films with resolver clusters by listing set
*(proof)*:

| corpus | pipeline films | resolver clusters | identical | identical share | boot |
|---|---|---|---|---|---|
| PL | 1,141 | 1,288 | 1,011 | 88.6% | 532 s |
| UK | 1,539 | 1,590 | 1,468 | 95.4% | 949 s |
| DE | 1,694 | 1,695 | 1,684 | 99.4% | 589 s |
| ES | 236 | 236 | 236 | 100% | 107 s |
| US | – | 2,320 | – | – | stopped after 65 min at ~1,500 of 4,452 venues |

No listing lacked a pipeline slot in any corpus. The disagreements, by category:

| category | PL | UK | DE | who is right |
|---|---|---|---|---|
| 1. resolver splits a pipeline film: no must-link joins the parts | 90 | 37 | 2 | the **pipeline**, bar DE's Faust |
| 2. resolver splits on a cannot-link | 7 | 13 | 2 | mostly the resolver; UK's 13 are the slot-mapping artifact (§4) |
| 3. resolver leaves an ambiguous node alone | 1 | 5 | 0 | undecidable from the listing |
| 4. resolver merges pipeline films | 16 | 13 | 4 | mostly the **resolver** (Crash, Digger, Renoir); RBO/Met "Macbeth" is its error |
| 5. same members, different film (resolver unresolved) | 83 | 71 | 38 | the pipeline; fixture gaps (§9) and thinner per-listing evidence |

ES has 5 of category 5 and nothing else.

**Reading.** Where the two disagree on a *merge*, the resolver is right more often: it has no
path that merges on title shape against a resolved film's evidence. Where they disagree on a
*split*, the pipeline is right: the prototype has neither containment nor group-level
resolution, which are how the pipeline joins "100 dni: Misja Zeus 2D PL", "Throwback: Casino
Royale", "Coraline - Sensory Friendly Screening" and the 18 decorated "Lalka" spellings to their
films. §7b designs both back in.

**US is unfinished.** The resolver side of US is complete (99,774 listings, 2,320 clusters, P1–P4
held), but the pipeline boot scales with venues through `PipelineReplay`'s staging advance per
venue and was stopped. Only the hard-cluster US diff (29 of 31 pipeline films identical) exists.
See open question 8.

**Historical replay verdicts** *(proof, full corpora)*:

| case | verdict |
|---|---|
| A Star Is Born 1954/1976/2018 (US) | correct: three clusters |
| Faust 1990 vs 1926 (DE) | correct: no containment edge exists |
| It Ends with Us vs It Ends (US) | correct |
| Belle 2013/2021 (UK) | correct: two clusters, two listing keys |
| Avengers: Endgame rerelease (PL) | correct: joins 299534 with 143 venues |
| UK "(2026)" rereleases (Hope, Resident Evil, Moana, …) | mostly correct; "Mockingjay – Part 2 (2026)" ×63 is split off (wrong but stable) |
| Hunger Games siblings | correct per instalment, bar the Part 2 rerelease |
| Lalka / Überleben / Matilda / Samson churn | correct by construction (P2, 0 id changes) |
| Vue showtimes deleted on re-key (UK) | correct by construction (P4); not replayable on today's corpus |
| Happy Together (PL) | no wrong binding; the right film is not found either |
| Skarpetek instalments (PL) | order-stable, mostly correct |
| It 1990/2017 (US) | order-stable; Alamo's "IT (2017)" left alone by the too-coarse ambiguity rule |
| Met "Samson i Dalila" (PL) | wrong but stable: the Met decoration is the only evidence and no edge reads it |
| Così fan tutte (PL) | wrong but stable: the broadcast is fragmented (under-merge) |
| Lalka decorated spellings (PL) | wrong but stable: 18 spellings stay out (no containment) |
| Opętanie (PL) | undecidable: the title names two films and the listing publishes nothing else |

---

## 7b. Containment and group-level resolution, order-independent

Both are how the pipeline gets category 1 right, and both are today *incremental*: containment
reads the rows already landed, group resolution resolves the group the fold happened to build.
Each is added back as a deterministic function of the listing set.

**Containment as a tier-4 must-link, by segment.** A listing's title is split at programme
delimiters (`|`, `:`, ` - `, `–`, a bracket pair, "presented in", "sensory friendly") into
segments, each normalised to its search form. A containment edge joins A and B when A's whole
search form **equals one whole segment** of B's. The block key is each segment: B emits all its
segments, A emits its search form, so every edge joins two listings that share a block key and
the family closure stays complete (§5). Whole segments, not token n-grams, because the Faust and
It Ends failures are both *intra*-segment: "Zärtlich kreist die Faust" has no delimiter before
"Faust", "It Ends with Us" none before "with". The edge is guarded by `VenueDeniesFilm`,
`ListingDeniesFilm` and a new `BroadcastSeries` cannot-link (a Met / RBO / NT Live marker on one
side and not the other), and the ambiguity rule applies unchanged: "Throwback: The Hunger
Games" reaches two cannot-linked instalments and stays alone. Format suffixes ("2D PL") belong in
`FormatTags`, not here.

**Group-level resolution as a fixpoint over partitions.** The pipeline resolves a merged group's
pooled evidence: one venue's director or year resolves every venue's bare listing. The resolver
does it in rounds, each a function of the previous round's partition:

1. Round 0 is today's resolve: per-listing lookups, solve, partition P0.
2. Round k+1: for each cluster of Pk that holds an unresolved node, pool its members' evidence
   canonically (the modal own year, smallest on a tie; the union of directors, sorted; the
   runtimes that agree with the majority) and resolve the pooled evidence. The answer becomes an
   attribute of every member with no answer of its own, drawn as a tier-1 must-link to that
   TMDB id's component. A member's own answer always wins, and cannot-links still win over
   everything. A pooled answer no member's title names — reached only by walking a credited
   director's filmography — is taken only when no other eligible film fits the pooled facts as
   well or is rated as high by the calibration: the walk is a path to candidates, never the reason
   to pick one of a director's films over another the facts favour or cannot separate (measured on
   recording 36224654409: it drops "Trzy kolory: Niebieski" → Czerwony and two Waszyński 1937
   lectures → Dybuk, a tie with Znachor, and keeps every walked film the facts single out, e.g.
   "Vincent. Legenda oceanu", "Osobliwy świat Hieronymusa Boscha"). Requiring EVERY member's title
   to name the answer instead (C17, reverted) cost 110 right PL listings.
3. Stop when Pk+1 = Pk.

**A facts-free cluster follows its title family's clear majority** (`ClusterVoting.familyMajority`).
A cluster whose listings publish nothing but a title (no year in a field, bracket or season, no
runtime, director, country or original title of its own) has no evidence of its own to vote with:
its pooled vote is the database's ranking. When the siblings its round-A title must-links join it
to accepted two or more films on their own evidence, it takes the film most of the family's VENUES
hold (venues, as the calibration counts independent units; the cluster's own venues count as not
the majority's) when the one-sided 95% Wilson lower bound of that share (`RateBounds.lower95`)
clears the calibration's show-ratings cut — the probability it is then filed at. The bare US
"Sense and Sensibility" (836 venues on the 2026 film, 9 on Ang Lee's) and UK "Relaxed Screening:
Sense and Sensibility" had voted for the 1995 film on TMDB's ranking. A family too thin to outweigh
the cluster decides nothing and the cluster votes as before: abstaining there instead (measured)
cost 78 UK Cineworld venues' bare "The Omen", the 1976 film's re-release, beside 2 venues'
credited 1976 film and 4 venues' 2006 remake. Siblings whose titles name a season do not count: a
season names one house's production of the work, which a bare title does not (Kino Amok lists the
Met's broadcasts bare, so its "Manon" is not the RBO season's 16 Multikino venues hold).

**A sequel's title does not name the original** (`IdentityMeasures.namesFilm`). "The Texas
Chainsaw Massacre 2" carries the whole of the 1974 film's alternative title "The Texas Chainsaw
Massacre", which the title relation reads as `decorated`, a naming relation: every venue crediting
Tobe Hooper (who directed both) then backed the original in `venues.corroborating`, and the pooled
vote filed the sequel there, as the old pipeline did. A title names a film only when the numbers
the two titles carry (`numeralRelation`) do not say another instalment; the same relation is a
title measure (`numeral`) the calibration weighs. And no acceptance rule, alone or pooled, takes a
film whose title numbers the series otherwise than the listing's (`AcceptanceRuleTable.NumbersItsOwnInstalment`, the first veto, 2026-10-13; a
number only one side carries stays each rule's to weigh — TMDB files a two-part film's halves by
their subtitles, "De Gaulle: Liberté" for "… Part 2"): PL Cinema City's and
UK Odeon's "League of Legends Worlds 26 | Finals in Cinema" took TMDB's "League of Legends Worlds25 -
Finals in Cinema", its only search hit, by the pooled vote. A number run into the word before it
("Worlds25") is read as one; a house's season record numbers its season, never an instalment.

Order-independence: P0 is a function of the set (A2); a cluster's pooled evidence is a function
of its members, so round k+1's lookups and edges are a function of Pk; by induction every round
is a function of the set. Termination: a round only adds must-links, so partitions coarsen
monotonically and there are at most (nodes − 1) rounds, in practice one or two. A1 weakens from
"no lookup depends on another's answer" to "every lookup is a function of the set", which the
permutation checks still test, and the lazy-lookup mutant stays detectable. The recording pass
(§9) gains the pooled queries as a second round of `IdentityLookupSweep`.

Each must be proven the way the rest was: a hard cluster, and a mutation that the checks catch
(dropping the whole-segment rule merges Faust; pooling in arrival order fails P1).

**Identical titles share their candidates.** A node's candidates are what its own searches and
walks named; a title variant whose own search answers empty ("Vincent. Legenda oceanu" at a venue
publishing nothing else: TMDB titles the film "The Last Whale Singer") has no film to score, and
when the must-link ambiguity rule leaves it alone (A2: it is title-linked to two clusters kept
apart) the film its credited siblings found is never offered to it. Every node therefore also
reaches the candidates the nodes of its IDENTICAL title (`IdentityMeasures.key`: case, accents and
punctuation folded) reached by their own evidence. It is a path, never evidence: the node scores
the shared film on its own facts (no search rank, since its own search did not return it), and
still denies it when they rule it out. A set function: the nodes of one title are a subset of the
listing set.

**Learned venue decorations.** An undelimited decoration ("Girls Like Girls Unlimited Screening",
"(4DX Rewind) Shrek", "Lalka 2D PL", "André Rieu. Niech żyje Maastricht! w Helios na Scenie")
leaves no segment to search or to relate. `scripts.IdentityDecorationsLearn` (run by
`scripts/identity-calibrate.sh`, or alone with `--decorations-only`) LEARNS which token runs are
decorations: an edge run of listing titles whose remainder is another listing's whole title, for
at least two different remainders (a decorated spelling of one remainder counts once), and which
no recorded film record's title, original title or alternative title carries anywhere — "OPERA",
"Exhibition on Screen", "Throwback" and "The" are words TMDB titles use, so they stay the film's.
A run seen around ONE remainder ("Girls Like Girls Unlimited Screening", "Verity Early Access",
"Avengers: Doomsday RealD 3D Fan Event", "Cabin Fever 4K Director's Cut") recurs across venues
instead: at least two carry it, the remainder is a recorded record's title exactly, the decorated
title's own recorded searches found nothing (so the remainder is the only film it can name), and no
longer record title starts with the remainder and runs on into the run. Each guard is a failure the
corpus showed without it: "Fallen Angels by Noël Coward" and "Michael Mann's Manhunter: The Final
Cut" have searches that find the play's and Mann's records, "Friday the 13th (1980)" names the
record "Friday the 13th", not "Friday".
It writes `identity-decorations.json` with each decoration's side, film, venue and title counts and
example remainders; the resolver strips them ADDITIVELY (`TitleDecorations.strip`: the undecorated
spelling becomes one more title shape, so it is searched and read by the title relation to a FILM),
and never changes the listing's own title, so a programme's card stays its own (§ programme
prefixes). What relates two LISTINGS — families, the title must-links, the listing-listing measures
— reads only the venue's own delimiters (`Evidence.published`): a stripped "Horror Season 2026
Dracula" is searched as "Dracula", but is not title-linked to every venue's bare "Dracula" (measured:
linking by it lost the 82 listings' Terence Fisher own match and let a bare "Dracula (4K
Restoration)" take Besson's 2025 film). The venues listing the undecorated title still
CORROBORATE it (`IdentityMeasures.titleGroups`: `venues.corroborating` counts the undecorated
title's group beside the listing's own, in the resolver and the calibration alike): undecorated,
"Mistyczka 2D PL" is a bare "Mistyczka", and without them it would take the more popular namesake.
No word list: a new venue's decoration is learned by the next refit.

**Candidate decorations, measured.** What the learner cannot see — a programme banner around films no other
listing bills ("Binti Edukacja Młode Horyzonty"), a run a record title also carries ("lektor", "dubbing") — the
detector `integration.IdentityDecorationCandidates` proposes from two signals, `TitleDecorationsLearner.candidates`
(an edge run recurring around ≥ 2–3 inner titles, the inner titles need not be billed elsewhere) and
`TitleDecorationsLearner.aligned` (a run one venue adds to a film another venue bills plain, within the model's own
clusters), then MEASURES them on the recorded full corpora: every country resolved with the candidates beside the
learned decorations, each moved listing put down to the candidates its title carries and judged by the ratchet's
`labels.tsv` (a double programme taking a film counts wrong), a candidate with a wrong take or a moved match dropped,
rounds until none is. Only a candidate with a right take and nothing wrong or moved, scoring at least the fitted
`identity-decoration-score.json` cut (a logistic regression over the candidates' corpus features, refit by
`scripts.IdentityDecorationScoreFit` from the measured `training.tsv`; cut where no held-out bad candidate passes),
is merged into `identity-decorations.json` (`--write`). First run (2026-10-05, 433 candidates): one right take — the
Met's "… | metropolitan opera: live in hd 2026/27" suffix, a stage relay — against 28 wrong takes ("Dismember the
Alamo" → "The Alamo", "Klasyka SFR vol.2" → "Kill Bill 2") and 27 moved matches; the shipped cut admits nothing yet.

**Decorations as title rules, weekly.** `scripts.DecorationDiscovery` (run by `decoration-discovery.yml` every
Tuesday) mines the same `TitleDecorationsLearner.candidates` from the unmatched clusters' fixture alone — the listings no
take covers, as their search titles read — drops any run a known film title (the capture's TMDB records and search
hits) starts with as a prefix or ends with as a suffix, and proposes each survivor as a SEARCH STRIP
(`ExtraTitleRules.discovered`, query-only). Each is measured alone: the clusters its new search titles touch resolved
again with it and without it, the agreement replayed over both, TMDB's missing answers asked live. Kept: a right take
by `labels.tsv`, none wrong, no take switched to another film — a lost take is reported, not refused. The kept rules
reach ONE PR with the evidence table (the one bot allowed to open a PR). First dry run (2026-10-06, 22 proposals after
nested runs fold into their longest): nothing kept — 21 change no take, "53 Międzynarodowy Festiwal Pianistów
Jazzowych" takes two wrong films.

**Titles venues publish for a record.** TMDB titles some records in one language only: André Rieu's
2026 Maastricht concert is "André Rieu's 2026 Summer Concert: Viva Maastricht!" in the PL locale
too, so every "Andre Rieu. Niech żyje Maastricht!" relates to it by a few shared words (`overlap`,
5%), Cinema City's — crediting the production company and the Netherlands — denied it on its own
facts, and the bare listings, title-linked to both clusters, followed neither. Multikino's detail
page publishes the English title as the original: a venue's pairing of its title with an original
that names ONE record exactly is that record's title in the venue's language
(`IdentityMeasures.venueTitles`), read as one of its alternative titles by the resolver and the
calibration alike. Only when unanimous (venues giving one title two originals — "La invitación" as
"The Invitation" and "The Invite" — name two films by it), only when the original names exactly one
of the candidates (a PL "Niebo nad Normandią", originally "Pressure", names one of nine
"Pressure"s: the facts pick it, the other eight gain nothing), and only when the title does not
name the record already ("Coraline (2009)" is a dated spelling, not a translation).

Measured together (recording 36224654409, production-faithful house root, against
`m-head2-house`): PL +62 listings on the old pipeline's film (≈43 by identical-title sharing:
"Vincent. Legenda oceanu" ×29, "Vivaldi i ja" ×15; ≈19 by decorations: "100 dni: Misja Zeus 2D PL",
"Mistyczka 2D PL", "Róża |DKF", "… Edukacja Młode Horyzonty", …) plus 3 "Vivaldi i ja" programme
spellings moved onto Primavera off nothing or Stabat Mater; UK +34 ("(4DX Rewind) Shrek"); DE, ES
and US unchanged; no new wrong match, no right match lost, 0 cannot-link violations. Not reached: a
decoration seen around one film only ("Girls Like Girls Unlimited Screening", "Verity Early
Access") is not learned, and the PL André Rieu spellings still relate to the English-titled record
only by `overlap`.

---

## 8. Migration plan

Each phase is independently shippable and revertible. No phase deletes old code before the
following phase has held its acceptance for a week.

### Phase 0: prerequisites (done on `identity-prereqs`)

(a) `ListingKey` and its corpus proof. (b) `ListingConstraints`, the one constraint model, with
every veto routed through it. (c) `FamilyClosure` and its runtime check. (d) The recording pass
for the resolver's query set (§9).

### Phase 1: shadow mode

- Move the prototype (`IdentityModel`, `IdentityResolver`, `ConstraintSolver`, `IdAssigner`) from
  test code into `worker/src/main/scala/services/identity`. The prototype's `Listing` becomes
  `ListingKey` plus the raw row. Its `Evidence` becomes `IdentityLookupSweep.Evidence`, lifted to
  main. Its edges are drawn from `ListingConstraints`.
- A `ShadowIdentityReaper` runs `resolve` per family, on its own schedule (§17), over the live
  corpus and the lookup caches. It issues **no** new lookups in prod (a gap is an "unknown"
  node), writes nothing but its shadow collections, and exports gauges. *Built — see §17*: the
  collections are `identity_shadow_decisions` and `identity_shadow_diff`, and the gauges follow the
  worker's naming (`kinowo_worker_identity_shadow_films{country,relation}`,
  `kinowo_worker_identity_family_crossings{country}`, `kinowo_worker_identity_resolve_seconds{country}`).
- CI: every convergence leg also runs the resolver on its corpus and writes the shadow diff as an
  artifact. `IdentityResolverCorpusIntegrationSpec` moves to itAll.

### Phase 2: stable IDs and data migration

- Evidence store: a `listings` collection keyed by `ListingKey`, written by the scrape path
  *beside* the current landing (dual write), and backfilled from `cinema_scrapes`.
- ID seeding: run `IdAssigner` with the **current** films as the previous assignment. Each
  current film is the set of its listings, mapped through its slots. So every resolver cluster
  inherits the FilmId it overlaps most, and every surviving film keeps its URL, card id, ratings
  and share card. The table of films that map to no cluster, or to two, is the migration's
  review list.
- `movie_slots` / `screenings` gain a `listingKey` field, backfilled. Nothing reads it yet.
- Landed (as programme phase 4): the dual write, the backfill tool and the measured ID-seeding
  review. The evidence store was phase 1's observation store (§9a, removed 2026-09-30); a venue's
  listings now come from `cinema_scrapes` (shadow) or `identity_listings` (cut over). See §16.

### Phase 3: cutover, per country

- Behind a per-country switch that is chosen at the composition root, not tested in business
  code, `AppLoader` wires an `IdentityProjection` in place of `ScrapeLanding` + staging + settle.
  The scrape path writes listings. The resolver runs per touched family, and the projection
  writes films and slots keyed `(FilmId, ListingKey)`.
- The order is ES → DE → UK → US → PL, smallest and cleanest shadow diff first. PL goes last
  because it has the most decorated spellings and is where under-merge costs most.
- *Built and cut over everywhere — see §18.*

### Phase 4: delete the old stages

After a country has held phase-3 acceptance for a week, delete from that country's wiring
everything listed in §2.1. The code itself goes once the last country has cut over.

---

## 9. Recording the resolver's queries (prerequisite d)

The resolver resolves each listing's own evidence. The pipeline resolves merged groups, so the
recorded trees lack the resolver's query shapes. `tools.IdentityLookupSweep` (worker fixtures)
issues exactly the resolver's query set, with a memo-free `MovieService`:

- each raw listing, in its total order;
- the venue's detail page, once per `(venue, page)`;
- `resolveStagingRecord` of each distinct evidence, on a slot of one fixed catalogue venue.

`CountryConvergenceBehaviour` runs the sweep after the boot, before the boot-complete marker, when
`KINOWO_IDENTITY_LOOKUPS=true`:

- In a **recording** leg, every miss is fetched live and written into `enrichment-<cc>`, which
  the leg then publishes and pins as the hermetic pair.
- In a **hermetic** leg asked for it, a miss fails the leg by name, which makes the flag the coverage check.

Dispatch it (it records live, so it is not run from a laptop):

```
gh workflow run "Record scrape fixtures" --ref main -f identity-lookups=true
```

The flag is on by default for a dispatch and always on for the nightly cron. The hermetic verdict
legs do not run it (§9a). Once one run with it has pinned its
pair, the phase-1 gate (`IdentityQueryCoverageIntegrationSpec`, §9a) should report 0 gaps on all
five countries.

---

## 9a. Phase 1 (programme): observations

> **Removed 2026-09-30.** The raw observation store (`obs_lookups`, `obs_listings`), its capture
> (`KINOWO_OBSERVATION_CAPTURE`), the observed lookups, the backfill from it and its purge tool are
> gone. The identity model's TMDB and IMDb answers live only in its normalized TMDB store (`TmdbStore`,
> filled through `identityLookupFetch`); venue detail pages are read from `venue_pages`, where
> every page read is written (`VenuePageReader`, `VenuePageIndex`), re-asked when a read is announced (`VenueDetailRead`); a
> cut-over model answers from the store first and asks TMDB live only for what it lacks
> (`StoredFirstLookups`). What follows is the record of what phase 1 was.

The programme's phase 1 (the brief's numbering; §8's "Phase 1: shadow mode" is the resolver's
own shadow run, which reads what this phase stores) turns the evidence into data.

### What is stored

`services.observations` (worker). Two kinds of observation, both immutable and timestamped:

| kind | key | content | collection |
|---|---|---|---|
| listing | `ListingKey` (§4) | the listing as the venue published it, WITHOUT showtimes | `obs_listings` |
| lookup | `LookupQuery`: method, credential-masked URL, POST-body fingerprint | the answer: a body, bytes, or a failure with its status | `obs_lookups` |

- `LookupQuery` is the same key the recorded trees' verdict cache and `RecordedResponses` use
  (`CachingEnrichmentFetch.keyOf` now delegates to it, and the cache's `CachedResponse` IS
  `LookupAnswer`), so an observation, a fixture and a remembered verdict of one request are one
  key.
- A venue's per-film detail is a lookup keyed `DETAIL <page> <venue>`, holding the parsed
  `FilmDetail` (some venues assemble a detail from several requests).
- Showtimes are not evidence of which film a listing is and change daily: they stay in
  `cinema_scrapes`, and phase 4 keys them by `ListingKey`.

`ObservationStore` owns every rule, above a storage seam with a Mongo and an in-memory backend
(`ObservationStoreBehaviour` runs the same cases over both):

- a new observation is written only when the content differs from the key's current one; the
  same answer seen again restamps `lastSeenAt`. Content is never rewritten.
- A transient failure (timeout, 5xx, 429) never supersedes a definitive answer — a failed read
  is not data. It is kept when nothing better is known, so the question is on record.

### Capture

One decorator per seam, generic over everything that passes it — no per-source or per-venue
code: `ObservingHttpFetch` on `identityLookupFetch` (the enrich-phase chain under the TMDB client, the
one external client the resolver's `TmdbIdentityLookups` asks), `ObservingDetailEnricher` on every `DetailEnricher`, and
`ObservingScrapeArchive` on the runner's archive. Each returns or rethrows exactly what it wraps,
and a store failure never fails the observed call.

Scoped by WIRING, not by host: every rating, metadata and id-crosswalk client (Metacritic, Rotten
Tomatoes, IMDb, Filmweb, OMDb, Letterboxd, Wikidata, Cinemeta) draws from the unobserved
`enrichmentFetch`. Rating pages are per-film enrichment (§2) and were ~80% of the bytes the (probe: the recorded capture trees' size per source (du -sh target/identity-live-gaps and the recording's trees), base: not yet measured)
unscoped capture wrote (kinowo_de, first hour: Metacritic 44 KB and RT 25 KB per page, against
TMDB's 3 KB). `tools.PurgeNonIdentityObservations` (dry run unless `--apply`) removes what the unscoped capture
filed.

`KINOWO_OBSERVATION_CAPTURE=true` turns it on (a staged-migration switch at the composition root,
off by default). `ObservationCaptureEndToEndSpec` boots the recorded corpus with capture on and
requires `expected-schedules.txt` and the read-model snapshot to come out exactly as with it off;
a capture that changes one exception type fails it.

### Retention

One rule for every observation, with one number derived from the pipeline, not chosen:

- `LongestReaskPeriod` = the longest of the freshness windows (`Freshness.ttlFor`) and the
  rating cadence's ceiling (`RatingCadence.MaxInterval`): 4 days today.
- `Window` = 2 × that = 8 days, so one missed cycle (a deploy, an open breaker) never expires a
  live key.
- The current observation of a key expires a window after it was last OBSERVED or last READ.
  A read renews: the shadow resolver re-reads each live family's lookups every tick, so a TMDB
  answer the pipeline never re-asks (the resolution memo is permanent) stays as long as a live
  listing needs it, and ages out a window after the last listing that needed it left.
- A superseded observation expires a window after its replacement, so every change can be
  compared with what it replaced for a full re-ask cycle.
- The store stamps `expireAt`; Mongo's TTL index (`expireAfterSeconds = 0`, reconciled by
  `MongoTtlIndex`) deletes. The window lives in the data, so changing the rule never rebuilds
  the index. No job, no manual step. Reads filter by the same stamp, so TTL lag is invisible.

Volume, estimated from the recorded trees, which are one full lookup set per country: 0.3–2.5 GB (probe: du -sh of the recorded trees per country and gzip -c of the same, base: not yet measured)
uncompressed, about 4.5× smaller gzipped (ES: 320 MB, 5,410 responses → 71 MB). So the current
lookups are roughly 70–550 MB per country, plus superseded versions for one window. Capture
should be turned on one worker at a time, ES first, watching `obs_lookups`' storage size.

### The gate

`IdentityQueryCoverage` measures, per corpus, how much of the resolver's query set the recorded
answers serve. The query set is `IdentityLookupSweep`'s, a function of the listing set alone:
every listing's own detail page, and the TMDB resolve of every distinct evidence.

- A logical lookup is answerable when every HTTP request it made was served; a remembered 404
  counts.
- The gate is met at 100% of lookups on every corpus.
- `IdentityQueryCoverageIntegrationSpec` (itAll) runs it on the five hard-cluster corpora
  always, and on the five full corpora when `KINOWO_IDENTITY_FULL` names them. `KINOWO_IDENTITY_GATE=strict`
  fails on any gap.

On 2026-09-26, against recorder run 36153174348's trees:

| corpus | lookups answerable | requests served | gaps |
|---|---|---|---|
| hc-pl | 174 / 183 (95.1%) | 280 / 289 | 9, all TMDB searches |
| hc-uk, hc-de, hc-us, hc-es | 100% | 100% | 0 |
| full-pl | 6,031 / 6,242 (96.6%) | 8,188 / 8,388 | 200: TMDB 185, kinonh.pl 13, kinopodbaranami.pl 2 |
| full-uk | 6,781 / 6,793 (99.8%) | 8,518 / 8,535 | 17, all TMDB |
| full-de | 1,695 / 1,697 (99.9%) | 9,915 / 9,917 | 2: TMDB person searches (Bryan Coyne, SABU) |
| full-us | 2,507 / 2,524 (99.3%) | 11,839 / 11,857 | 18, all TMDB |
| full-es | 237 / 237 (100%) | 1,451 / 1,451 | 0: gate met |

Every gap is a query the resolver makes and the pipeline never did. PL, DE and US match the
proof's counts. UK does not: the proof counted 123 Cineworld box-office detail requests as gaps,
but they are held. The recording answered them 403 (the API refuses a CI runner), and the recorded
chain files that verdict under the request's BYTES key. The proof's chain had no recorder layer,
so it never read them. Being held is not the same as being evidence: a remembered failed read
replays deterministically and still says nothing about the film. The gate prints those
separately ("served by a remembered failed read"). UK's 123 can only be closed by recording
Cineworld from an IP it serves. No recording from a runner can close them.

### Keeping it met, automatically

- `Record scrape fixtures` runs the sweep in every recording leg: always on the nightly cron,
  and by default on a dispatch. A recording files each gap's answer into the tree it pins.
  `IdentityQueryCoverageIntegrationSpec` checks, with `KINOWO_IDENTITY_RECORD_CHECK=<cc>` over a
  scratch copy of a tree, that the recording leg's own chain asks the service for every gap and
  for nothing already recorded, and that the gate is then met. On a clone of PL's tree it asked
  the 200 gaps plus 3 follow-ons (two TMDB person credits and one search, reachable only once a
  gap is answered), and the gate then read 6,242 / 6,242.
- The hermetic verdict legs do not run the sweep (since 2026-10-06). Until then a recording that
  ran it left a `.identity-lookups-v3` marker naming every lookup it asked, and a hermetic leg
  replaying a marked tree re-asked them, to prove the tree still answered them; nothing reads a
  marker any more, and recordings no longer write one (2026-10-08). No verdict of the leg rests on a lookup its boot and replays never ask, and every request
  they DO make is still refused by name when the tree lacks it. So the replay bought nothing the
  lane claims, for 60-90 s of every row. The gate is kept by the recordings, which run the sweep.
- The hard-cluster responses are recorded from the trees (`scripts/hard-clusters.sh record`),
  and that record mode now asks the sweep's queries as well. Once a tree recorded with the sweep
  is pinned, one re-record closes hc-pl's 9.
- The resolver's round-2 pooled queries (§7b) join the gate by joining `IdentityLookupSweep`.

---

## 10. Acceptance criteria

### Phase 0

- `ListingKeyCorpusSpec` is green on all 15 corpora, and red with any naive key; its slot-fold check is green.
- `ListingConstraintsRoutingSpec` is green. The veto specs (`DeniedCandidateSpec`,
  `DecorationVetoSpec`, `ContainmentDeniedByVenueSpec`, `StagingFoldSpec`,
  `BareListingOneHomeSpec`), `testUnit`, `itAll` (including `HardClusterConvergenceIntegrationSpec`)
  and the sample legs are unchanged.
- `FamilyClosureSpec` is green, including the Faust crossing.
- One recording run with `identity-lookups=true` is pinned, and the proof replays with 0 gaps.

### Phase 1 (shadow), per country, over 7 consecutive days

- P1/P2/P3 hold on every live resolve. Any crossing edge fails the resolve and pages. The shadow
  diff is identical run to run on an unchanged corpus.
- The shadow diff against production maps listings to films by `(film, ListingKey)`, never by
  slot key (§4), and is measured per category rather than as one share, because the categories
  have opposite owners (§7a):
  - **identical ≥ 97% of films in every country**, once §7b's edges land. Measured without them
    (by films): ES 100%, DE 99.4%, UK 95.4%, PL 88.6%.
  - **category 1, resolver under-merges: ≤ 1% of films**, and 0 of the named cases (the Lalka
    spellings, Casino Royale, 100 dni, Coraline, Digger). Today PL 90 (7.9%), UK 37 (2.4%), DE 2.
  - **categories 2 and 4, merge disagreements**: every case reviewed and on the `known-issues`
    list with a verdict. No threshold, since the resolver is usually the right side.
  - **category 3, ambiguous**: every case on the list as *undecidable*.
  - **category 5, resolver unresolved where the pipeline resolved: ≤ 1% of listings**, with 0
    caused by fixture gaps. Today PL 83, UK 71, DE 38, ES 5 films, mostly gaps.
  - **US** enters phase 1 only once its diff exists at all (open question 8), with the same
    thresholds.
- Each §7b edge is proven by a hard cluster and a mutation, and every one keeps "Zärtlich kreist
  die Faust" and "It Ends with Us" apart.

### The known-issues list is the acceptance test

- The proof's historical-replay table becomes `expected-identity-<cc>.txt`, one line per case
  with its verdict: *correct*, *wrong but stable (accepted)*, or *undecidable*.
- It is checked like `expected-hard-clusters-*.txt`: a case may move from wrong to correct and
  never back.
- The three open merges from the 2026-09-16 audit, and the `ServedCorpusInvariants.wrongMerges`
  output, are entries on it.
- A resolver change that flips any line fails CI until the file is regenerated and reviewed.

### Phase 2 (migration)

- Every current FilmId maps to exactly one cluster or is on the reviewed list. No surviving film
  changes URL.
- For every listing, the slot and screenings rows found by `listingKey` equal those found by the
  current slot key (0 differences), except the known Belle-class collisions, which gain a slot.

### Phase 3 (cutover), per country

- The convergence legs (full and sample) and the hard clusters are green on the new wiring,
  including the order-independence and next-day legs.
- The churn counters are zero: `kinowo_worker_rekeys_total` and
  `kinowo_worker_merges_total{reason!="imdb-identity"}` both at 0 over 7 days. (Both counters went
  with the old pipeline's merge and re-key paths in 43e8ed84c; the projection's churn is
  `kinowo_worker_identity_regroupings_total`.)
- Read-model drift gauges hold at baseline. `ReadModelServingDiffers` does not fire.
- Film count per country is within ±2% of the pre-cutover count, and served showtimes within
  ±0.5%.

### Phase 4

- The deleted-code list in §2.1 is gone. `testUnit`, `itAll` and every convergence leg are green.

---

## 11. Rollout and rollback in production

- **Per country**: the switch is per country and chosen in `AppLoader`. Workers are per country
  already (`worker-pl`, …), so a cutover is a config change and a worker restart. Worker downtime
  is acceptable.
- **The read model is the safety net.** The web tier reads `web_movies` / `web_screenings`
  only. In phases 1 and 2 nothing the resolver computes reaches them. In phase 3 the first
  projection is diffed against the live read model before it is written: if more than 2% of
  cards or 0.5% of showtimes would disappear, the worker refuses and stays on the old wiring.
  This is the same guard as the scrape breadth guard.
- **Rollback in phase 3** is to flip the country back. The old path's collections (`movies`,
  staging) keep being written in dual-write for the first week, and their FilmIds are the ones the
  resolver inherited, so switching back neither re-keys nor loses a card. After the week, rollback
  means reseeding the old path from the projection. That is a documented runbook step, not an
  automatic one.
- **Rollback in phase 4** is a revert of the deletion commit. Deletion happens only after a
  week's green.
- The first cutover goes to a single worker pod, and web is never restarted for it.

---

## 12. Open questions

1. **Containment and group-level evidence.** §7b proposes both. Open: the delimiter list, and
   the family-size cost of segment block keys, which needs measuring on PL before it ships.
2. **The ambiguity rule is too coarse** where a bracketed year matches one side (Alamo's
   "IT (2017)"). Should an ambiguous node be allowed to join the side its own stated year agrees
   with?
3. **Policy for the undecidable.** Should there be a "current release at a first-run venue"
   prior for bare titles of remade films? That would resolve the Resident Evil and Sense and
   Sensibility class, but it is a guess made explicit.
4. **Broadcast identity.** Met / RBO / NT Live productions share titles with films and with each
   other. Should a broadcast be its own entity type, keyed by the series plus the production?
5. **Lookup TTLs.** Should a cached TMDB no-match expire like today's resolution memo, and if it
   does, how is the resulting change in `resolve(E)` reported so that it does not look like churn?
6. **`SequelMarker` false positives.** It reads "Auta (re-release) – 20. rocznica" as an
   instalment. Fix the rule, or demote it from cannot-link to a tier penalty?
7. **Family-size ceiling.** The US wide releases reach 3,179 listings. The resolve is O(nodes)
   per family, but a pathological bridge could join two blockbusters. Should there be a size alarm
   on the families `FamilyClosure.families` joins?
8. **The US shadow diff** — *answered in §15: booted the convergence-leg way (`bootCorpus`), US takes 342–583 s.* Originally: the diff was missing; ES has landed (236 of 236 identical). The replay boot
   (`PipelineReplay`, one staging advance per venue) did not finish US's 4,452 venues in 65
   minutes. Options: advance staging per *batch* of venues, or diff against the pipeline output
   the US convergence leg already produces rather than booting a second time. Until one lands,
   US rests on its hard cluster alone and cannot pass phase 1.

---

## 13. Curation: pins, confidence-gated ratings, the admin view

Program phase 3 (the program brief numbers its phases 1 observations, 2 shadow resolver,
3 curation, 4 stable ids, 5 cutover, 6 deletion; §8 above predates that numbering). Everything
here is data or pure code, and nothing reaches what production serves: the rating gate is off at
the composition root and the shadow source is empty until the resolver's shadow run lands.

Design constraints: minimum human involvement and no hardcoding. Pins are a rarely used escape
hatch, not a workflow; no pin is seeded in production; the rating threshold is derived from data;
there is no per-title, per-venue or per-franchise rule anywhere.

### 13.1 Pins

`services.identity.Pin` (common): a claim over a set of `ListingKey`s, with author, reason and
time. Three claims:

| claim | meaning | what the resolver gets |
|---|---|---|
| `IsFilm(tmdbId)` | these listings are this film | the film overrides each listing's own lookup answer; the listings are must-linked to each other and to every other listing pinned to that film |
| `SameFilm` | these listings are one film | must-links between them |
| `NeverFilm(tmdbId)` | these listings are never this film | that answer is dropped from their lookups; a cannot-link to every listing whose film it is |

A pin's id is its content (SHA-256 of the claim over the sorted listing set), so re-asserting it
is refused rather than duplicated, and the id is the same everywhere.

**Into the constraint model.** `ListingConstraints.pinned(pins)` returns `PinConstraints`, the
adapter the resolver consumes:

- `filmOf(key)` / `deniedFilms(key)` (was `resolvedFilm(key, looked)`: the pinned film, else the listing's own answer unless denied);
- `blockKeys(key)`: a `pin:<group>` key per pinned group plus `id:<tmdbId>` for pinned and denied
  films, added to `FamilyClosure.blockKeys`. Every pin edge therefore joins two listings of one
  family, and the closure stays complete (§5);
- `mustLinks`: each pinned group as a star from its smallest key, reason `MustLink.Pinned`, to
  be solved as the strongest tier (tier 0);
- `cannotLinks(keys, filmOf)`: `CannotLink.PinnedNotFilm` edges, given the resolver's per-listing
  films;
- `admits(edge)`: pins beat derived rules. A derived cannot-link inside a pinned group is
  dropped, and so is a derived must-link between two differently pinned films or onto a denied
  film.

All of it is a function of the pin set (`PinConstraintsSpec` checks order independence).

**Consistency.** `PinConstraints` names a pin set's contradictions (a group pinned to two films,
or to a film one of its listings is pinned never to be). Stores: `MongoPinStore` (collection
`identity_pins`) and `InMemoryPinStore`. The admin page that wrote pins, and `Pins`, the rules it
wrote them through, were retired 2026-10-27: nothing in the code writes a pin now.

`KnownCasePins` (common test sources only) holds realistic pins for the undecidable and
wrong-but-stable cases of §7 (Opętanie "klasyka w 4k", the Met's Samson broadcast, the
Mockingjay – Part 2 (2026) rerelease, the decorated Lalka spellings). It is a test fixture for the
constraint shape and is never written to production.

### 13.2 Confidence-gated ratings

A film whose identity decision is below a threshold is served with no ratings, no IMDb link, the
search page of each other rating site, and the unrated sort key (`RatingGate.withheld`), rather
than ratings that may belong to another film. Title, showtimes and everything the venues
published are untouched.

- **Its own, pinned artefact.** The gate reads `identity-weights-gate.json`
  (`IdentityCalibration.ratingGate`), a copy of the artefact it was measured and switched on with
  (DE, ES). No refit writes it: the resolver's refits (§14) move weights that also moved the gate —
  the r4 refit would have raised DE's false hides from 0 to 9. It changes only by a deliberate copy
  after `scripts.IdentityGateImpact --weights <candidate>` measures the candidate per country, with
  `RatingGateArtefactSpec`'s pin (version and SHA-256) updated in the same commit.
- **Scored from the row's own evidence.** `EvidenceRatingGate(IdentityCalibration.ratingGate)`
  reads each stored row through `StoredIdentityConfidence`: the TMDB slot is the film, each venue
  slot (with its detail-page facts) a listing, measured by the calibration's own
  `IdentityMeasures.listingFilm` — title, original title, year, director, runtime, country, and
  `venues.corroborating` over the row's venues sharing the title key — and the film's standing in
  each listing title's own yearless TMDB search (`search.rank`, `rivals`), which the resolution
  records on the TMDB slot (`SourceData.titleSearches`, `PinnedGateMeasures.titleSearch`, in TMDB's
  own result order as the calibration measured it; `backfill-title-searches.js` fills rows resolved
  before). A title with no stored search leaves both out; popularity is never used. The search
  standing can lend a listing confidence, never withdraw it (the larger of the probability with and
  without it — the resolver's own rule for vetoes, `factsProbability`, §14.6). The film's
  confidence is its best-evidenced listing's `IdentityCalibration.probability`; below the
  artefact's `showRatings` threshold (fitted, §14) the card is withheld. `tmdbBasis` is never read — most rows predate it. A row with no TMDB slot
  or no venue slot has nothing to measure and keeps its card. So a title-only match stays a match,
  and keeps its ratings exactly when some venue's facts back it: Kino 1410's "Samson i dalila |
  metropolitan opera: live in hd 2026/27" (no year, director or runtime, against DeMille's 1949
  film) is withheld; a Back to the Future III whose venues state 1990, 118 min and Zemeckis is
  shown; an exact title with no other fact scores ≈0.18 and is withheld unless its own search
  returned it first with no same-titled rival (then ≈0.5, shown), as a namesake would otherwise
  have the same evidence (`StoredIdentityConfidenceSpec`).
- **Why the search standing, measured** (`scripts.IdentitySearchEvidence`, removed 2026-10-15; labelled units replayed
  through run 36224654409's recorded searches, the listing stripped to its title): rank 1 with no
  rival under an exact title is 2,697 corroborated units against 1 contradicted; the same under a
  banner segment 387 against 18. Shown on a bare title: 61.7% of corroborated units and 2.1% of
  contradicted with rank and rivals, 9.4% and 0% without. Stable where §14.6 said the pooled
  weights are not: k = 3 labels 69.6%, labels not using other venues 69.0%, held-out 63.4%
  (contradicted held-out 1 of 12). Popularity adds nothing (60.5%). With full listing evidence the
  lend-never-withdraw rule shows 99.7% of corroborated units (99.5% without the search) and the
  same 1 of 47 contradicted.
- **Why not the shadow decisions.** The first cut gated on the shadow resolver's persisted
  decisions, with a threshold `ConfidenceCalibration` fitted from its labelled diff. Those
  decisions were not persisted then (`ShadowDecisions.none`), so a switched-on gate withheld nothing.
  `ConfidenceCalibration` now only draws the admin view's low-confidence line (§13.3).
- **Measure before switching.** `scripts.IdentityGateImpact` replays a read-only export of
  production rows through the same gate (with `--trees`, measuring rows that store no search from
  the recorded answers — the backfill's plan) and reports per country what it would hide, judged
  against the labelled set. 2026-09-26, listed rated films, hidden (false / true by label,
  unlabelled), then a hand spot-check of the unlabelled hides (right / wrong / unsure):
  PL 64/709 (0/1/63; 17/10/3 of 30), UK 21/1375 (0/2/19; 11/5/3 of 19), DE 8/1545 (0/1/7; 4/3/0),
  US 40/2136 (0/1/39; 19/3/8 of 30), ES 2/209 (0/0/2; 1/1/0). Without the search standing:
  PL 199, UK 33, DE 9, US 86, ES 2. Estimated false hides: PL ≈5% of rated films, US ≈1.2–1.7%, (probe: scripts/identity-ratchet-report (hidden listings per country without the search standing), base: not yet measured)
  UK ≈0.9–1.0%, DE 0.3%, ES 0.5% — PL and US stay above today's 0.97% wrong rate. What remains
  hidden and right: PL series banners whose segment keeps the bracketed year ("Akademia Kina
  Polskiego: Psy (1992)" measures `contains` and is searched with the year inside, so TMDB returns
  nothing); US repertory titles with same-titled rivals (Free Willy, Frailty), where the labels put
  the top hit right about 91% of the time — hiding them is what the 0.97% target asks; re-release
  years ("25 Aniversario", "20 Jähriges Jubiläum") measured as a year 20+ off. Rows with a tmdbId
  but no stored TMDB slot (PL 15, UK 26, DE 52) are not scored.
- **Wiring, off.** `ReadModelProjector(ratingGate = …)` applies the gate to every card it
  projects. The gate's `version` is part of the metadata-reuse key, so a new gate re-projects
  instead of reusing cards gated under the old one. `ReadModelContentAudit` projects through the
  same gate, so a withheld card is not reported as drift. The worker's `ReadModelWiring` passes
  `EvidenceRatingGate` for the countries in `ReadModelWiring.RatingGateCountries` (Germany,
  Spain) and `RatingGate.off` for the rest, unless `KINOWO_IDENTITY_RATING_GATE=true`
  (`ProcessConfiguration.identityRatingGate`, a typed `IdentityRatingGateEnabled`) forces it on
  for that worker's country. The variable cannot turn a listed country's gate off: rolling one
  back is a change to that set. This is a staged-migration switch (allowed here per
  the program brief), to be removed at cutover.
- **Open.** Posters, synopsis and credits also come from the matched film and are equally
  suspect below the threshold. The gate covers ratings and rating links only, as specified.
  Whether to extend it is a question for the cutover phase.

### 13.3 The admin view

> **Retired 2026-10-27.** `/admin/identity` (with its traces page and the pin POSTs) is gone; pins
> are still read by the worker from `identity_pins`, but nothing writes them (`Pins` and the trace
> reads, `IdentityTraceReads`, went with it). What follows is history.

`/admin/identity` (web, `IdentityAdminController`): `AdminAction`-gated like `/admin/config`. Its
two pin POSTs are declared `Auth.Admin` / `CrossSiteFilter` in `RouteProtectionMatrixSpec`. It is
a read-only diagnostic of the latest shadow decisions:

- **Contradicted**: decisions with constraint pressure (`Decision.contradictions`: a must-link a
  cannot-link refused, an ambiguous node left alone);
- **Below the rating threshold**: the decisions below the cut `ConfidenceCalibration` fits from the labelled shadow diff;
- each with the resolver's own `explanation`, plus the current calibration.

Pins can be created (tick listings, or paste listing JSON) and removed there, for emergencies.
There is no queue and nothing expects routine review. The page is covered by
`IdentityAdminControllerSpec` and by `IdentityAdminPageSpec`, which drives the real page script in
Chrome: it pins the ticked listing, removes the pin, and shows a refusal.

### 13.4 Reconciliation with the other phases

- `Decision` and `ShadowDecisions` (common, `services.identity`) are minimal stand-ins. The
  resolver branch owns `Decision`: when it lands, its type replaces or extends this trait (fields
  used: `listings`, `tmdbId`, `confidence`, `explanation`, `contradictions`), and a
  `ShadowDecisions` reading its shadow report replaces `ShadowDecisions.none` in the web
  `AdminWiring` (the worker's rating gate scores stored evidence instead, §13.2).
- The resolver must read pins through `ListingConstraints.pinned` (§13.1): add `blockKeys` to the
  family keys, solve `mustLinks` as tier 0, apply `admits` to its derived edges, and resolve each
  listing through `PinConstraints.filmOf`.
  *Done on `identity-resolver` (§15):* `ResolverDecision` implements `Decision`, and
  `IdentityResolver.resolve(…, pins = ListingConstraints.pinned(pins))` does all four (a pinned
  listing's decision has basis `Pinned` and confidence 1).
  *Done since (§17):* the shadow run persists each run's decisions (`ShadowRunStore`), the web
  `AdminWiring` reads them back through `ShadowDecisions`, and `ShadowDecisions.none` is gone.

---

## 14. Calibration

Status: 2026-09-26, branch `identity-calibration`. Every weight, bin edge, probability map,
threshold and cannot-link rule the resolver scores with is DATA, fitted from existing films by a
reproducible script. Nothing in it is hand-tuned; §14.7 lists the constants that remain.

### 14.1 What ships

| artefact | what |
|---|---|
| `identity/src/main/resources/identity-weights.json` | the RESOLVER's artefact (`IdentityCalibration.resolver`), the only one a refit writes: per scope (`listing-film`, `listing-listing`): a prior and one log-likelihood-ratio weight per signal value (numeric signals in data-derived bins), an isotonic calibration map, the show-ratings and cannot-link thresholds with their held-out errors; plus the learned cannot-link rules with their measured false-veto rates; plus provenance |
| `identity/src/main/resources/identity-decorations.json` | the venue decorations the resolver's title shapes strip (`TitleDecorations.resolver`, §7b), learned from the corpora and the recorded film records, each with its provenance (side, films, venues, titles, example remainders); written by the refit before the weights, whose measured title shapes read it |
| `identity/src/main/resources/identity-weights-gate.json` | the live rating gate's PINNED artefact (`IdentityCalibration.ratingGate`, §13.2) — never written by a refit |
| `test/resources/fixtures/identity/identity-labels.json.gz` | the labelled set (142,503 listings: corroborated or contradicted, with split and family) and the held-out listing pairs; the resolver's benchmark reads only `split == "test"` |
| `services.identity.measures.IdentityMeasures` | the measurements (pure, primitives in): title relation, original-title relation, signed year delta, director relation, runtime delta, country, search rank, popularity, rivals, corroborating venues; listing-listing adds venue and chain id. Both the calibration and the resolver call it, so the fitted weights and the scored values are one definition |
| `identity/src/main/resources/identity-film-cuts.tsv` | hand-kept cuts of a film billed at their own runtime (`FilmCuts`): `tmdbId`, `imdbId`, cut label, minutes, source URL. TMDB keeps one record per film at its theatrical runtime (RotK 201, none for the 263-minute extended edition; Apocalypse Now 147, none for the Final Cut 183 or Redux 202), and no source states every cut's runtime machine-readably (IMDb GraphQL `runtimes` labels some by disc edition but misses Blade Runner's cuts and forbids commercial use; Wikidata P2047/P518 is uneven), so `runtime.delta` and the agreement's listing-runtime vote read the film runtime NEAREST the listing's, theatrical or a listed cut's. Add a row per cut a source states (IMDb's /technical runtimes, Wikidata P2047, Wikipedia), keyed by the IMDb id the record carries; a row moves the rules version |
| `services.identity.IdentityCalibration` | loads the artefact and evaluates it: `logOdds`, `probability`, `explain`, `showsRatings`, `forbidsLink`, `cannotLink` (a generic evaluator of the rules as data) |
| `scripts/identity-calibrate.sh` → `worker/Test/runMain scripts.IdentityCalibrate` | regenerates all of the above, the report below, and the healing lists |
| `scripts/identity-refit` (or `scripts/identity-calibrate.sh --refit`, measure only) → `scripts.IdentityRefit` | the weekly rule refit (§14.10, `identity-refit.yml`): re-tunes the cuts, the learned cannot-links' bounds and the listing-film weights of `identity-weights.json` on the unmatched-cluster ratchet, gated, one PR per run |
| `IdentityCalibrationSpec` | the artefact loads, is internally sound, and puts the historical cases on the right side |

Regenerate (≈ 7–20 min, 12 GB heap):

```
CORPORA=<dir of cinema-scrapes-<cc>.json.gz> FIXTURES=<dir of enrichment-<cc>/> PROD=<snapshot dir> \
  scripts/identity-calibrate.sh [--extract-prod]
```

`--extract-prod` first re-reads production (read-only `find()` over `movies` and `movie_slots` of
every country database, `scripts/identity-calibrate/extract-prod.js`, through the local prod tunnel).
The numbers below used recorder run 36153174348 (five full corpora and their enrichment trees),
the hard-cluster corpora and responses, and a production snapshot of 2026-09-26.

### 14.2 Labels: production is a proposal, never ground truth

A listing's production tmdbId becomes a **positive** only when the listing's own evidence
corroborates it on at least k = 2 of:

- the venue's year within ±1 of TMDB's;
- a director TMDB credits (same person, name order ignored);
- the venue's original title naming the film;
- two or more OTHER venues listing the same title whose own year or director back the film and
  deny it on nothing (same title only: a production film that already merged two remakes would
  otherwise vouch for its own mistake);

and nothing denies it (a year off by 2+, a director nobody in the credits, an original title
sharing no word, or a runtime whose own likelihood ratio says "different film" at 19:1 or more).
Two or more denials mark the filing **contradicted**: listed for healing, never used. Everything
else is unlabelled and unused. **Negatives** are the other films the listing's own title search
returned (hard negatives: remakes, namesakes, sequels), plus films the recorded answers know under
one of the listing's title shapes, for listings whose positive is corroborated.

The IMDb cross-link is **not** a corroborator: production's imdbId equals TMDB's own external id
for 99.9% of films (5,973 of 5,978 checked), so it is derived, not independent. The 5 that differ
are in the cross-check list.

**No circularity.** A signal's table is fitted on labels that do not use that signal (leave one
corroborator out): the year table is fitted on films corroborated by director, original title and
venues only. That is naive Bayes' own assumption (signals independent given the film). A
cannot-link rule's false-veto rate is measured on labels that use none of its signals, with one
remaining corroborator enough (weaker labels can only overstate false vetoes). Historical cases
are test labels only; the script never reads them.

**Units.** A wide release lists one film thousands of times with the same evidence. Counts, bin
tests, calibration, false-veto bounds and the wrong rate all count distinct **units** (family and
candidate film), not listings.

**Splits.** A family (listings joined by title key or by production film) goes wholly to one
split by `murmur3(smallest ListingKey) mod 10`: 0–4 train (weights, bins, rules), 5–6 calibration
(isotonic map, thresholds), 7–9 held out (every number reported).

### 14.3 Model

Naive Bayes: `logOdds = prior + Σ LLR(signal value)`, with Jeffreys smoothing. A numeric signal's
bins start at every observed integer and merge adjacent bins while a G-test (5%) cannot tell their
ratios apart. Missing evidence is its own value per side (`missing:listing`, `missing:film`); four
missing values are forced to 0 because they mark how the recorded data was SAMPLED, not the film
(credits, runtime and country of candidates whose details were never fetched; a positive absent
from the title search), and the artefact says so beside each. So are the `numeral` measure's two
"nothing to compare" values (`none`: neither title numbers itself; `unrelated`: no reading of the
listing names the film's series), which the title relation already weighs. The summed log-odds go through an
isotonic map fitted on the calibration split.

A categorical signal whose categories carry more or less of the other side is fitted under that
ORDER (`IdentityMeasures.EvidenceOrder`): the title relation's `decorated` (the film's whole title
along one edge of the listing's) ≥ `overlap` (some shared words) ≥ `none`. Adjacent categories that
violate it are pooled and weighed from their summed counts (pool-adjacent-violators: the maximum-
likelihood ratios under the order); the report still shows each category's own counts. The
unconstrained round-2 fit had put `contains` (−4.31) below `overlap` (−3.48) and `none` (−4.08), so a
same-director film with an unrelated title outscored the film a decorated listing names ("Ken
Russell's The Devils" → *Tommy*, "Trainspotting. 30 rocznica" → *T2*). `fragment` (the listing's
title along one edge of the film's: "It" beside "It Ends with Us") and the naming categories stay
outside the order: a fragment is the opposite evidence, so the data alone places it.

A numeric signal with a direction of its own is fitted under it (`IdentityMeasures.NumericDirection`):
`venues.corroborating` rising, `search.rank` falling, and the listing-film `runtime.delta` PEAKED. That
`runtime.delta` is signed — the venue's minutes less the closest of the film's runtimes (any translation's,
or a cut `FilmCuts` names) — so its table rises up to 0 and falls past it, each side fitted on its own counts:
a venue billing more minutes (an interval, an introduction, a short before the feature) is weighed apart from
one billing fewer (another cut, another film). The rules read its SIZE: the hand-written ones through
`IdentityMeasures.runtimeGap`, the learned listing-film cannot-links through the derived rule measure `runtime.gap`
(`IdentityMeasures.ruleMeasure`, the one definition the calibration's rule search and the resolver's
`Condition.holds` both read). A signed search certified one-sided bounds on whichever side a thin conjunction's
same-film units happened to fall (`director in {different} AND runtime.delta >= 6`, which vetoed the 2026 "Fallen
Angels" recording), so the search reads the size; and a gap bound never sits within `Agreement.RuntimeSlack` (5
minutes), where the agreement counts the runtime AS the film's (`runtime.gap >= 1 AND year.distance >= 2` had vetoed
re-releases running a minute off: 2046, "Entfesselte Begierde"). The listing-listing `runtime.delta` stays a
distance. Until 2026-10-08 the
measure was computed as a distance though declared peaked, so the shipped table had bins only at ≥ 0 and its
first bin had no lower bound: a negative value would have read as the strongest same-film weight.
`scripts/identity-calibrate.sh --refit-signal runtime.delta` (`IdentityCalibrate.refitSignal`) refits that one
table and the listing-film cannot-links reading it in place, from the corpora, the recorded trees and a
production snapshot (`CORPORA`, `FIXTURES`, `PROD`), leaving every other table, rule, the isotonic map and
the cut as they are; the artefact's provenance names the refit (`refit:runtime.delta`). The pinned rating
gate's artefact (`identity-weights-gate.json`) reads its own frozen, unsigned measure (`PinnedGateMeasures`)
and is not refitted.

### 14.4 Thresholds, from data

- **Today's wrong rate**: 60 contradicted of 6,217 decisive production filings per unit =
  **0.97%** (1,471 of 142,503 listings; the opera relays dominate by listing count).
- **Show ratings**: p ≥ **0.3575**, the lowest cut whose wrong share on the calibration split has
  a one-sided 95% upper bound within today's 0.97%. Held out: 49 wrong of 4,361 shown units
  (1.12%, within noise of the target), recall 99.9%, 1 of 18 contradicted production filings still
  shown; per decision (the top candidate per family and film) 1 wrong of 4,313. Stricter cuts are
  tabulated below (p ≥ 0.9: 4 wrong of 4,276 shown, 0.09%).
- **Cannot-link by score** (certified: below every same-film unit of the calibration split):
  listing-film p < 0.0848 (held out 0 false vetoes, 95.5% of different-film units vetoed);
  listing-listing p < 0.0184 (held out 0.05%, 62.7% vetoed).
- **Cannot-link rules**: a conjunction of one or two signal conditions becomes a cannot-link only
  if it fired on **no** same-film unit of the fitting splits and fires significantly more on
  different films. Every shape searched is a hypothesis, so each is bounded at a
  Bonferroni-corrected confidence; the resulting certified bound (≈ 0.19–0.22%) is the tightest
  the ~4,300 independent same-film units can prove. Everything that does not pass stays an
  ordinary negative weight. 12 listing-film and 14 listing-listing rules pass; held-out false
  vetoes 0–0.17% each.

### 14.4a Evidence classes: what the sum undersells, measured whole

A bare title's naive-Bayes sum pays for every fact the venue did not publish, for a low popularity
and for having no other venue beside it, so a title TMDB knows as exactly one film scores 7–35%.
`scripts.IdentityEvidenceClasses` (run by `IdentityCalibrate` after it writes the artefact, or
alone) measures such evidence AS A CLASS on the labels and writes it to `evidenceClasses`. Its one
shape is the **exact top hit** (`IdentityMeasures.exactTopHits`): the one film the listing's whole
title names exactly that its own title search returned first, in TMDB's order, split along the
artefact's own `rivals` bins. Each labelled unit is replayed stripped to its title through the
recorded searches; a top hit that is not the labelled film (also when the labelled film was not
returned at all, the Samson shape) or is a contradicted filing counts as wrong. A class ships only
when its fitting-split wrong share has a Bonferroni-corrected one-sided 95% upper bound within the
wrong rate ratings are shown at; its probability is one minus that bound. On recorder run
36224654409's searches:

| rivals | fitting right / wrong | held-out right / wrong | ships |
|---|---|---|---|
| 0 | 1,880 / 4 | 807 / 4 | p = 0.9941 |
| 1–2 | 564 / 50 | 235 / 14 | no (8% wrong) |
| 3+ | 403 / 52 | 157 / 32 | no (11–17% wrong) |

The resolver credits a listing's exact top hit with its class's probability (never less than its
own) when nothing the listing published weighs against the film and no rival's own facts fit it
better. Rank and rivals lend confidence there; they never withdraw it.

### 14.5 Today's vetoes, re-measured

| veto | false vetoes (same film) | true vetoes | verdict |
|---|---|---|---|
| VenueDeniesFilm / DeniedCandidate (year > 5 AND director apart) | 4 of 6,159 units (all DE) | 6.1% | not certified; within today's wrong rate → a negative weight, or the learned `director in {different} AND year.distance >= 32` |
| ListingDeniesFilm / DecorationVeto (director apart AND runtime > 2 or year > 5) | **44 of 6,159 (0.71%)**, PL 5/725, DE 19/1,629 | 7.5% | the loosest of today's vetoes: blocks true matches at 0.7%; the runtime > 2 arm is what over-fires (venues print runtimes with trailers or cuts). Replace with its certified cousins (`director different AND runtime >= 41`-class rules, or leave to the score) |
| OriginalTitleNamesAnotherFilm | 1 of 4,396 | 13.1% | nearly certified; the learned `originalTitle disjoint AND year.distance >= 2` covers it |
| Faust fold refusal (containment + venue denial) | 0 of 6,159 | 2.7% | **certified** |
| CinemasDescribeDifferentFilms | 1 of 4,187 | 47.5% | nearly certified |
| VenueCreditsApart | 2 of 5,849 | 16.6% | not certified alone; `director in {different} AND venue in {same}` and `runtime.delta >= 1 AND venue in {same}` are |
| Bare-listing home (must-link) | 459,916 of 460,191 exact-title pairs with a bare side are one film (99.94%) | – | supported as a strong positive, not a must-link: 0.06% are different films |

Conditions none of today's vetoes cover, all certified: a title sharing no word with the film
beside a year off by 2+ (`title in {none,overlap} AND year.distance >= 3`: 33% of different-film
units; today's vetoes catch about 11% of those pairs); a year 49+ years off on its own; two listings with
different chain film ids and differing runtimes or titles; two listings at the SAME venue whose
runtime or year differs at all (`runtime.delta >= 1 AND venue in {same}`: 26% held out, 0 false).

### 14.6 What the data says is useless or misleading

- **IMDb cross-link**: not independent (§14.2); dropped.
- **Pooled and search signals** (`venues.corroborating`, `rivals`, `search.rank`, `popularity`)
  are label-selection sensitive: with a stricter bar (k = 3) several of their bins change sign,
  within a single country too, while the evidence signals do not (title, director, original title
  and country keep every sign; see the sensitivity table). Their weights are real on the k = 2
  labels but should not be trusted beyond them; the resolver should cap their influence or refit
  them on its own shadow decisions.
- **Director "different"** is weaker than today's rules assume across a listing and a film
  (LLR −3.4: venues print the writer), but strong between two listings (−5.2).
- **Runtime** is the single strongest listing-film signal (Δ ≤ 1 min: +5.7) and **year agreement**
  (±1: +3.1), then **same director** (+5.3); an **exact title** is worth only +1.3, because the hard
  negatives share it.
- **Sensitivity** (k = 3 against k = 2): listing-film correlation 0.80 (41 of 51 weights keep their
  sign), listing-listing 0.93. The movement is concentrated in the pooled/search signals and in
  sparse year/runtime bins; the k = 3 set is 51% DE/ES (against 20% at k = 2), so part of it is composition. The evidence
  signals are stable, the pooled ones are not: labels are sound for the former and
  selection-biased for the latter.

### 14.7 Remaining constants, with a general replacement each

| constant | where | why it is there | general replacement |
|---|---|---|---|
| corroboration bar k = 2, year ±1 | label definition | the user-specified bar; k = 3 reported as sensitivity | iterate: relabel with the fitted model's own posterior (EM / Fellegi–Sunter) |
| runtime denial at LR ≤ 1:19 | label definition | the 95% convention as a likelihood ratio | same as above |
| G-test 5%, Wilson 95%, Bonferroni 5% | bins, bounds, rules | statistical conventions, not domain constants | none needed |
| Jeffreys α = 0.5 | smoothing | standard non-informative prior | none needed |
| name words ≥ 3 letters (shared name), original-title words ≥ 4 | `IdentityMeasures` | what counts as a shared word | learn a word-weight table (IDF over the corpus) |
| delimiter set of banner segments | `SearchTitles.candidates` | reused, not new | learn segments from co-occurring spellings (undelimited edge runs are learned already: `TitleDecorations`, §7b) |
| a decoration recurs around ≥ 2 films | `TitleDecorationsLearner.MinFilms` | the smallest count that says "recurs", not a tuned number | none needed |
| a decoration seen around one film recurs at ≥ 2 venues | `TitleDecorationsLearner.MinVenues` | the smallest count that says "recurs" across venues, not a tuned number | none needed |
| ≤ 20 listing pairs per member in blocks over 41 | pair sampling | cost | none needed: sampling does not bias a unit-counted estimate (probe: scripts/identity-measure --base <main> --head <change> (a sampled block's takes), base: not yet measured) |
| 4 neutral missing values | fitting | sampling artefacts of the recorded trees | fetch every candidate's details in the recording pass (§9), then fit them |
| title order `decorated ≥ overlap ≥ none` | `IdentityMeasures.EvidenceOrder` | more of the film's title named is never weaker evidence; an order, never a weight | derive the order from the relations' own containment (a category whose matches imply another's ranks above it) |

### 14.8 Findings for healing (production, read-only)

- `contradicted-prod-resolutions.tsv` (scratchpad): 1,471 listings on 59 films production files on a
  film their own evidence denies. The largest: the Met's and a German MET relay of *Macbeth* on
  NT Live's / a 2025 *Macbeth*, the RBO's *Carmen* on Millepied's 2023 film, *Candyman (1992)* and
  *(2021)* on each other, *Psycho (1998)*, *Halloween (2018/2007)*, *Ghostbusters (2016)* on the
  originals, *Avengers: Koniec gry* on Falk's 1992 *Koniec gry*, *Zärtlich kreist die Faust* on
  Murnau's *Faust*, *Sense and Sensibility (1995)* on the 2026 film.
- `prod-cross-check-mismatches.tsv`: 5 imdbIds that are not TMDB's and 54 rating pages whose slug
  year disagrees with the film (e.g. *Bogaci i martwi* 2026 → Metacritic `sacrifice-2021`).
- Not caught by the contradiction rule but visible in the held-out errors: production files
  *Lalka (ale to horror)* (2025, 82 min) under *Lalka* (2026, 162 min).

### 14.9 The generated report

The script writes this section's numbers to `calibration-report.md` (plus `.json` with the
reliability data and `held-out-errors.tsv`); the copy below is the run the artefact came from.

#### Label counts

| country | listings | filed on a production tmdbId | with TMDB details | corroborated (k=2) | corroborated (k=3) | contradicted | unlabelled |
|---|---|---|---|---|---|---|---|
| pl | 11811 | 11056 | 10862 | 6382 | 2605 | 9 | 5420 |
| uk | 33456 | 28488 | 28064 | 18436 | 5272 | 13 | 15007 |
| de | 23540 | 23077 | 22755 | 22390 | 21890 | 175 | 975 |
| us | 105126 | 97226 | 96954 | 88719 | 17866 | 273 | 16134 |
| es | 5312 | 5229 | 5186 | 5123 | 4889 | 2 | 187 |
| all | 179245 | 165076 | 163821 | 141032 | 52520 | 1471 | 36742 |

Today's measured wrong rate: 60 contradicted of 6217 decisive production filings, counted per family and film = 0.97% (per listing: 1471 of 142503).

#### Listing ↔ film signal tables

**title** (fitted on 4216 same / 3235 different pairs, labels without `-`)

| value | same | different | log-LR |
|---|---|---|---|
| original | 306 | 10 | +3.11 |
| alternative | 420 | 33 | +2.27 |
| exact | 3100 | 630 | +1.33 |
| segment | 329 | 264 | -0.04 |
| overlap | 37 | 932 | -3.48 |
| none | 5 | 248 | -4.08 |
| contains | 19 | 1118 | -4.31 |

**originalTitle** (fitted on 5352 same / 4488 different pairs, labels without `originalTitle`)

| value | same | different | log-LR |
|---|---|---|---|
| match | 3082 | 551 | +1.54 |
| disjoint | 32 | 607 | -3.10 |
| overlap | 62 | 1634 | -3.44 |
| missing:listing | 2176 | 1696 | +0.07 |

**year.delta** (fitted on 4860 same / 4306 different pairs, labels without `year`)

| value | same | different | log-LR |
|---|---|---|---|
| ≤ -8 | 0 | 866 | -7.58 |
| -8 … -3 | 2 | 141 | -4.16 |
| -3 … -2 | 19 | 35 | -0.72 |
| -2 … -1 | 294 | 58 | +1.50 |
| -1 … 1 | 3073 | 128 | +3.05 |
| 1 … 2 | 19 | 51 | -1.09 |
| 2 … 8 | 2 | 319 | -4.97 |
| ≥ 8 | 0 | 1114 | -7.83 |
| missing:film | 3 | 154 | -3.91 |
| missing:listing | 1448 | 1440 | -0.12 |

**director** (fitted on 3283 same / 2994 different pairs, labels without `director`)

| value | same | different | log-LR |
|---|---|---|---|
| same_person | 3079 | 14 | +5.27 |
| shared_name | 63 | 2 | +3.14 |
| incomparable | 1 | 2 | -0.60 |
| different | 7 | 204 | -3.40 |
| missing:film | 18 | 2429 | +0.00 (neutral) |
| missing:listing | 115 | 343 | -1.18 |

**runtime.delta** (fitted on 5045 same / 3398 different pairs, labels without `runtime`)

| value | same | different | log-LR |
|---|---|---|---|
| ≤ 1 | 2863 | 6 | +5.69 |
| 1 … 2 | 906 | 15 | +3.67 |
| 2 … 7 | 747 | 62 | +2.09 |
| 7 … 12 | 125 | 37 | +0.81 |
| 12 … 36 | 98 | 145 | -0.78 |
| 36 … 37 | 0 | 10 | -3.44 |
| 37 … 51 | 18 | 32 | -0.96 |
| 51 … 56 | 0 | 16 | -3.89 |
| 56 … 64 | 6 | 14 | -1.20 |
| 64 … 75 | 0 | 8 | -3.23 |
| 75 … 78 | 1 | 0 | +0.70 |
| ≥ 78 | 0 | 33 | -4.60 |
| missing:film | 40 | 2433 | +0.00 (neutral) |
| missing:listing | 241 | 587 | -1.28 |

**country** (fitted on 5737 same / 4465 different pairs, labels without `-`)

| value | same | different | log-LR |
|---|---|---|---|
| match | 3047 | 156 | +2.72 |
| mismatch | 20 | 76 | -1.57 |
| missing:film | 10 | 2391 | +0.00 (neutral) |
| missing:listing | 2604 | 1808 | +0.11 |
| missing:unmapped | 56 | 34 | +0.24 |

**search.rank** (fitted on 3240 same / 2730 different pairs, labels without `-`)

| value | same | different | log-LR |
|---|---|---|---|
| ≤ 2 | 327 | 66 | +1.42 |
| 2 … 3 | 28 | 194 | -2.09 |
| 3 … 9 | 14 | 938 | -4.34 |
| ≥ 9 | 4 | 1410 | -5.92 |
| missing:not-returned | 2867 | 122 | +0.00 (neutral) |

**popularity.log2** (fitted on 3115 same / 2720 different pairs, labels without `-`)

| value | same | different | log-LR |
|---|---|---|---|
| ≤ -3 | 7 | 2 | +0.96 |
| -3 … -2 | 9 | 130 | -2.76 |
| -2 … -1 | 108 | 653 | -1.93 |
| -1 … 1 | 471 | 941 | -0.83 |
| 1 … 2 | 666 | 486 | +0.18 |
| 2 … 4 | 1310 | 332 | +1.24 |
| 4 … 7 | 517 | 175 | +0.95 |
| ≥ 7 | 27 | 1 | +2.77 |

**rivals** (fitted on 3229 same / 3405 different pairs, labels without `-`)

| value | same | different | log-LR |
|---|---|---|---|
| ≤ 1 | 2992 | 531 | +1.78 |
| 1 … 3 | 157 | 1297 | -2.06 |
| ≥ 3 | 80 | 1577 | -2.92 |

**venues.corroborating** (fitted on 3904 same / 2811 different pairs, labels without `venues`)

| value | same | different | log-LR |
|---|---|---|---|
| ≤ 1 | 919 | 2587 | -1.36 |
| 1 … 2 | 857 | 170 | +1.29 |
| 2 … 3 | 1072 | 14 | +3.98 |
| 3 … 16 | 743 | 20 | +3.26 |
| 16 … 24 | 69 | 8 | +1.77 |
| 24 … 34 | 30 | 0 | +3.78 |
| 34 … 35 | 2 | 2 | -0.33 |
| 35 … 46 | 47 | 0 | +4.23 |
| 46 … 48 | 1 | 2 | -0.84 |
| 48 … 186 | 76 | 1 | +3.60 |
| 186 … 212 | 12 | 3 | +0.95 |
| 212 … 618 | 51 | 0 | +4.31 |
| 618 … 631 | 1 | 1 | -0.33 |
| 631 … 1222 | 14 | 0 | +3.04 |
| 1222 … 1406 | 1 | 3 | -1.17 |
| ≥ 1406 | 9 | 0 | +2.62 |

#### Listing ↔ listing signal tables

**title** (fitted on 3601 same / 249 different pairs, labels without `-`)

| value | same | different | log-LR |
|---|---|---|---|
| exact | 2809 | 31 | +1.83 |
| segment | 748 | 36 | +0.36 |
| none | 4 | 1 | -1.56 |
| contains | 26 | 16 | -2.19 |
| overlap | 14 | 165 | -5.10 |

**originalTitle** (fitted on 5158 same / 188 different pairs, labels without `originalTitle`)

| value | same | different | log-LR |
|---|---|---|---|
| match | 2548 | 22 | +1.43 |
| disjoint | 251 | 25 | -1.01 |
| overlap | 63 | 44 | -2.94 |
| missing:film | 158 | 13 | -0.84 |
| missing:listing | 2138 | 84 | -0.07 |

**year.delta** (fitted on 4486 same / 251 different pairs, labels without `year`)

| value | same | different | log-LR |
|---|---|---|---|
| ≤ 1 | 2627 | 14 | +2.33 |
| 1 … 2 | 292 | 9 | +0.56 |
| 2 … 3 | 16 | 5 | -1.77 |
| 3 … 9 | 3 | 25 | -4.86 |
| ≥ 9 | 0 | 61 | -7.68 |
| missing:film | 110 | 36 | -1.76 |
| missing:listing | 1438 | 101 | -0.22 |

**director** (fitted on 2998 same / 211 different pairs, labels without `director`)

| value | same | different | log-LR |
|---|---|---|---|
| same_person | 2759 | 12 | +2.76 |
| shared_name | 63 | 0 | +2.20 |
| incomparable | 19 | 0 | +1.02 |
| different | 7 | 94 | -5.17 |
| missing:film | 44 | 33 | +0.00 (neutral) |
| missing:listing | 106 | 72 | -2.26 |

**runtime.delta** (fitted on 4759 same / 337 different pairs, labels without `runtime`)

| value | same | different | log-LR |
|---|---|---|---|
| ≤ 1 | 2590 | 8 | +3.09 |
| 1 … 2 | 810 | 10 | +1.72 |
| 2 … 7 | 778 | 49 | +0.13 |
| 7 … 12 | 124 | 35 | -1.37 |
| 12 … 19 | 59 | 54 | -2.54 |
| 19 … 21 | 25 | 3 | -0.64 |
| 21 … 25 | 17 | 17 | -2.63 |
| 25 … 29 | 1 | 20 | -5.24 |
| 29 … 52 | 32 | 46 | -2.99 |
| 52 … 56 | 0 | 18 | -6.24 |
| 56 … 66 | 8 | 11 | -2.93 |
| ≥ 66 | 1 | 35 | -5.79 |
| missing:film | 121 | 12 | +0.00 (neutral) |
| missing:listing | 193 | 19 | -0.33 |

**venue** (fitted on 2929 same / 285 different pairs, labels without `-`)

| value | same | different | log-LR |
|---|---|---|---|
| different | 2925 | 198 | +0.36 |
| same | 4 | 87 | -5.29 |

**chainId** (fitted on 4037 same / 260 different pairs, labels without `-`)

| value | same | different | log-LR |
|---|---|---|---|
| same | 1116 | 0 | +4.97 |
| different | 2 | 62 | -5.96 |
| missing:no-shared-namespace | 2919 | 198 | -0.05 |

#### Calibration, listing ↔ film (held-out split: 7608 units, 4492 same)

AUC 0.9999, Brier 0.0041, log-loss 0.0206.

| predicted bin | units | mean predicted | observed same |
|---|---|---|---|
| 0.0–0.1 | 3021 | 0.018 | 0.000 |
| 0.1–0.2 | 18 | 0.148 | 0.056 |
| 0.2–0.3 | 21 | 0.245 | 0.143 |
| 0.3–0.4 | 14 | 0.337 | 0.000 |
| 0.4–0.5 | 4 | 0.450 | 0.250 |
| 0.5–0.6 | 34 | 0.531 | 0.147 |
| 0.6–0.7 | 9 | 0.664 | 0.556 |
| 0.7–0.8 | 6 | 0.752 | 0.833 |
| 0.8–0.9 | 30 | 0.870 | 0.800 |
| 0.9–1.0 | 4451 | 0.996 | 0.999 |

| threshold | precision | recall | wrong among accepted |
|---|---|---|---|
| 0.50 | 0.9903 | 0.9987 | 44 of 4530 |
| 0.80 | 0.9978 | 0.9953 | 10 of 4481 |
| 0.90 | 0.9991 | 0.9900 | 4 of 4451 |
| 0.95 | 0.9998 | 0.9722 | 1 of 4368 |
| 0.98 | 1.0000 | 0.9570 | 0 of 4299 |
| 0.99 | 1.0000 | 0.9132 | 0 of 4102 |

#### Calibration, listing ↔ listing (held-out split: 5348 units, 4959 same)

AUC 0.9995, Brier 0.0037, log-loss 0.0164.

| predicted bin | units | mean predicted | observed same |
|---|---|---|---|
| 0.0–0.1 | 348 | 0.014 | 0.011 |
| 0.1–0.2 | 19 | 0.154 | 0.158 |
| 0.2–0.3 | 16 | 0.253 | 0.063 |
| 0.3–0.4 | 6 | 0.331 | 0.833 |
| 0.4–0.5 | 7 | 0.437 | 0.571 |
| 0.5–0.6 | 9 | 0.554 | 0.333 |
| 0.6–0.7 | 5 | 0.658 | 0.800 |
| 0.7–0.8 | 8 | 0.727 | 1.000 |
| 0.8–0.9 | 48 | 0.882 | 0.979 |
| 0.9–1.0 | 4882 | 0.996 | 1.000 |

| threshold | precision | recall | wrong among accepted |
|---|---|---|---|
| 0.50 | 0.9980 | 0.9966 | 10 of 4952 |
| 0.80 | 0.9994 | 0.9935 | 3 of 4930 |
| 0.90 | 0.9996 | 0.9841 | 2 of 4882 |
| 0.95 | 1.0000 | 0.9706 | 0 of 4813 |
| 0.98 | 1.0000 | 0.9478 | 0 of 4700 |
| 0.99 | 1.0000 | 0.9383 | 0 of 4653 |

#### Show-ratings threshold

Target: among pairs whose ratings would be shown, the wrong share must not exceed today's measured wrong rate, 0.97%.
Derived on the calibration split: p ≥ 0.3575. Held out: 49 wrong of 4361 shown (1.124%); recall of same-film units 99.9%; production's contradicted filings shown: 1 of 18.

| p ≥ | held-out units shown | wrong | wrong rate | per-decision: shown / wrong |
|---|---|---|---|---|
| 0.3575 | 4361 | 49 | 1.124% | 4313 / 1 |
| 0.5000 | 4356 | 45 | 1.033% | 4312 / 1 |
| 0.8000 | 4306 | 10 | 0.232% | 4296 / 0 |
| 0.9000 | 4276 | 4 | 0.094% | 4272 / 0 |
| 0.9500 | 4193 | 1 | 0.024% | 4192 / 0 |
| 0.9900 | 3927 | 0 | 0.000% | 3927 / 0 |

#### Cannot-link score thresholds

Certified: each cut sits below every same-film unit of the calibration split.
- listing ↔ film: p < 0.08482 — held-out false veto 0.000% (≤ 0.063%), vetoes 95.5% of different-film units.
- listing ↔ listing: p < 0.01844 — held-out false veto 0.047% (≤ 0.143%), vetoes 62.7% of different-film units.

#### Today's vetoes, measured (listing ↔ film)

| veto | fires on same-film (false veto) | upper 95% | fires on different-film (true veto) | per country false veto | verdict |
|---|---|---|---|---|---|
| VenueDeniesFilm (DeniedCandidate) | 4 of 6159 (0.065%) | 0.145% | 313 of 5150 (6.08%) | de 4/1629, es 0/228, pl 0/725, uk 0/1429, us 0/2156 | within today's wrong rate (4 false vetoes), an ordinary negative weight rather than a cannot-link |
| ListingDeniesFilm (DecorationVeto) | 44 of 6159 (0.714%) | 0.914% | 386 of 5150 (7.50%) | de 19/1629, es 3/228, pl 5/725, uk 6/1429, us 11/2156 | within today's wrong rate (44 false vetoes), an ordinary negative weight rather than a cannot-link |
| OriginalTitleNamesAnotherFilm | 1 of 4396 (0.023%) | 0.102% | 543 of 4148 (13.09%) | de 1/977, es 0/137, pl 0/240, uk 0/1181, us 0/1862 | within today's wrong rate (1 false vetoes), an ordinary negative weight rather than a cannot-link |
| Faust fold refusal (containment + venue denial) | 0 of 6159 (0.000%) | 0.044% | 137 of 5150 (2.66%) | de 0/1629, es 0/228, pl 0/725, uk 0/1429, us 0/2156 | certified: never fired on a same-film unit |

#### Today's vetoes, measured (listing ↔ listing)

| veto | fires on same-film (false veto) | upper 95% | fires on different-film (true veto) | per country false veto | verdict |
|---|---|---|---|---|---|
| CinemasDescribeDifferentFilms | 1 of 4187 (0.024%) | 0.107% | 222 of 467 (47.54%) | de 1/952, es 0/135, pl 0/177, uk 0/1152, us 0/1772 | within today's wrong rate (1 false vetoes), an ordinary negative weight rather than a cannot-link |
| VenueCreditsApart | 2 of 5849 (0.034%) | 0.103% | 113 of 682 (16.57%) | de 0/1568, es 0/225, pl 1/622, uk 0/1352, us 1/2090 | within today's wrong rate (2 false vetoes), an ordinary negative weight rather than a cannot-link |

Bare-listing home (must-link): of 460191 labelled exact-title pairs where a side publishes neither year nor runtime, 459916 are one film (99.94%).

#### Derived cannot-link rules (listing-film)

| rule | fit: false veto (Bonferroni bound) | fit: true veto | held out: false veto | held out: true veto | covered by today's vetoes |
|---|---|---|---|---|---|
| title in {none,overlap} AND year.distance >= 3 | 0/4336 (0.194%) | 1280/3867 (33.10%) | 0/1828 (0.000%) | 461/1390 (33.17%) | 3929 of 36333 |
| director in {different} AND year.distance >= 32 | 0/4335 (0.194%) | 104/3781 (2.75%) | 1/1824 (0.055%) | 43/1369 (3.14%) | 5199 of 5199 |
| year.distance >= 49 | 0/4336 (0.194%) | 466/3867 (12.05%) | 0/1828 (0.000%) | 118/1390 (8.49%) | 2548 of 4291 |
| runtime.delta >= 18 AND year.distance >= 16 | 0/4336 (0.194%) | 100/3867 (2.59%) | 0/1828 (0.000%) | 27/1390 (1.94%) | 2244 of 2280 |
| originalTitle in {disjoint} AND year.distance >= 2 | 0/4314 (0.195%) | 730/3770 (19.36%) | 0/1821 (0.000%) | 332/1377 (24.11%) | 1584 of 1593 |
| runtime.delta >= 38 AND title in {none,overlap} | 0/4337 (0.194%) | 32/3875 (0.83%) | 1/1827 (0.055%) | 2/1390 (0.14%) | 1643 of 1643 |
| originalTitle in {disjoint} AND runtime.delta >= 11 | 0/4333 (0.194%) | 39/3878 (1.01%) | 0/1825 (0.000%) | 16/1391 (1.15%) | 149 of 151 |
| title in {none} AND year.distance >= 2 | 0/4336 (0.194%) | 295/3867 (7.63%) | 0/1828 (0.000%) | 126/1390 (9.06%) | 557 of 1345 |
| country in {mismatch} AND year.distance >= 2 | 0/4336 (0.194%) | 85/3867 (2.20%) | 0/1828 (0.000%) | 32/1390 (2.30%) | 223 of 235 |
| runtime.delta >= 82 | 0/4337 (0.194%) | 27/3875 (0.70%) | 2/1827 (0.109%) | 6/1390 (0.43%) | 204 of 220 |
| country in {mismatch} AND runtime.delta >= 21 | 0/4337 (0.194%) | 52/3875 (1.34%) | 0/1827 (0.000%) | 22/1390 (1.58%) | 150 of 151 |
| country in {mismatch} AND originalTitle in {disjoint} | 0/4333 (0.194%) | 20/3878 (0.52%) | 1/1825 (0.055%) | 13/1391 (0.93%) | 27 of 32 |

#### Derived cannot-link rules (listing-listing)

| rule | fit: false veto (Bonferroni bound) | fit: true veto | held out: false veto | held out: true veto | covered by today's vetoes |
|---|---|---|---|---|---|
| chainId in {different} AND title in {none,overlap} | 0/4142 (0.214%) | 63/408 (15.44%) | 3/1748 (0.172%) | 28/271 (10.33%) | 54 of 5029 |
| runtime.delta >= 2 AND year.delta >= 16 | 0/4151 (0.214%) | 64/407 (15.72%) | 1/1754 (0.057%) | 17/271 (6.27%) | 100 of 1787 |
| chainId in {different} AND runtime.delta >= 1 | 0/4142 (0.214%) | 76/408 (18.63%) | 2/1750 (0.114%) | 34/271 (12.55%) | 53 of 3922 |
| runtime.delta >= 51 AND title in {none,overlap} | 0/4142 (0.214%) | 58/408 (14.22%) | 1/1750 (0.057%) | 50/271 (18.45%) | 153 of 1449 |
| director in {different} AND year.delta >= 32 | 0/4078 (0.218%) | 27/399 (6.77%) | 1/1721 (0.058%) | 12/265 (4.53%) | 54 of 1248 |
| title in {none,overlap} AND year.delta >= 16 | 0/4151 (0.214%) | 32/407 (7.86%) | 0/1752 (0.000%) | 8/271 (2.95%) | 20 of 1723 |
| director in {different} AND originalTitle in {disjoint} | 0/4124 (0.215%) | 36/357 (10.08%) | 1/1735 (0.058%) | 22/228 (9.65%) | 195 of 219 |
| title in {none,overlap} AND venue in {same} | 0/4142 (0.214%) | 96/408 (23.53%) | 2/1748 (0.114%) | 59/271 (21.77%) | 137 of 228 |
| year.delta >= 47 | 0/4151 (0.214%) | 19/407 (4.67%) | 0/1752 (0.000%) | 7/271 (2.58%) | 37 of 858 |
| runtime.delta >= 1 AND venue in {same} | 0/4142 (0.214%) | 138/408 (33.82%) | 0/1750 (0.000%) | 71/271 (26.20%) | 226 of 264 |
| runtime.delta >= 81 | 0/4142 (0.214%) | 20/408 (4.90%) | 3/1750 (0.171%) | 9/271 (3.32%) | 54 of 1130 |
| originalTitle in {disjoint} AND year.delta >= 3 | 0/4135 (0.215%) | 22/346 (6.36%) | 0/1744 (0.000%) | 10/230 (4.35%) | 64 of 77 |
| chainId in {different} AND year.delta >= 16 | 0/4151 (0.214%) | 38/407 (9.34%) | 0/1752 (0.000%) | 8/271 (2.95%) | 5 of 2084 |
| director in {different} AND venue in {same} | 0/4115 (0.216%) | 79/413 (19.13%) | 1/1734 (0.058%) | 33/269 (12.27%) | 172 of 172 |

#### Sensitivity: corroboration bar k=3 against k=2

- listing ↔ film: 51 weights with ≥30 units; same sign 41/51; mean |Δ| 1.583, max |Δ| 6.481 (year.delta[-2.5..-1.5]), correlation 0.8014.
  - per signal: country 2/2 same sign, mean |Δ| 0.16; director 2/2 same sign, mean |Δ| 0.65; originalTitle 3/3 same sign, mean |Δ| 0.37; popularity.log2 4/6 same sign, mean |Δ| 1.27; rivals 2/3 same sign, mean |Δ| 1.70; runtime.delta 5/7 same sign, mean |Δ| 1.92; search.rank 3/4 same sign, mean |Δ| 1.83; title 7/7 same sign, mean |Δ| 0.81; venues.corroborating 7/9 same sign, mean |Δ| 1.96; year.delta 6/8 same sign, mean |Δ| 2.65
  - year.delta[-2.5..-1.5]: k=2 -0.72, k=3 -7.20 (54 units)
  - runtime.delta[78.0..]: k=2 -4.60, k=3 +0.70 (33 units)
  - venues.corroborating[34.5..45.5]: k=2 +4.23, k=3 -0.34 (47 units)
- listing ↔ listing: 22 weights with ≥30 units; same sign 20/22; mean |Δ| 1.032, max |Δ| 2.479 (runtime.delta[11.5..18.5]), correlation 0.9337.
  - per signal: chainId 2/2 same sign, mean |Δ| 1.39; director 1/1 same sign, mean |Δ| 0.80; originalTitle 3/3 same sign, mean |Δ| 0.38; runtime.delta 7/8 same sign, mean |Δ| 1.63; title 2/3 same sign, mean |Δ| 0.53; venue 2/2 same sign, mean |Δ| 0.71; year.delta 3/3 same sign, mean |Δ| 0.65
  - runtime.delta[11.5..18.5]: k=2 -2.54, k=3 -0.06 (113 units)
  - runtime.delta[28.5..51.5]: k=2 -2.99, k=3 -5.35 (78 units)
  - runtime.delta[65.5..]: k=2 -5.79, k=3 -3.55 (36 units)
- listing ↔ film, de only: 21 weights with ≥30 units; same sign 18/21; mean |Δ| 0.991, max |Δ| 5.735 (rivals[0.5..]), correlation 0.4296.
  - per signal: country 1/1 same sign, mean |Δ| 0.01; director 1/1 same sign, mean |Δ| 0.04; originalTitle 1/1 same sign, mean |Δ| 0.34; popularity.log2 1/1 same sign, mean |Δ| 0.00; rivals 1/2 same sign, mean |Δ| 2.88; runtime.delta 3/4 same sign, mean |Δ| 1.33; title 4/4 same sign, mean |Δ| 0.04; venues.corroborating 4/5 same sign, mean |Δ| 1.04; year.delta 2/2 same sign, mean |Δ| 2.00
  - rivals[0.5..]: k=2 -3.43, k=3 +2.30 (57 units)
  - year.delta[-3.0..-0.5]: k=2 +0.35, k=3 +3.70 (131 units)
  - runtime.delta[7.5..11.5]: k=2 -1.33, k=3 +1.46 (33 units)
- listing ↔ film, us only: 39 weights with ≥30 units; same sign 32/39; mean |Δ| 1.324, max |Δ| 4.628 (venues.corroborating[0.5..1.5]), correlation 0.8608.
  - per signal: country 2/2 same sign, mean |Δ| 0.18; director 2/2 same sign, mean |Δ| 0.36; originalTitle 3/3 same sign, mean |Δ| 0.39; popularity.log2 4/5 same sign, mean |Δ| 1.05; rivals 2/3 same sign, mean |Δ| 1.58; runtime.delta 4/4 same sign, mean |Δ| 1.47; search.rank 3/4 same sign, mean |Δ| 2.03; title 5/6 same sign, mean |Δ| 0.59; venues.corroborating 3/5 same sign, mean |Δ| 2.76; year.delta 4/5 same sign, mean |Δ| 1.61
  - venues.corroborating[0.5..1.5]: k=2 +1.07, k=3 -3.56 (328 units)
  - venues.corroborating[214.0..1222.0]: k=2 +4.44, k=3 -0.01 (43 units)
  - rivals[0.5..3.5]: k=2 -1.97, k=3 +2.12 (860 units)
- listing ↔ film, uk only: 35 weights with ≥30 units; same sign 30/35; mean |Δ| 1.305, max |Δ| 4.736 (venues.corroborating[1.5..15.5]), correlation 0.8608.
  - per signal: country 1/1 same sign, mean |Δ| 0.14; director 2/2 same sign, mean |Δ| 0.78; originalTitle 3/3 same sign, mean |Δ| 0.15; popularity.log2 3/4 same sign, mean |Δ| 0.99; rivals 1/2 same sign, mean |Δ| 1.98; runtime.delta 5/5 same sign, mean |Δ| 1.25; search.rank 3/4 same sign, mean |Δ| 1.77; title 5/6 same sign, mean |Δ| 0.74; venues.corroborating 3/4 same sign, mean |Δ| 2.68; year.delta 4/4 same sign, mean |Δ| 1.77
  - venues.corroborating[1.5..15.5]: k=2 +5.90, k=3 +1.17 (514 units)
  - year.delta[1.5..]: k=2 -6.82, k=3 -2.18 (516 units)
  - venues.corroborating[0.5..1.5]: k=2 +1.17, k=3 -2.73 (221 units)

Contradicted production filings: 1471 listings on 59 tmdbIds (`contradicted-prod-resolutions.tsv`); 59 imdb / rating-page cross-check mismatches (`prod-cross-check-mismatches.tsv`).

### 14.10 The weekly rule refit (approach B)

Status: 2026-10-06. Learning from the reviews means RE-TUNING the numbers the existing rules read — never a new rule,
never a new feature, never a model in the resolver's place. `scripts.IdentityRefit`, run every Thursday by
`.github/workflows/identity-refit.yml` through `scripts/identity-refit` (and by hand: the same script, `--relearn <signal,…>`; `scripts/identity-calibrate.sh --refit` measures only),
proposes bounded steps of every parameter `identity-weights.json` holds for the resolver and keeps those the ratchet
proves:

- **What moves**, one step per parameter per run: the listing-film acceptance cut (`showRatings`) and each scope's
  cannot-link cut (at most ±0.05 and a quarter of the cut); each learned cannot-link's numeric bound ("runtime.delta >= 7
  AND year.distance >= 4" → "… >= 5": a tenth of the bound, at least 1, never across 0 — its name follows); and each
  listing-film signal's weights, refitted by the calibration's own fit (`IdentityCalibrate.inOrder`, `monotone`, `llr`,
  so categories keep their evidence order and directed numbers their direction) from the counts the artefact holds plus
  the labelled units the captures measure — every candidate of a labelled listing's node, the film a right label names
  same, any other different — then moved at most 0.5 log-odds in any cell (a share of a monotone refit stays monotone).
  A table whose counts do not give its weights back is not refitted. The isotonic map, the prior and the pinned rating
  gate's artefact (`identity-weights-gate.json`) are never touched.
- **Ground truth**: `labels.tsv` and `expected-matches.tsv` of the unmatched-cluster fixture. The review page's answers
  live in the laptop's local review store (`review_local.review_answers`); the page writes each into `labels.tsv` as it
  is given, and they reach the refit once that is committed. A report's "Takes to judge" lists
  the unjudged takes that alone held a proposal back — judged, the next run measures them.
- **The measure** is the ratchet's (`UnmatchedClustersRatchetSpec`): the control is the captured decisions themselves,
  the agreement replayed (1390 right, 0 wrong, 0 unjudged today). Under a proposal every capture is resolved again
  under it and under the control; every cluster the two resolves decide differently (film, basis, fallback, lean —
  never a confidence or an explanation) is spliced over the captured decisions, closed over the clusters sharing a
  listing (`CaptureReplay.spliced`), and the agreement replayed under the proposal. Each listing whose take moved is
  judged as `DecorationDiscovery.judge` judges it.
- **The gate**, all required: 0 wrong, 0 unjudged, 0 switched; no right take and no line of `expected-matches.tsv`
  lost; no TMDB question unanswered beyond the control's (asked live in CI); at least 3 labelled films of the FITTING
  fold newly right. Labels are grouped by film (murmur3 of the label's film, 5 folds); fold 0 is held out — a weight
  refit never counts its units, its gains are reported apart and never count as support. Kept steps apply greedily,
  the most supported first, each next one measured on top of those before it, at most 5 per run.
- **Then CI** runs the identity specs, the ratchet, the hard clusters (`HardClusterConvergenceIntegrationSpec`, whose
  checked-in films must not move) and regenerates the whole-corpus snapshots, appending every film block
  `expected-schedules.txt` moved to the PR body; a red check opens no PR, nothing kept opens none.
- **Relearn after an input change.** The units are measured by today's code over today's captures, so a change to a
  measure's inputs — the per-translation runtimes and the cinema release years of `0ad5c2b1a` — is learned from the
  units as they now measure. Its stored counts were measured on the old inputs: dispatch the job with `relearn:
  year.delta,titleYear.delta,runtime.delta` once the captures carry the films' `releases`, and those tables are refitted
  from the fresh units alone, still a capped step under the same gate, week by week.

First dry run (2026-10-06, `origin/main`'s labels with that day's review answers; 766 labels, 1389 expected takes,
1062 labelled units of which 48 same-film, 276 held out): 58 proposals, 12 moving any take, **nothing kept**. Lowering
the acceptance cut to 0.32 took 1 right but 10 wrong and switched 20 (the Met's "Manon" to the 1949 film); refitting
the title table took 1 right but switched 5 (three "Lalka (Dolly)" listings to the other 2026 Lalka) and took 1 wrong; every
loosened cannot-link bound or cut lost right takes ("Mein neues altes Ich", "Die Unbeugsamen") and none gained one.
The positive control — the shipped artefact mistuned (acceptance cut +0.05, a bound 2 → 1) — proposes the way back
as its best steps (+16 right over 9 fitting and 3 held-out films; +7 right) and holds them on what it names: one
labelled-wrong take ("Pasażerka - premiera książki, pokaz filmu + dyskusja" → the 1963 film) and three unjudged UFF
festival films.

---

## 15. Phase 2: the shadow resolver — results (2026-09-26, branch `identity-resolver`)

### 15.1 What was built

Production code that serves nothing (no wiring reads it):

- `common/.../services/identity/`:
  - `IdentityModel`: `Listing` (a `ListingKey` plus the raw row), `Evidence`, `Hit`, `FilmFacts`, `Candidate`, `Answer` (`Known` / `Unknown`), `CandidateQuery`, and the `IdentityLookups` trait. The trait is minimal and exists for reconciliation with phase 1's observation types.
  - `CandidateQueries`: the query set. For every title shape (the title, the original title, and each delimited segment from `SearchTitles`) it issues a search with the stated year and one without, plus every credited director's filmography, and the films IMDb lists under the listing's whole title found in TMDB by their IMDb ids (`CandidateQuery.Imdb`, IMDb's suggestion endpoint then TMDB's `/find`): a path to a record TMDB's search misses — "Caligula: The Ultimate Cut" (1774981), which only its IMDb id reaches. A path, never a search rank; asked through the identity lookups (the model's TMDB store, the fill), never the pipeline's IMDb client.
  - Scoring (since round 2, §15.7): the calibration's own `IdentityMeasures` and `IdentityCalibration` over `identity-weights.json`. One loader and one format, no interim weights.
  - `IdentityResolver`:
    - families: the block closure, plus segment keys and matched ids;
    - candidates are scored only along an evidence path;
    - a node accepts a match on its **confidence**, p(best) × Π(1 − p(rival));
    - venue agreement is a confidence-weighted vote;
    - `ConstraintSolver` (A2), then group-level voting over pooled evidence, then a re-solve;
    - output is `ResolverDecision`s (implementing curation's `Decision`), each with a confidence, a basis, an explanation and its contradictions; curation pins are read through `ListingConstraints.pinned`.
  - `IdAssigner` (A4), and `ListingConstraints.learnedCannotLink`: a generic evaluator for data-driven cannot-links. When the artefact carries learned cannot-links the resolver uses them; the old pipeline never reads them. `ListingConstraints.statedYearsApart` is new.
- `worker/.../services/identity/TmdbIdentityLookups` implements the trait over raw TMDB primitives (`TmdbClient.search` is new) and the venues' detail pages. A replay gap becomes `Unknown`, not "no film".
- Tests:
  - `common/src/test/.../identity/`: the properties on generated corpora, each beside its mutation (A1 lazy lookups, P1 first-wins, A3 narrowed families, A4 input-order tie-break, NoVoting), plus the hand-built incident cases. 37 tests, about 45 s.
  - `worker/src/it/scala/IdentityShadowIntegrationSpec` compared the resolver with the pipeline, head to head. It was retired on 2026-10-18: once the pipeline was deleted (2026-10-04) its "pipeline" side booted the identity projection itself. Base-vs-head takes are measured by `scripts/identity-measure` (CI) and `scripts/identity-measure-local`.

Reproduce:

```
# today (the shadow spec is retired): a whole-corpus base-vs-head measure
scripts/identity-measure-local --base <ref> [--countries pl,de,uk,us,es]
```

The pipeline side is booted the way the convergence legs boot it (`bootCorpus`, then the settle pair, staging, conclusion and projection), so the US diff now exists. The US boot took 342–583 s, against more than 65 min for the proof's per-venue replay. Listings are mapped to pipeline films by slot, with the year and director discriminator the slot fold uses.

### 15.2 Head to head (full corpora; hard clusters in the spec output)

*Round 1 — superseded by §15.7.* Weights: `interim-pipeline-6ad0b89d`, a logistic fit on train families against the pipeline's answers. Ground truth for accuracy is the **corroborated** label: the node's one candidate its own evidence backs with at least two independent signals and nothing against it. Accuracy is measured on held-out families only (one fold in five).

| | PL old / new | UK old / new | DE old / new | US old / new | ES old / new |
|---|---|---|---|---|---|
| listings | 10,138 | 29,400 | 19,636 | 99,774 | 4,491 |
| films (with tmdb) | 1,138 (751) / 1,265 (598) | 1,546 (1,484) / 1,577 (1,352) | 1,693 (1,653) / 1,695 (1,572) | 2,275 (2,195) / 2,304 (2,031) | 236 (232) / 236 (215) |
| identical clusters | 1,000 | 1,497 | 1,691 | 2,239 | 233 |
| cannot-linked pairs in a cluster (P3) | – / **0** | – / **0** | – / **0** | – / **0** | – / **0** |
| order variants (permutations + split arrivals) | – / 0 of 3 | – / 0 of 3 | – / 0 of 3 | – / 0 of 3 | – / 0 of 3 |
| listings matched (coverage) | 94.2% / 86.8% | 90.4% / 72.0% | 99.0% / 97.2% | 92.9% / 86.8% | 93.9% / 93.3% |
| accuracy of matched, held-out corroborated | 100% / 100% (224) | 98.2% / 99.8% (1,995) | 100% / 99.9% (3,101) | 99.9% / 99.9% (16,245) | 100% / 100% (543) |
| matched films a listing's own evidence contradicts | 74/751 (9.9%) / 37/598 (6.2%) | 84/1,484 (5.7%) / 49/1,352 (3.6%) | 88/1,653 (5.3%) / 60/1,572 (3.8%) | 95/2,195 (4.3%) / 59/2,031 (2.9%) | 16/232 (6.9%) / 10/215 (4.7%) |
| historical checks, pass–fail | 4–2 / 4–2 | 4–0 / 3–1 | 3–0 / 3–0 | 6–1 / 7–0 | – |
| seconds (boot / resolve) | 70 / 20 | 117 / 8 | 68 / 6 | 342 / 11 | 16 / 1 |

Hard clusters: P3 was 0 and order variance was 0 of 21 on all five corpora. The historical checks regress once on hc-pl (Avengers "Dogrywka") and once on hc-uk (Mockingjay Part 2 (2026)).

On matched films, the pipeline and the resolver are about equally accurate: 98.2–100% against 99.8–100%. What the resolver loses is coverage, 1 to 18 points.

### 15.3 Label-free scorecard

- **Contradiction rate** (the venue's own year, director or runtime against the matched film): lower for the resolver on all five corpora, by 1.4–3.7 points. Wrong ratings are shown exactly on these contradicted matches, so fewer of them means fewer wrong ratings.
- **Cross-country agreement.** 955 director-credited titles appear in two or more corpora. Titles resolved to different films across countries: pipeline 9, resolver 5.
- **Perturbation recovery** (decorated, re-dated, re-cased and deburred copies of a confident match): PL 119/136, UK 152/156, DE 160/160, US 147/152, ES 160/160. Measured for the resolver only; the pipeline side needs a re-boot per perturbation.
- **Simulated 30% TMDB outage.** No listing moved to a *different* film (0 on all five corpora). Affected listings became unmatched instead: PL 356, UK 3,197, DE 3,685, US 18,228, ES 785. With best-probability acceptance, 1,090 UK listings moved to another film; the confidence rule removed that.
- **Stability over time and churn.** P2 holds by construction: a pure function, 0 id changes on identical input (property-tested). Consecutive recorded days were not replayed, because only one recorded day per corpus exists locally.
- **Cross-source consistency** (IMDb, Wikidata, RT/MC/Filmweb) and **rating outliers** are not measurable offline. The rating pages were recorded only for the pipeline's own films, so the resolver's other films have none to compare.
- **Disagreements adjudicated on evidence alone.** Each cell (the listings one pipeline film and one resolver cluster share) is judged by the listings' corroboration of each side's film:

  | | resolver right | pipeline right | both wrong | undecidable |
  |---|---|---|---|---|
  | PL | 9 | 99 | 0 | 140 |
  | UK | 16 | 84 | 0 | 69 |
  | DE | 7 | 62 | 0 | 26 |
  | US | 10 | 94 | 0 | 93 |
  | ES | 2 | 12 | 0 | 5 |

  "Pipeline right" is almost always a listing the resolver left **unmatched** while the pipeline's film is corroborated: a coverage loss, not a wrong match. The undecidable cases are listings that publish nothing but a title. The full lists are in `<out>/<corpus>-report.txt`.

The label-free measures agree with the labelled verdict. The resolver is at least as precise and more stable (lower contradiction rate, no moves under an outage, better cross-country agreement), but it covers less.

### 15.4 Historical checks (test labels only; never resolver inputs)

- **Resolver right, pipeline wrong:**
  - Così fan tutte is not Brass 1992 (PL).
  - Schaffner's "Planet of the Apes" is apart from Burton's (US).
- **Both pass:**
  - Samson/Met (PL);
  - Happy Together (PL);
  - Skarpetek 3 vs 4 (PL);
  - A Star Is Born 1954/1976/2018 (US);
  - It Ends with Us (US);
  - It 1990/2017 (US; fixed on this branch by `statedYearsApart`);
  - the Hunger Games instalments (UK/US);
  - Belle 2013/2021 (UK);
  - Sinn und Sinnlichkeit (DE);
  - Bad Apples (DE);
  - "Zärtlich kreist die Faust" is not 10728 (DE).
- **Both fail:** the decorated Lalka spellings (PL). The resolver puts Kawalski-credited listings on 1321666 and leaves the bare ones unmatched.
- **Regressions:**
  - "Avengers: Koniec gry. Dogrywka (re-release)" (PL): no delimiter separates the title from "Dogrywka", so there is no evidence path.
  - "Mockingjay – Part 2 (2026)" (UK): its yearless search is a replay gap, and `statedYearsApart` keeps it apart from 2015.
- **Undecidable:** Opętanie. The resolver answers 21484 (Żuławski, 1981); the pipeline answers 958160 (1973).

### 15.5 Phase-2 gate

| criterion | status |
|---|---|
| 0 cannot-link violations | **met**: 0 on 10 corpora and on 40 generated × 21 presentations |
| order independence | **met**: 0 variants (21 per hard cluster, 3 per full corpus, 21 × 40 generated) |
| no regressions vs today except known-wrong | **not met**: 2 historical regressions, and 351 evidence-adjudicated "pipeline right" disagreements, mostly coverage |
| cutover gate: accuracy ≥, determinism >, coverage within margin | accuracy of matched ≥ (UK +1.6 pts); determinism better; **coverage fails**: −0.6 (ES) to −18.4 (UK) points |

**Why coverage fails, and what closes it:**

1. **Recording gaps (phase 1).** The trees cannot answer 45–78% of the resolver's own queries, and 88–93% of its candidates' film records. On the full corpora:

   | | queries unanswerable | film records unanswerable |
   |---|---|---|
   | PL | 2,638 / 5,553 | 9,201 / 9,976 |
   | UK | 2,508 / 4,072 | 19,137 / 20,631 |
   | DE | 6,417 / 8,173 | 19,249 / 20,957 |
   | US | 3,368 / 5,440 | 24,092 / 26,355 |
   | ES | 1,112 / 1,370 | 3,473 / 3,704 |

   The pipeline's own queries are answered because they were recorded.
2. **Recording bias in the signals.** Director, runtime and country facts exist only for the film the pipeline picked, so an unmasked fit learned "director known ⇒ pick it", and gave director **mismatch** a positive weight. The interim fit masks those signals. With a phase-1 recording of every candidate's record, they can be fitted honestly. They are what separates same-titled films (the Lalka 1321666 vs 1309396 class).
3. The interim threshold is the Bayes boundary, 0.5. The calibration artefact's derived threshold replaces it.

Re-run this section's commands once phase 1's recording pass is pinned and `identity-weights.json` has landed. The spec reads the artefact automatically.

### 15.6 Hardcoding that remains in the identity decision

| what | where | why it is still there | general replacement |
|---|---|---|---|
| Title rule tables: 29 base rules (16 per-cinema) and 214 extra rules (77 programme-prefix banners, 124 strip patterns, 13 unifications) | `TitleNormalizer` / `titles.rules`, via `ScrapeListing.cleanTitle`, `sanitize`, `searchQuery`, `apiQuery` | query strings must match what was recorded, and block keys use the same forms; changing them now only turns answers into gaps | the segment decomposition already in place, plus banner detection from data (a segment attached to many distinct films at a venue), then re-record the raw-title queries |
| `FormatTags` format vocabulary (8 tokens) | `ScrapeListing.cleanTitle` | as above | the same banner-by-co-occurrence signal |
| `SequelMarker` franchise table (Hunger Games, Bring It On) and ordinal word lists | inside `describeDifferentFilms`, the listing-listing cannot-link when no learned rules exist | the calibration's learned listing-listing rules have not landed | learned cannot-links (the evaluator exists); different instalments already split through "different-films", because their candidates differ |
| `YearWindow` constants | the incremental pipeline's predicates only; since round 2 the resolver's vetoes are the artefact's learned rules and cuts | — | done (§15.7) |
| The season pattern: a year and the next ("2026/27", "2026-2027"), and a season's production spanning those two years | `IdentityMeasures.Listing.seasonYear`, `ListingConstraints.seasonsApart`, `StageRelays.namesSeasonProduction` | the fitted weights do not read `season.delta` yet, so a season's production is accepted and its out-of-season namesakes vetoed structurally | refit with `season.delta` and let the learned cannot-links and weights replace the veto and the acceptance |
| A banner's house: the one its own words spell (sharing words no rival house shares), else the film banner billing the most of its distinct works — at least two, strictly more than any other | `StageRelays.Billing`/`BannerHouses.learn`, `CorpusContext.houses` (the title relation reads a record of the listing's house as a `segment`; a season's production of another house is denied) | learned per resolve (and per country in the calibration) from how the records of each banner's works bill them, of its season when it names one — "NT Live" is National Theatre Live and "MetOpera" the Metropolitan Opera because their works' records are, "RBO Cinema Season" Royal Ballet & Opera because its Swan Lake and Alice are; seasons and bracketed years are dropped from both sides (`withoutYears`); the two-work floor and the plurality are the only constants; "metropolitan opera: live in hd" is the Met by its words though RBO's records bill more of its works | a calibrated house-agreement measure once the labels hold house productions |
| A title piece that is a QUALIFIER (an edition, a cut, a house's banner), not the work: a record titled only it does not name the listing | `IdentityMeasures.Qualifiers`, `FamilyScope.qualifiers` (the title relation drops such a record title; with none left it is an `overlap`) | learned per family from how its pool's records bill each piece and on which side of the work: the piece they bill on the listing's side beside at least two distinct works, and beside more than they bill the rest on its side — TMDB bills "Director's Cut" beside Chocolate, The Great War and The Promise, "The Final Cut" beside Pink Floyd and Straw Dogs, so neither "Director's Cut" (2016) nor "The Final Cut" (2004) names "Dark City: Director's Cut" or "Michael Mann's Manhunter: The Final Cut"; a tie is no qualifier; a franchise leads its sequels' titles ("Obcy: Przymierze"), so under a banner ("Tani wtorek: Obcy") it is still the work; records only and family-local (A3) | a calibrated measure once the labels hold edition listings |
| The EDITION of the accepted film the listing names whole: a later record carrying one of the film's titles under a qualifier | `IdentityMeasures.editionOf`, `Acceptance.editionNamed` | the listing's facts chose the work and an edition carries them (the venue credits Murnau, TMDB the edition's maker), so they do not deny the edition; only when the listing names the edition more as its own than the work — the work only by a piece, or only by one of its alternative titles while the edition by its own title (then the edition is read against the work's own titles, and a record crediting another person than the listing is a remake, not an edition: TMDB files "Caligula: The Ultimate Cut" among the 1979 film's alternatives beside the re-cut's record, and "Nosferatu: A Symphony of Horror" among Murnau's beside Fisher's 2023 remake) — never when it names the work by its title or its own original title, and exactly one edition fits; each of the edition's titles is read alone, so a translated namesake ("Die Puppe" 1975, originally "The Doll") is no edition of "Lalka"; a pin still denies — "Radiohead X Nosferatu: A Symphony of Horror" is its 2025 record, not Murnau's 1922 | none: a structural relation between two records |
| A season production's work searched with its season ("Manon 2026") | `IdentityMeasures.searchQueries` | the work alone ranks a house's season record below every namesake, and a venue's spelling of the house ("RBO Cinema Season 2026-27") finds nothing | none needed: a structural query from the listing's own title |
| The prior/fact split of the measures (`search.rank`, `popularity.log2`, `rivals`, `venues.corroborating` are priors) | `EvidenceWeights.Priors` | a classification of the calibration's measure names, not a weight or threshold | the calibration could publish it in the artefact |
| The bracketed-runtime marks (a prime, an apostrophe or "min" after a bracketed 2–3 digit number) | `IdentityMeasures.bracketedRuntime` | the only way a number in a title says it is a duration ("DZIADKU WIEJEMY (97’)"); 8 PL listings | learn per-venue title annotations from their agreement with the film's runtime |
| The evidence-path rule (a candidate is scored only when the listing's own query named it or its title relates) | `FamilyScope.reachable` | structural pruning, with no constant | none needed |
| An instalment number: an Arabic numeral of at most three digits (four are a year) — standing alone or closing a word ("Worlds25") — or a Roman one from I to XXXIX closing a delimited piece of the title | `IdentityMeasures.numbered` | a grammar, not a list: "2", "II" and "Part 2" are 2; L/C/D/M and a mid-piece "i" (Polish "and") spell words; a number inside a word ("Se7en", "M3GAN") is its name | none needed; its weight is fitted (`numeral`) |
| Two films named apart by PLACE: every naming piece of each placed in the title at spans that share no word | `IdentityMeasures.namedApart` | a structural relation of the title's words, no constant | none needed |
| A venue's title for a record: its original title names exactly one candidate, unanimously | `IdentityMeasures.venueTitles` | structural; "one record" and "unanimous" are the only counts | none needed |
| The confidence of a title family's "clear" majority: the one-sided 95% Wilson lower bound of its venue share, against the show-ratings cut | `ClusterVoting.familyMajority`, `RateBounds` | the same one-sided 95% the calibration certifies its thresholds at; the cut is the artefact's | none needed |
| A UNANIMOUS title family lends a bare billing its one film: its title a delimited piece of decorated siblings' at two venues or more (relays and seasons apart), the same bound with the bare venues counted against, no member denying it, the bare title naming no other film its own searches found, one word only as the film's whole title | `ClusterVoting.unanimous` | structural; "two venues" is the least that is not one venue's say | none needed |

The resolver has no per-title, per-venue, per-chain or per-franchise rule of its own. Every constant above is inherited from the constraint model or the normaliser, and a learned counterpart for it is pending.

### 15.7 Round 2 (2026-09-26): calibrated weights, the recorded query set, re-measured

**What changed:**

- The resolver scores with `IdentityCalibration` over `IdentityMeasures`, which is the artefact and the measurement definitions the weights were fitted on. `Signals`, `IdentityWeights`, the interim weights and `scripts.IdentityInterimFit` are deleted.
- The calibration and the resolver now share one definition each of:
  - the search shapes (`IdentityMeasures.searchQueries`);
  - the venue co-occurrence count (`VenueBacking.corroborating`);
  - own-evidence agreement (`ownAgreement`);
  - the TMDB record parser (`TmdbFilmRecord`).
- `IdentityLookupSweep` **is** a resolve over the recording chains. It asks exactly the resolver's candidate searches, filmographies, detail pages and candidate identity records (`TmdbClient.identityRecord`). A recording runs it to file every such answer into the tree it pins (§9a).
- Cannot-links are the artefact's learned rules and certified cuts, reached through `ListingConstraints.learned`. The probability cut reads the listing's **own facts** only, not the ranking priors. A candidate is not vetoed for ranking second in TMDB's search.
- A node accepts a film **alone** only when its own facts favour it over the runner-up. Otherwise it follows the film its cluster's credited members chose, or the pooled vote. The confidence is the calibrated probability.
- One member's denial never vetoes the pooled vote for the whole cluster. When the whole cluster's pooled facts (modal year, median runtime, every director) still carry the vote's best film, the members whose own evidence denies it split off (a `denies-film` cannot-link), and the rest take it when their own pooled facts carry it too: a fact compared, and the facts-only probability over the cut. UK "Ozzy & Black Sabbath: Back to the Beginning" (229 listings) was vetoed whole by the 46 venues crediting only a co-director TMDB does not name.
- Two spellings sharing a search form are not must-linked by it (tier 3) when either names a film, or carries another listing's whole title as a segment, BESIDE the form (`ConstraintEdges.sharedSearchForm`): PL Kino Oaza bills a festival's films as "\"Kumotry\" - film, V FESTIWAL WAPI 2026", which the title rules search as the festival's suffix, so every film of the festival shared one search form.
- A decorated spelling joins its plain sibling through a whole-segment must-link (tier 4) — unless the rest of its title names a film of its own (`ConstraintEdges.namesBeside`): PL "Lalka (Dolly)" carries "Lalka" whole, but its "Dolly" names Blackhurst's horror, which Polish venues also bill as "Lalka"; the segment linked it to Kawalski's film.
- A title that names two candidates by DISJOINT pieces (`IdentityMeasures.namedApart`) names both alike, so "own facts favour it" compares them without the title relation (`EvidenceWeights.favours`). Nested pieces are no tie: "Joker: Folie à deux" names its film whole. Disjoint is by PLACE as well as by words: UK Odeon's double bill "The Gruffalo + The Gruffalo's Child" (×39, 53 minutes, both films' directors) names each film by its own span of the title, though both spans spell "The Gruffalo", so its facts — which fit both alike — decide, and it takes neither; the pooled vote had taken *The Gruffalo's Child*. Every piece of each film must find a place: "Tokyo Story (Tôkyô monogatari)" names Ozu's film by both its titles and leaves "Tokyo" no span of its own, and a film whose own title joins two others' ("Romeo + Juliet", "Fast & Furious") is named by the whole title, which every piece overlaps. (Nowe Horyzonty's "Basia … + Kocia Szajka" abstains through the screening-year rule instead: its year stays a fact beside a `decorated` title. That rule needs a year and a same-director credit, so it does not reach Odeon's bill; the placement rule needs no fact at all.)
- The pooled vote (`Acceptance.pooled`) does not take a film when the title names another candidate by the very same pieces and the pooled published facts fit that one better: four PL "Camino dla opornych" (original title "Santiago", 113 minutes) took the 93-minute 1956 "Santiago" TMDB ranked first over the 113-minute one it ranked fourth. A rival the title names less specifically ("Mad Max" inside "Mad Max 2: The Road Warrior", whose venues' runtime fits the first film) or not at all is no such rival, and namesakes the facts fit alike stay the calibration's to separate — its ranking priors and the family's venue count are measured evidence there (a bare "Resident Evil" at 148 UK venues, "The Omen" at 78): requiring a compared fact, or comparing whole own evidence (where "The Omen" as an alternative title of a Taiwanese film outscores Donner's exact title), cost 500–900 right UK/US listings in the measurement. Two films the title names by disjoint pieces are not namesakes, so only the facts may pick one.
- A title piece that is the listing's own venue — its name or its city's (`CandidateScoring.namesOnlyItsVenue`, from the roster, no word list) — names no film: Kino Twierdza's "TWIERDZA - VINCENT. LEGENDA OCEANU" took *The Rock* (Polish "Twierdza"), and the Alamo Drafthouse circuit's "Dismember the Alamo 2026 - Chicago / Corpus Christi / Omaha" took *Chicago*, Komasa's *Corpus Christi* and *Omaha* at the venues of those cities. The whole title still names its film at any venue.
- A film of the listing's credited director is denied when the listing's WHOLE title (or its original or an alternative title) names another film of that director and names this one not at all (`FamilyScope.score`): the walk is a path to candidates. US Syndicated's "Zodiac" (Fincher, 139 minutes) took *Fight Club* on the runtime. Only a whole-title name: a segment or a decoration does not pin the film (ENB's "The Sleeping Beauty" record bills it "English National Ballet presents …", an `overlap`).
- Neither scope's learned veto fires on a title relation alone: a listing-film pair must compare a fact the listing published (`learnedListingFilm`), a listing-listing pair a fact both published (`learnedListingListing`: year, bracket year, season, director, runtime, original title, chain id — not the title, not the venue). A pair comparing nothing is scored, never vetoed; a contradicting fact still vetoes, film or no film. The listing-film score cut vetoes only when the film's own facts (the compared facts but the runtime) pull the score down: a venue's runtime is its screening's — a lecture, a Halloween night, a pre-premiere's round 120 — and vetoes through the learned `runtime.gap` rules certified on it (CK Lublin's "Martwe zło 2" at 121 against 84, Kino Piast's "Ojczyzna" at 120 against 82). The listing-listing title relation reads one title as a whole `segment` of the other's in either order.
- A published year never counts against a film the same director made (`IdentityMeasures.listingFilm` reads it as `missing:listing` there), in the score or a veto: beside the same person, a year that denies the film dates the screening or a release (Helios RePlay's and Kinoteka's 2026 "Diabły" is Ken Russell's 1971 film; Kinoteka's 2026 "Tuvalu" is Veit Helmer's 1999 one). An agreeing year still scores, so that director's film of the listing's year wins when the pool has it (Haneke's 1997 and 2007 "Funny Games"). Until 2026-09-27 the year was only kept out of the veto, and its −7.77 still sank these below the cut.
- An original title that only repeats the listing's own title (`IdentityMeasures.repeatsItsTitle`) — the whole title, a delimited piece of it, or a run cut off one edge of it — is the title again, not a second fact: it counts only where the film carries it whole (`match`) and is otherwise `missing:listing` (`IdentityMeasures.listingFilm`), so it never weighs against a film, in the score or a veto. Everyman's "Cellar Door x ThoughtBubble Presents: Terminator 2: Judgment Day" in the original-title field otherwise denied 280 for its five credited siblings, and the vote took *The Terminator*; 271 UK BTS "… IN BUENOS AIRES / SÃO PAULO: LIVE VIEWING" listings carry the same title cut to "…: Live", which scored as a `fragment` of the exact, rank-1 record and vetoed it. An original title LONGER than the listing's (`decorated`) says more than the title and stays a fact.
- An unmatched decision now says why: `NoCandidate`, `NoEvidence`, `Vetoed` or `BelowThreshold`.

**Measured locally before the resolver-query recording.** Inputs: corpora and trees of recorder run 36212620541. Labels: the calibration's `split == test` corroborated labels. The trees still lack most of the resolver's own queries: the phase-1 gate on the new query set is 11–37% of lookups answerable, and 91–94% of candidate records are unanswerable.

| | PL | UK | DE | US | ES |
|---|---|---|---|---|---|
| held-out labelled listings | 1,615 | 4,025 | 6,379 | 22,026 | 1,501 |
| accuracy of matched, old / new | 100 / 94.5% | 100 / 99.8% | 100 / 100% | 100 / 98.9% | 83.7 / 83.7% |
| labelled recall, old / new | 100 / 94.4% | 93.9 / **98.0%** | 100 / 99.2% | 100 / 97.2% | 83.7 / 83.6% |
| listings on a *contradicted* production filing, old / new | 1 / 0 | 0 / 0 | **154 / 0** | 0 / 0 | 0 / 0 |
| matched films a listing's facts contradict, old / new | 8 / 1 | 0 / 0 | 4 / 0 | 0 / 0 | 0 / 0 |
| unmatched: NoEvidence / NoCandidate / Vetoed / BelowThreshold | 346 / 345 / 392 / 150 | 1,049 / 383 / 3,910 / 955 | 599 / 1 / 235 / 10 | 7,041 / 211 / 1,513 / 2,914 | 56 / 0 / 9 / 45 |

- Cannot-link violations are 0 on all 10 corpora. Order variants are 0 of 21 on the hard clusters and 0 of 3 on the full corpora.
- Cross-country disagreement: pipeline 9, resolver 13, out of 957 director-credited titles.

Old accuracy is 100% partly by construction, because the labels are production filings corroborated twice.

**Remaining wrong matches, from the evidence:**

| case | listings | what went wrong | whose fix |
|---|---|---|---|
| PL "Lalka" | 88 | Bare listings still pool to 1309396 over Kawalski's 1321666. The rival's record was not answerable, so no director tells them apart. | coverage |
| US "Ken Russell's The Devils" | 245 | Matched to *Tommy* (11326) through the director walk (same director, same 111-minute runtime). The artefact weighs `title=contains` (−4.31) *below* `title=none` (−4.08). | calibration |
| ES "Vengadores: Endgame (Reestreno)" | 244 | The label says 1003596, *Avengers: Doomsday*. The resolver's 299534, *Endgame*, is right, so this is a label error. | calibration |

**The historical regressions:**

- **Avengers "Dogrywka" (PL)**: coverage. The decision is `NoEvidence`: both of its searches are unanswerable in the trees.
- **Mockingjay Part 1 and Part 2 "(2026)" (UK)**: weights plus coverage.
  - The bracketed re-release year 2026 reads as the film's year (`year.delta=0`, +3.05), and Francis Lawrence directed both films (+5.27).
  - Together these outweigh `title=overlap` (−3.48), so both rereleases land on *Sunrise on the Reaping* (1300968, 2026).
  - The 2015 film's candidates for these title shapes are unanswered gaps.
  - General fix, for the calibration: measure a bracket year separately from a published year field. The calibration may confirm that re-release brackets carry little weight.
- **Skarpetek 3 vs 4 (PL)**, new in this round: coverage. "…skarpetek 4. Do roboty! – zestaw" has a detail page crediting the shared crew, so it lands on film 3, whose record is known. Film 4's record (1735319) is a gap, so its director cannot compete.

The learned `title in {none,overlap} AND venue in {same}` rule fired on several PL bundle listings. It is certified at a 0.11% false-veto rate, so it stays.

**Next:** re-run this section once the `identity-lookups=true` recording of the resolver's query set is pinned:

```
scripts/identity-measure-local --base <ref>   # the shadow spec this named is retired
```

---

## 16. Programme phase 4: stable IDs, dual write (2026-09-26, branch `identity-phase4`)

This is the programme's phase 4 and §8's "Phase 2: stable IDs and data migration". Everything
here is additive. Nothing reads the new field, and no FilmId changes.

### 16.1 What landed

- **The stored form.** `ListingKey.serialised` / `ListingKey.parse` are NUL-joined, total and
  injective. It was the same string the observation store (§9a, since removed) keyed listings by
  (it replaced `ListingObservation.keyString`), so a slot and its listing observations joined on it.
- **One derivation.** `ListingKey.ofSlotRow(slotKey, slot)` computes the key from the stored row.
  `None` means the row is not a venue listing:
  - an enrichment slot;
  - a retired venue;
  - a chain's network-level detail slot (`CinemaCityChain`, `CineworldChain`, `RegalChain`: a
    `Cinema` that is not in `Cinema.all`).

  On prod those detail slots carry no title, so as "listings" they collapsed every film onto
  one key per chain and director: 24 false collisions (UK 14, PL 2, US 8).
- **The dual write.**
  - `movie_slots`: `StoredSlotDto.of` stamps `listingKey` from the row itself, so every slot
    write carries it, including the merge move.
  - `screenings`: a row is now `ListedShowtimes(showtimes, listingKey)`.
    `ScreeningsSplit.screeningsOf` / `slotOps` give each row its slot's key. A merge
    (`SideCollectionMove`) carries the key it had. The whole-record write compares keys too,
    but an ordinary re-scrape of a resolved film reaches the store as the per-slot patch
    (`updateIfPresent`), which writes a row only when its showtimes move. So the patch also
    RESTAMPS (`ScreeningsSplit.writesFor` → `ScreeningsRepository.restampSlot`): a listing whose
    key moves under unchanged showtimes (a page-less venue correcting its year, a venue moving
    from Filmweb to its own-site scraper) has its row's `listingKey` `$set` in place, showtimes
    untouched, since the patch's records may be stripped for the cache.
  - Serving reads (`findForFilmChecked`, `findAll`) are unchanged.
- **Guards.**
  - `ListingKeyDualWriteIntegrationSpec` (itAll, raw documents) checks each repository write
    path: the upsert (the landing, the fold's completion, a re-key's retitle), the per-slot
    patch, a key change, and the merge move. It then boots the PL hard-cluster corpus through
    the whole pipeline and checks that every slot and screenings row carries its slot's key.
    With the stamp removed, both tests fail.
  - `ListingKeyWritePathLintSpec` keeps new write paths on the factories. Rows are built only
    by `StoredSlotDto.of` / `StoredScreeningsDto.of`. Screenings payloads are built only in the
    split. The side collections are written only by their repositories. Run against the
    pre-change `SlotsRepository`, the lint fails.
- **Backfill.** `scripts.ListingKeyBackfill` (worker Test).
  - The plan is pure and tested (`ListingKeyBackfillSpec`).
  - It is a DRY RUN by default. `--apply` makes conditional `$set` writes, each only if the row
    still holds the key the scan read. `--export <dir>` writes each film's key set and the
    collision list.
  - Run it per country, only **after** the dual write is deployed. A pre-phase-4 worker
    rewrites rows whole and would drop the field. Each stamped row re-projects its film once.
- **ID seeding.** `services.identity.IdSeeding` runs `IdAssigner` with today's films as the
  previous assignment, then names the review list (`IdSeedingSpec`, including order
  independence).
  - Today's FilmIds are strings, so they are ranked onto the counter largest film first: on a
    contested cluster, the film more showtimes hang off keeps its id.
  - `IdentitySeedingIntegrationSpec` (opt-in: `KINOWO_IDENTITY_SEED_FILMS` plus the full-corpus
    settings) measures it.

### 16.2 Backfill, measured read-only on prod (2026-09-26 12:25)

| | movie_slots rows | to stamp | no venue listing | screenings rows | to stamp | no keyed slot | listing-key collisions |
|---|---|---|---|---|---|---|---|
| PL | 12,458 | 10,049 | 2,409 | 10,046 | 10,046 | 0 | **0** |
| UK | 33,370 | 30,244 | 3,126 | 30,244 | 30,244 | 0 | **0** |
| DE | 23,286 | 19,862 | 3,424 | 19,849 | 19,844 | 5 | **0** |
| US | 106,354 | 101,860 | 4,494 | 101,860 | 101,860 | 0 | **0** |
| ES | 5,388 | 4,937 | 451 | 4,937 | 4,937 | 0 | **0** |

- No stored slot shares a listing key with another, in any country.
- The Belle / Planet of the Apes class (two listings folded into one slot) cannot be seen from
  stored slots. `ListingKeyCorpusSpec` covers it on the corpora, and the fold hides no film
  pair since `venueCreditsApart`.
- The 5 DE rows are July leftovers under the pre-rename wire key `Cineworld␟…` (`backrooms`,
  `rose`, `spaceballs`, `supergirl`, `vaiana`). They now resolve to `CineworldChain`, and
  their showtimes are past. They are cleanup candidates, and are left unstamped.

### 16.3 ID seeding review (today's prod films × resolver clusters, recording run 36224654409)

| | films | clusters | keep id | no cluster | merged away | split | fresh (film went elsewhere) | fresh (no prod film) | today's keys in corpus | listings the fold hides |
|---|---|---|---|---|---|---|---|---|---|---|
| PL | 1,110 | 1,314 | 1,085 | 3 | 22 | 102 | 221 | 8 | 99.5% | 73 |
| UK | 1,515 | 1,563 | 1,503 | 1 | 11 | 43 | 45 | 15 | 99.6% | 0 |
| DE | 1,685 | 1,680 | 1,647 | 31 | 7 | 13 | 13 | 20 | 98.6% | 0 |
| US | 2,280 | 2,339 | 2,262 | 11 | 7 | 57 | 73 | 4 | 99.4% | 0 |
| ES | 233 | 236 | 230 | 2 | 1 | 4 | 4 | 2 | 99.3% | 0 |

The lists, with 20 examples each, are in `docs/design/identity-seeding/seeding-<cc>.txt`.

- The gate check passes on all five: every film keeps its id or is on the list.
- "No cluster" films are listings the corpus (recorded at 06:50) no longer holds. By 12:25 they
  were scraped (for example, a one-off PL event).
- The "split" and "fresh (film went elsewhere)" rows are mostly the resolver's under-merge that
  §15.5 measured as coverage. The largest PL example is `lalka|2026` (608 listings), cut into
  393 + 51 ("Kino Kobiet") + 50 (Sa…) + decorated spellings "LALKA 2D PL". Also: the Ukrainian
  dubs of "Resident Evil", and every "DKF: …" / "Klub Konesera: …" banner listing.
- "Merged away" is mostly the resolver joining a decorated one-listing row to its film. That is
  right: "Carmen | metropolitan opera", "Camille i kameleon - zestaw", and "Potyag Chervona ruta
  - UA" (18 listings) onto `pociagczerwonaruta|2026`.

Seeding this assignment today would move listings off their current URL for PL 221 clusters and
retire 22 PL film ids. The other countries: UK 45 / 11, DE 13 / 7, US 73 / 7, ES 4 / 1.

### 16.4 What remains before dual READS

1. Deploy the dual write, then run `ListingKeyBackfill --apply` per country (ES → DE → UK → US
   → PL). Re-run the dry run: "to stamp" must be 0.
2. A shadow read, which is §10's phase-2 acceptance. For every listing, the rows found by
   `listingKey` must equal the rows found by the slot key. It is not built. It needs a
   `listingKey` index on both collections, and a gauge or alert for unstamped rows.
3. **The slot fold hides listings.** `ScrapeListing.prepare` folds a venue's same-film rows into
   one slot, which stores only the representative listing's key. In PL, 73 raw listings sit
   behind another listing's slot. A read by their key finds nothing until slots are one per
   listing: the fold moves into the projection's display merge (§4).
4. Resolver coverage (§15.5). Seeding now would re-id 221 PL clusters split off `lalka`,
   `obcy`, `tony` and similar. The split/fresh columns are the measure to drive to near zero
   before any FilmId is assigned by overlap.
5. A persistent FilmId map. `IdAssigner` works over `Long` counters, and today's ids are
   strings. The seeding needs a stored string ↔ counter map, or `IdAssigner` over opaque ids,
   before it can write.
6. `web_screenings` is not keyed. A `CityScreening` merges a venue's slots, so phase 5's
   projection writes it keyed `(FilmId, ListingKey)`.
7. Clean up the 5 stale DE `Cineworld␟…` rows.

Hardcoding added: none. The chain-slot exclusion reads `Cinema.all` membership, the model's own
venue roster. The seeding's largest-film-first rank is a rule over the data, not a constant.

### 16.5 Dual-read prerequisites (2026-09-26, branch `identity-phase4-dualread`)

Still invisible to what production serves: no serving path reads `listingKey`, the read-model
field or the FilmId map, and no FilmId changes. Status of §16.4:

- **Index (item 2).** `SlotKeyed.ensureIndexes` builds `filmId` and `listingKey` on `movie_slots`
  and `screenings` at the repositories' first use. `ListingKeyDualWriteIntegrationSpec` asserts a
  read by one listing's key is an index scan (it reads COLLSCAN with the index removed). The read
  itself is `ListingKeyedRows.rowIdsForListingKeyChecked`, beside `rowListingKeysChecked`
  (every row id with its stamp), on both Mongo and in-memory stores (`SlotsRepositoryContractSpec`).
- **Unstamped rows (item 1's gate).** *(Removed in ea3d56300 with the census, once every row was
  stamped by construction; the gauge below no longer exists.)* `UnstampedListingCensus` published
  `kinowo_worker_listing_key_unstamped_rows{country,collection}` hourly. It counts venue rows with
  no `listingKey`. The exemptions are `ListingKey.isVenueRow`: enrichment slots, chain network
  detail slots, retired venues. It must read 0 per country after the backfill. It is charted on
  the worker-diagnostics dashboard. No alert yet: before the backfill it is ~10k per country by
  design. Add one (above 0 for a day) once every country has been backfilled.
- **Shadow read (item 2).** *(Removed in ea3d56300, with its gauge and switches.)*
  `services.identity.ListingKeyShadowRead` sampled
  `KINOWO_LISTING_KEY_SHADOW_SAMPLE` (default 500) venue slot rows an hour. It resolves each one
  by slot key and by `listingKey` in both collections. It publishes
  `kinowo_worker_listing_key_shadow_read_rows{country,outcome=agree|slots_disagree|screenings_disagree|unread}`
  and logs the first 10 disagreements with their keys. It is **off by default**
  (`KINOWO_LISTING_KEY_SHADOW_READ`, wired in `MetricsWiring`). Over the PL hard clusters after
  the whole pipeline, every venue slot row agrees (the teeth: one unset stamp is reported by both
  the shadow read and the census).
- **`web_screenings` (item 6).** `CityScreening.listingKeys` holds the sorted keys of every slot a
  row unions, derived as the side rows are stamped. Nothing reads it. It is derivation
  `e90186e6b0473c75` (Full), so every worker re-projects its corpus once after the deploy. On the
  fixture corpus all 4,784 rows carry a key, and none unions two.
- **FilmId map (item 5).** `FilmIdCounters` holds the rules: injective both ways, append-only,
  unmapped films numbered after the largest counter, largest film first. The stores are
  `MongoFilmIdCounterStore` (`identity_film_ids`, unique `counter`) and
  `InMemoryFilmIdCounterStore`, both held to `FilmIdCounterStoreContractSpec`.
  `IdSeeding.review` takes the stored map, so a film seeded earlier keeps its counter, and with it
  any contested cluster. `scripts.FilmIdCounterSeed` is a dry run by default and builds its index
  only on `--apply`. The dry run against prod (read-only, 2026-09-26) found an empty map, with
  1,203 PL / 1,598 UK / 1,861 DE / 2,275 US / 239 ES films to add.
- **The listings the fold hides (item 3): a phase-5 item, not fixed here.** `ListingKeyCorpusSpec`
  measures them on the recorded full PL corpus: 73 listings at 42 venues, and 0 in the other
  countries' checked-in corpora.
  - What differs: page and raw title for 39, the page alone for 31, and raw title plus
    year/directors for 3 (an uncredited row beside a credited one).
  - Every one is a format edition with its own page (2D/3D, dubbing/napisy, LEKTOR, Helios
    RePlay editions). `ScrapeListing.prepare` unions it into one slot whose representative
    carries another edition's page and title.
  - The spec asserts each one is the same film as its slot. So hiding it loses a key, never
    showtimes or identity.
  - A generic fix exists without a per-title rule: the slot carries the set of listing keys it
    folded, as a multikey field. It is not done here. It changes `CinemaMovie` / `SourceData` and
    every landing path, and phase 5 removes the need: one slot per listing, with the fold moved
    into the projection's display merge (§4).
  - Until then a dual read must treat "not found by key" for these 73 as expected, or read the
    representative's slot.

Still blocking dual reads:

1. Deploy, then run `ListingKeyBackfill --apply` per country, until the unstamped gauge reads 0.
2. Turn the shadow read on per country, until `agree` equals the sample for a week.
3. Phase 5's one slot per listing, for the fold-hidden listings.
4. Apply `FilmIdCounterSeed` (parent), and resolver coverage (§15.5) before any id is assigned by
   overlap.
5. Remove the 5 stale DE rows.

---

## 17. Phase 1 (§8): the shadow run in production

> **Historical.** The shadow run (`ShadowIdentityReaper`, `ShadowRunStore`, `identity_shadow_*`,
> `KINOWO_IDENTITY_SHADOW`) was removed in ea3d56300; only its lookup fill (§19) survives.

### 17.1 What runs

`ShadowIdentityReaper` (worker, `services.identity`) runs on its own cluster-claimed schedule
(`WorkerWiring.identityShadowSchedule`, a `ClaimedPeriodicTask` shared in shape with the settle's:
every `KINOWO_IDENTITY_SHADOW_INTERVAL_SECONDS`, 30 min, first 5 min after boot). It first rode the
settle tick, which made a newly switched-on country wait for the next settle slot and coupled a
self-heal near-no-op to it. Each tick:

- **Listings**: every listing of the scrape archive's latest scrape per live venue (`Listing.corpus`,
  the same function the offline harness and the recording sweep use).
- **Lookups**: `StoredTmdbLookups` (`WorkerWiring.storedLookups`) — TMDB and IMDb answers from the
  model's normalized TMDB store (`TmdbStore`), venue details from `venue_pages` (`VenuePageIndex`).
  There is no network beneath it. A question the store cannot answer is a gap: `Unknown`, counted.
  (Until 2026-09-30 it read the observation store, §9a.) Since the incremental model, a tick no longer
  resolves at all: it diffs the model's current resolution (`ShadowIdentityReaper.modelled`).
- **Pins**: `identity_pins`, through `ListingConstraints.pinned`.
- **Diff** (`ShadowDiff`): each cluster against the pipeline's films of the same listings (`StoredFilmSlots`,
  by slot — the rule the offline harness uses): `identical`, `split`, `merged`, `moved`; a family whose
  clusters are not all identical is itemised.
- **Writes**: `identity_shadow_decisions` (a document per cluster) and `identity_shadow_diff` (per
  differing family), one run replacing the previous whole, each document stamped `expireAt` = run +
  `WorkerWiring.ShadowRetentionWindow` (twice the longest re-ask period: 8 days), deleted by a TTL
  index the worker reconciles. `ShadowRunStore`
  owns every rule over a Mongo and an in-memory backend (`ShadowRunStoreBehaviour` runs both).
- **Reads**: `/admin/identity` reads the latest run through `ShadowDecisions`. Its verdicts (the
  low-confidence cut's input, §13.3) are the clusters the pipeline settles: identical = right; the same
  listings on another film = wrong; splits, merges and "no film" are not verdicts.
- **Gauges**: `kinowo_worker_identity_shadow_films{country,relation}`,
  `kinowo_worker_identity_family_crossings{country}` (a crossing refuses the resolve; the previous run
  stays), `kinowo_worker_identity_resolve_seconds{country}`; charted on worker-diagnostics. No series
  while a country's run is off.

**Switches** (staged-migration, read per worker process, off by default):
`KINOWO_IDENTITY_SHADOW` (`ProcessConfiguration.identityShadow`, both since retired) wired the run;
`KINOWO_IDENTITY_SHADOW_LOOKUPS` (`LookupFill`) fills the TMDB store it reads; with the fill off it
reads what the pipeline's own lookups filed there (`identityLookupFetch`).

### 17.2 Proof

- `ShadowIdentityReaperIntegrationSpec` (itAll; full corpora with `KINOWO_IDENTITY_FULL`): the offline
  resolve over the recorded answers, every answer filed by the production capture, then one reaper tick
  over that store alone. The persisted decisions equal the offline resolver's; the corpus fetch sees zero
  requests during the tick; no crossing.
- `ObservationCaptureEndToEndSpec` (removed with the observation store, 2026-09-30): the recorded Poznań
  corpus booted with capture and the shadow run on, a tick after the boot: `expected-schedules.txt` and the
  read-model snapshot unchanged, zero requests.
- Found on the way: the offline harness counted each replay gap once per distinct request, so a gap met
  a second time read as the replay's empty answer (`Known(Nil)`); it now counts every gap met.

### 17.3 Measured (2026-09-26)

| corpus | listings | clusters (identical / split / merged / moved) | tick wall | CPU | allocated | Mongo (decisions + diff) |
|---|---|---|---|---|---|---|
| hc-pl | 147 | 49 (12 / 33 / 2 / 2) | 1.1 s | 0.6 s | 579 MB | 0.13 MB |
| hc-uk | 78 | 24 (16 / 0 / 1 / 7) | 0.3 s | 0.2 s | 191 MB | 0.05 MB |
| hc-de | 45 | 11 (8 / 0 / 0 / 3) | 0.2 s | 0.0 s | 33 MB | 0.01 MB |
| hc-us | 107 | 36 (17 / 8 / 0 / 11) | 0.3 s | 0.1 s | 121 MB | 0.06 MB |
| hc-es | 44 | 9 (7 / 0 / 0 / 2) | 0.2 s | 0.0 s | 43 MB | 0.01 MB |
| full-pl | 10,135 | 1,314 (1,086 / 76 / 152 / 0) | 2.5 s | 2.2 s | 1,887 MB | 5.7 MB |
| full-uk | 30,302 | 1,563 (1,481 / 7 / 75 / 0) | 1.0 s | 0.7 s | 1,007 MB | 8.8 MB |
| full-de | 19,674 | 1,680 (1,673 / 0 / 7 / 0) | 0.6 s | 0.4 s | 768 MB | 3.3 MB |
| full-es | 4,909 | 236 (235 / 0 / 1 / 0) | 0.4 s | 0.1 s | 155 MB | 0.8 MB |

**Correction (§19):** the full-corpus rows above were measured on a replay that silently answered
nothing (a symlinked fixture root failed `FakeHttpFetch`'s case-exact check, fixed since), so the
pipeline resolved no film and the resolver had little to read. Re-measured on the real trees: a
full-es tick 3.4 s wall, 3.2 s CPU, 8.4 GB allocated, 12,357 observations read (113 MB uncompressed);
full-de 15.2 s, 14.6 s CPU, 36.9 GB allocated, 70,061 observations (489 MB uncompressed). The
allocation is transient (bodies are parsed and dropped), but against a 448m (ES) / 640m (DE) heap the
per-tick peak is worth watching (`kinowo_worker_identity_resolve_seconds`, the JVM heap panels). The
equality with the offline resolver and the zero requests hold on the real trees too.

Decisions equal the offline resolver's and zero requests on all nine (recorder run 36153174348's
trees for the full corpora). "Allocated" is garbage, not retained heap: the run keeps nothing between
ticks but the Mongo documents. Mongo is the uncompressed BSON `size` of one run (a run replaces the
last). The tick above excludes the Mongo reads of the observations, one per lookup (full-es: ~1,100
reads and as many `expireAt` renewals per 30-minute tick).

**What production will see**: over the capture of the pipeline's OWN lookups (the e2e Poznań corpus),
4,800 listings gave 723 clusters (527 identical, 96 split, 55 merged, 45 moved), 337 matched, and 4,559
lookups the capture never observed. The resolver's yearless searches, director walks and candidate
records are mostly questions the pipeline never asks, and the shadow run asks no service, so in
production most nodes stay `Unknown` until those questions are observed. The diff then measures the
resolver on the pipeline's evidence, not its own.

---

## 18. Programme phase 5: per-country cutover (2026-09-26, branch `identity-phase5`)

> **Historical.** Every country took the switch, and ea3d56300 then removed it
> (`KINOWO_IDENTITY_CUTOVER`, `IdentityCutoverCountries`): the projection is the only path.
> The wiring is `IdentityProjectionWiring` and the metrics `IdentityProjectionGauges` since 2026-10-18 (named
> `IdentityCutoverWiring` / `IdentityCutoverMetrics` below); the `kinowo_worker_identity_cutover_*` series keep their names.

Built and tested, then switched on country by country. Its runbook was deleted with the switch; it is
in git history before the 2026-10-18 docs prune.

### 18.1 What landed

- **The switch.** `KINOWO_IDENTITY_CUTOVER` (`ProcessConfiguration.identityCutover`, a typed
  `IdentityCutoverCountries`), read only by `modules.wiring.IdentityCutoverWiring`. Off, every
  country is wired as before; on, the scrape runner's sink, the settle tick, the task handlers and
  the reapers started are the projection's.
- **The evidence.** `ListingIntake` (common, pure): the landing's scrape-health rules (empty,
  fallback, rewire, depth, breadth) decide a venue's ACCEPTED listing instead of which slots to
  write. `IdentityListingIntake` keeps it in `identity_listings` (the archive's shape and rules),
  reading `cinema_scrapes`' last listing for a venue it has none for — how a cutover starts.
- **The projection.** `IdentityProjectionPlan` (common, pure) and `IdentityProjection` (worker):
  1. stored films → listing sets (the slot's own `ListingKey`, else `StoredFilmSlots`), numbered
     through `identity_film_ids` (`FilmIdCounters.covering`: a legacy `title|year` id keeps its
     counter);
  2. the resolver's clusters, one per TMDB film (`movies`' unique `tmdbId`), get ids by overlap
     (`IdAssigner`); a fresh id is minted as today (`FilmId.fresh`) and appended to the map;
  3. each film's slots are its listings' rows unioned per slot (`ScrapeListing.prepare`, the
     extracted `CinemaSlotBuilder`), every showtime kept (P4), over the previous film's
     enrichment when the TMDB film is unchanged and over none when it changed; a cluster matching
     no film is concluded (`tmdbAttempt` "identity-resolver");
  4. `ProjectionGuard` (§11): refused if > 2% of cards or > 0.5% of upcoming showtimes would go,
     for 3 projections running;
  5. a film new to its TMDB id gets its details BY ID (`MovieService.withFilmDetails`, shared with
     `refillTmdbSlot`), then title / year / key; two films of one title and year are
     `title|year` (older) and `title~<counter>|year`;
  6. only changed films are written, through `MovieCache.writeProjected` / `retireProjected` (no
     identity gate; the unique indexes decide write order), and a film whose TMDB answer changed
     is announced to IMDb-id recovery and ratings (`announceResolvedNewMovie`).
- **Lookups.** `StoredFirstLookups` (`WorkerWiring.cutoverLookups`): the shadow's `StoredTmdbLookups`
  first, and a TMDB or IMDb question the store cannot answer asked live by `TmdbIdentityLookups` through
  `identityLookupFetch`, which files the answer into the store. (Built as `CutoverIdentityLookups` over the
  observation store; replaced 2026-09-30.) The agreement stage's fill reads through the same lookups: its resolve
  of a cluster alone asks searches the whole-corpus resolve never did, and read from the store alone those were gaps
  nothing asked — a verdict decided with its fill unread was kept, and stood once TMDB had answered (PL "Lalka (Dolly)"
  ×5, right → unmatched, 2026-10-07). A fill that meets a TMDB gap now keeps no verdict: the cluster is resolved again
  on the next pass.
- **Metrics** (`IdentityCutoverMetrics`, charted on worker-diagnostics):
  `kinowo_worker_identity_cutover_films|listings{country,path}`,
  `kinowo_worker_identity_regroupings_total{country,kind}`, `kinowo_worker_identity_projection_refusals_total`,
  `kinowo_worker_identity_projection_seconds`.

### 18.2 Proof

- Switch off: `FilmScheduleEndToEndSpec` (`expected-schedules.txt`, the read-model snapshot) and the
  page snapshots unchanged.
- `IdentityCutoverEndToEndSpec` (e2e): the recorded Poznań corpus with Poland cut over — 4,802
  listings → 720 films (342 matched), 955 cards served, ratings fetched; P3, P4; a projection over
  its own output writes nothing (P2). It found two P2 breaks on the way (the details builder
  dropped `searchTitle`; the canary compared resolver clusters instead of stored films).
- `IdentityCutoverIntegrationSpec` (itAll), all five hard-cluster corpora cut over: P1 (two orders,
  ids included; half-then-full arrival, same films), P2, P3, P4, the switch-over keeping every id
  `IdAssigner` gives the old path's films, and switching back serving every showtime.

| hard clusters | listings | films (matched) | old path → projection: ids kept, regroupings (merge, split, move, fresh, retire) | canary identical / split / merged / moved |
|---|---|---|---|---|
| ES | 44 | 9 (9) | 9 → 9: 9, (0, 0, 0, 0, 0) | 9 / 0 / 0 / 0 |
| DE | 45 | 11 (10) | 11 → 11: 11, (0, 0, 0, 0, 0) | 11 / 0 / 0 / 0 |
| UK | 78 | 24 (13) | 25 → 24: 24, (1, 0, 5, 0, 1) | 21 / 0 / 1 / 2 |
| US | 107 | 36 (25) | 31 → 36: 31, (0, 3, 6, 5, 0) | 26 / 8 / 0 / 2 |
| PL | 147 | 49 (19) | 24 → 49: 23, (2, 7, 32, 26, 1) | 13 / 33 / 2 / 1 |

Hardcoding added: none in the identity decision. `ProjectionGuard`'s 2% / 0.5% are §11's rollout
thresholds, its grace the scrape guards' own constant.

### 18.3 The scoped projection (2026-10-04)

Every projection above re-derived the whole corpus — on worker-us ~10 CPU-s each five minutes (JFR, 2026-10-04:
draft ~3.4 s, the writes' whole-film `screenings`/`movie_slots` reads ~2.2 s, their change-stream echo ~1.4 s) for the (probe: JFR profile of worker-us over five minutes (jcmd <pid> JFR.start), base: not yet measured)
~200 venue rows and ~40 films a tick moves. A projection now drafts, compares and writes only the films its changes
reach, and the result is the whole projection's, film for film:

- **What moved** comes from `LiveProjectionIndex`, the index (`ProjectionIndex`: listings by key, each listing's previous
  film, each film's listings, the clusters) kept between projections and moved only where its inputs moved — a venue
  whose listing is another object (the intake keeps an unscraped venue's), a listing taken up or let go by the model, a
  decision that is another object (the model keeps an unmoved family's), a stored film changed by another writer. What
  it moved is the tick's change set; nothing is diffed whole. Its own writes are applied to it, so a film it wrote is
  moved next time only if another writer moved it — or if the store, as written, does not put a written listing on the
  film it was written into (below).
- **The scope** (`ProjectionScope.close`) closes the changes over everything one film's draft reads of another's: a
  listing's previous film, a film's listings, a cluster's listings (a cluster is every listing of its TMDB film), and —
  after titling — every stored film under one of the scope's plain title keys, new, old or freed by a film another
  writer deleted (the older film keeps `title|year`). Plus, every tick, the stored films a whole projection would
  change whatever moved: one no listing is on, one whose TMDB details are missing.
- **The draft** (`IdentityProjectionPlan.draftOf`) is the same code over the scope; `FilmShapes` keeps each film as last
  drafted, so a film drafted again with the same listings rebuilds only its venues whose listings, previous films or
  those films' slots there moved.
- **The writes**: a kept film under its key is written as a patch of what moved (`MovieCache.patchProjected` →
  `updateIfPresent`), never read back whole. The hourly projection of the whole corpus writes changed films whole.
- **The reconciliation**: every 12th projection is of the whole corpus (`IdentityProjection.ScopedBetweenWhole`), and
  counts every film it changed that the scope its changes gave it would have missed:
  `kinowo_worker_identity_projection_drift_total{country}`, 0 always; anything else is named in the log
  (`identity projection drift`).

**Proof.** `ScopedProjectionEquivalenceSpec`: two worlds take the same scrapes, decisions, TMDB details and outside writes
(ratings, a network slot, `detailPending`, a venue slot's year and director, TMDB's title, TMDB's details deleted, a stray
film, a film deleted), restarts and shrink-guard refusals; one projects scopes, the other the whole corpus every tick.
After every tick their stores (every field, every showtime), FilmId maps, announcements, refusals and reported metrics
are equal, the kept index equals the index built afresh, and the whole world's drift is 0 — 6,000 runs of 24 ticks.
Every coupling and change rule was dropped in turn (mutation runs); each drop fails the spec, and the couplings it could
not fail were shown redundant and removed. `ProjectedPatchCheck` (in memory and on Mongo): a patch stores exactly what
the whole write stores, and reads neither the film's screenings nor its slots.

**Found on the way, both in the whole projection too.** `MovieRecord.prioritized` read equal-priority slots in the
slot map's insertion order, so a film's year — and key — could flip with how its record was assembled (fixed: name
order; 0 stored films re-keyed). And a slot built for a listing carries detail (a director) forward from its prior,
which is part of the slot's own `ListingKey`: the next projection no longer finds the listing on the film it was
written into, and its cluster gets a fresh film — every tick. Prod's steady `retired-by-overlap` removals are this; it
is still to be fixed (the slot's listing key must not read carried fields), and the scoped projection reproduces it
exactly rather than hide it.

---

### 18.4 Projecting as the model takes the scrapes in (2026-10-04)

The scoped projection still ran on the five-minute period, so a scrape reached its films up to five minutes later and
each country's projection work landed in one burst. Now the identity model tells a `EventTrigger` of every drain
that moved a venue's listings or re-decided a family (`ModelBatch.moved`), and the trigger runs `tickChanged` once that
burst is 30 s quiet, never more than 2 min after its first drain (the read model's change debounce,
`MovieChangeStream.Debounce.Worker`). A run on scrapes:

- reads its listings with `IdentityListingIntake.projectedChanged`: only the venues the intake took a scrape of since its
  last read (and a venue now another roster object, or one it holds nothing of) — no archive's stamps. What another
  process filed is read by the next periodic projection, as before;
- projects the scope those changes close over, exactly as a periodic scoped projection does, and writes the same;
- records no slot fingerprints and never reconciles: both stay with the periodic projection, whose count of scoped
  projections between two whole ones it does not advance — the hourly reconcile stays hourly;
- waits for the first periodic projection after a boot, which is of the whole corpus and keeps its place off the boot.

**Proof.** `ScopedProjectionEquivalenceSpec` projects its scoped world by `tickChanged` on about half its ticks (by
`tick` otherwise, and whenever none has run yet); every store, FilmId map and metric still equals the whole world's.
`IdentityListingIntakeProjectedSpec` holds `projectedChanged` to reading only the venues taken, and `EventTriggerSpec`
the debounce.

**No five-minute period (2026-10-04, later).** The periodic projection is gone: the clock runs only the whole corpus's
reconciliation, every `IdentityProjection.ReconcileEvery` (an hour) from an hour after boot, which also reads the archives'
stamps and records the slot fingerprints. The boot's first projection runs the moment the identity model is taken up
(`IdentityModelService.takenUp`, a retried take-up's too), on the trigger's scheduler and behind no claim.
Everything else runs on scrapes. What the period used to come back for, the trigger does: a projection that did not
settle (`IdentityProjection.settled`: refused, failed, a write declined, a written film's TMDB details still missing) runs
again after a backoff of 1 min doubling to 15 (`EventTrigger.retry`), and one with nothing written to build on
projects the whole corpus. A stored film another writer changed is projected on that change too: the cache tells the trigger of every film a write other than the projection's own moved (`MovieCache.onChanged`), including another process's through the change stream, but never of the projection's writes or their echo.

## 19. The shadow run's paced live lookup fill

§17's shadow run answers only from the model's TMDB store, and most of the resolver's questions (yearless
searches, director walks, candidate records) are ones the pipeline never asks: over the Poznań
capture, 4,559 lookups were unobserved and 337 of 723 clusters matched.

`LookupFill` (worker, `services.identity.adapters`) closes that gap. On its own cluster-claimed
schedule (`WorkerWiring.identityLookupRefreshSchedule`, the `identity-lookup-refresh` task, every
`KINOWO_IDENTITY_SHADOW_INTERVAL_SECONDS`, default 30 minutes), on its own daemon thread, one round
at a time:

- it asks the identity model's gaps (`IncrementalResolver.gaps`: the questions its nodes asked that the
  store cannot answer, and the film records it lacks), so the questions are exactly the resolver's own
  (`CandidateQueries`) — no second list, and no walk of every listing's questions per round; a record
  a newly answered search names is the model's gap after its next drain, and the next round's question;
- each TMDB or IMDb-suggestion question the store cannot answer is asked live through a
  `LookupFillLiveFetch` over `enrichmentFetch`, the pipeline's own lookup chain (its 429 gate, breaker
  and meters), and the answer is normalized (`TmdbNormalizer`) into the model's TMDB store
  (`TmdbStore`) ONLY. No pipeline cache or row is written; dedupe is the store's question key;
- at most `KINOWO_IDENTITY_SHADOW_LOOKUP_RATE` asks a minute (default 60, ~2% of TMDB's ~50 req/s), (probe: grep -rn KINOWO_IDENTITY_SHADOW_LOOKUP_RATE worker/src/main against .claude/skills/external-api-rate-limits/SKILL.md (TMDB's limit), base: not yet measured)
  one per pace, up to rate × settle interval per round; the rest is deferred to the next round;
- the first overload (429, 5xx, open breaker, network failure) ends the round, and the next runs
  at half the rate, doubling back after each clean round;
- venue detail pages are NOT asked: the pipeline's detail refresh fetches every listing's page on
  its own cadence and the model reads them from `venue_pages` (`VenuePageIndex`), while a shadow fetch
  would write the pipeline's `detailCache-*`.

Gauge: `kinowo_worker_identity_shadow_lookups{country,outcome=asked|answered|failed|deferred|rate}`,
last round. Always on: the `KINOWO_IDENTITY_SHADOW_LOOKUPS` / `KINOWO_IDENTITY_SHADOW` switches it
had while it fed the shadow run went with it.

**The pipeline is never delayed beyond the cap.** TMDB is unpaced here, so the fill competes only
through the shared 429 gate, which it stops feeding at its first overload. On a paced host, each
shadow ask costs the pipeline at most one interval (`LookupFillSpec` simulates a shared pacer
at full pipeline load). `ObservationCaptureEndToEndSpec` (removed with the observation store) ran a tick,
a round and a tick with every switch on: `expected-schedules.txt` and the read-model snapshot unchanged.

### 19.1 Measured (2026-09-26, recorder run 36153174348's trees, the replay as the live service)

The pipeline boots with the capture on (the store holds exactly its own lookups, as production's
would), then shadow ticks and fill rounds alternate at the default cap (60/min, 1,800 a 30-min round):

| corpus | gaps after the pipeline's capture | asked to converge | rounds (hours at the cap) | asks per listing | matched clusters |
|---|---|---|---|---|---|
| full-es | 3,892 | 10,997 | 7 (3.5 h) | 2.24 | 223 → 225 of 233 |
| full-de | 24,441 | 60,573 | 34 (17 h) | 3.08 | 1,632 → 1,642 of 1,686 |
| hard clusters | 80–404 | 216–988 | 1 | 4.8–12.7 | e.g. hc-us 15 → 25 of 36 |

Gaps rise after the first round before they fall: each answered search names candidates whose
records are asked next. What is asked is almost entirely candidate records (`GET /3/movie/{id}`,
two requests per film), then filmographies and yearless searches; details and person searches are
single digits. No round failed or backed off.

Steady state: a new listing costs its asks once (ES ≈ 2.2, DE ≈ 3.1); a read renews an answer, so
nothing live is re-asked while it is needed. The daily volume is therefore asks-per-listing ×
new listings a day, bounded by the cap (86,400 a day at 60/min, ~2% of TMDB's ceiling). (probe: grep -rn KINOWO_IDENTITY_SHADOW_LOOKUP_RATE worker/src/main, base: not yet measured)

Mongo: the observations one DE tick reads are 70,061 (489 MB uncompressed; stored gzipped, ~4.5×
smaller, §9a); ES 12,357 (113 MB uncompressed).

### 19.2 Why there is no seeder of the pipeline's persisted answers

The shadow's gaps are the RESOLVER's questions, not answers the pipeline has and never re-fetches.
The Poznań e2e boots from an empty store with the capture on, so every request the pipeline makes
is observed — an upper bound on anything a seed of its persisted state could supply — and 4,559
questions stay unobserved: 3,982 candidate records, 512 yearless searches, 59 filmographies, 1
person search, 5 details. And what the pipeline persists is not the answers: `resolve_*` keeps
hint → id, the film rows keep parsed TMDB slots; only `detailCache-*` keeps raw bodies, and the
pipeline's own detail refresh re-observes those within a cycle. Seeding TMDB observations from
parsed slots would file bodies no service sent. The fill is what closes the gap.

### 19.3 TMDB's change lists, paced across the day (`TmdbChangesSweep`)

What the store holds is renewed from TMDB's change lists: a held film whose edits touch its record, and a held
person credited anew on any film, are fetched again (through `enrichmentFetch`: its 429 gate, breaker and
`HostPolicies`). Until 2026-10-23 the whole day's list was swept in one go by the first fill round after 00:00 UTC:
every changed film's `/movie/{id}/changes`, one after another, unpaced. Each of the five country workers ran at
~520 TMDB requests a minute for 15-65 minutes, all at once (`kinowo_worker_http_total{service="tmdb"}`, nights of
2026-10-20 to 2026-10-23), against 10-50 a minute the rest of the day.

The schedule now (`tmdb-changes-sweep`, a claimed task ticking once a minute, no longer part of the fill):

- **Phase:** each country's day starts at its own offset past 00:00 UTC, hashed from its code
  (`Schedule.forCountry`, `DueBoundary.hashedPhaseMillis`, as the scrape and share-card phases are). From then, the
  complete UTC days since the last one swept are the next window: one day normally, at most TMDB's 14 a query
  after downtime.
- **Pace:** a tick spends one minute's allowance: the window's change-list pages at 20 a minute, then its films at
  the window's rate, its films over 20 hours (`Schedule.spread`), at least 2 and at most 60 requests a minute. A
  day of ~5,000-6,000 edited films is ~5 requests a minute per country (~25 across the five), with the four hours
  left as slack before the next day's window opens.
- **Restarts and failures:** the window, its films and a cursor are persisted (`meta|changes-sweep-window`,
  `meta|changes-sweep-cursor` in `tmdb_queries`), the cursor after every film; a restart resumes at the next one.
  A refused request (429, 5xx, open breaker, network) ends the tick with the cursor on that film. The watermark
  (`meta|changes-swept-through`, the last day swept to its end) moves only once a window's last film is done, so no
  day is skipped and none is swept twice.
- **Catch-up:** a tick never spends more than a minute's allowance, whatever the downtime before it: a backlog is
  swept at its (higher, capped) rate for longer, never in a burst.
- **Freshness:** a day's edits are read from the day after, starting at the country's phase, and done within 20
  hours: at most ~2.8 days after the edit (it was ~1 day). TMDB's edits to a record are rare and slow-moving;
  a brand-new film, the staleness that matters, is the fill's renewals' (`QuestionRenewals`), unchanged.

## 20. The unified evidence model (phase 1, 2026-10-05: inventory, dataset, fit, measure)

Goal: every signal the resolver's model and the agreement stage after it read becomes a FEATURE of one learned model,
weighed by data, not by hand-set constants (`services.identity.agreement.UnifiedEvidence`, `UnifiedWeights`). Phase 1 changes no
production decision; it measures.

### 20.1 Inventory

Calibrated = fitted from data today (`identity-weights.json`, §14). Feature = a column of the unified model (§20.2).

| signal | definition | where | weight / threshold today | calibrated? | unified feature |
|---|---|---|---|---|---|
| title | listing title vs record title relation (exact/original/alternative/segment/fragment/overlap/none) | `IdentityMeasures` | LLR per category | yes | `model.logit` |
| originalTitle | listing's original title vs record | `IdentityMeasures` | LLR per category | yes | `model.logit` |
| year.delta, titleYear.delta, season.delta | published / title / season year vs record | `IdentityMeasures` | LLR per bin | yes | `model.logit` |
| director | credited director relation (same_person/different/missing); a listing with no director credit is credited by its title's surname (`creditedByTitle`), its search, or a director of the pool's films its own synopsis/cast text names whole (`creditedByText`: same_person for that film, never different for another -- synopses name stars who direct; not a person the title names; it weighs in the score only: the rules taking a film by its director at any probability, `directors-work`, `directors-title` and IMDb's director rung, read the listing's own credit, `Scored.ownCredit`) | `IdentityMeasures` | LLR per category | yes | `model.logit` |
| runtime.delta | listing-film: the venue's minutes less the closest film runtime (signed); listing-listing: minutes apart | `IdentityMeasures` | LLR per bin (listing-film peaked at 0, each side monotone) | yes | `model.logit` |
| country | listing vs record country | `IdentityMeasures` | LLR | yes | `model.logit` |
| search.rank, rivals, popularity.log2 | where/among what the search returned the film | `IdentityMeasures` (priors) | LLR per bin; spread ×`priorSpread` per family | yes | `model.logit` |
| venues.corroborating | venues of the family billing it | `IdentityMeasures` | LLR per bin (monotone rising) | yes | `model.logit` |
| isotonic map; showRatings cut 0.375; cannotLink cut 0.033 | log-odds → probability; accept / veto cuts | `IdentityCalibration` | learned | yes | `model.logit`, `model.deniedBySome` |
| learned cannot-links (28), evidence class (1) | conjunctions vetoing / crediting a pair | `identity-weights.json` | learned | yes | `model.deniedBySome` (denied by every node: no contender) |
| acceptance rules (13 alone, 3 pooled, season-production) | sole-work, exact/segment-top-hit, sole-result, dated-title; directors-work/-title; favoured/unrivalled-calibrated; imdb-suggested; house-production, season-record, relay-record, relay-director | `AcceptanceRuleTable` | rule order; `LeanMargin` 2.0, `BilledRuntime` 15, `RuntimeContradiction` | no | `rule.title`, `rule.director`, `rule.calibrated`, `rule.imdb`, `rule.stage`, `rule.pooled` |
| season / house production | record names the listing's season / house production | `Scored` | pre-empts the rules | no | `production.season`, `production.house` |
| double programme | a "+" joining two whole works, whatever a database holds (`MultiFilmBill.billsTwoWholeWorks`) | `Acceptance.billsSeveralWorks` | takes neither | no | — (the fill guards it as `bill.several`) |
| model lean / best candidate | `ResolverDecision.leaning` (≥2× runner-up) / `candidate` | `ResolverDecisions` | the agreement's TMDB vote | no | `model.lean`, `model.best` |
| family take (imdb, wiki, filmweb, metacritic, rt) | the resolver over the family's answers takes one film | `FamilyIdentification.verdict` | one vote each; `priorSpread` 1.5/0.5/0.5/1.0/1.5 (cross-validated) | spread only | `family.<f>.took` |
| family lean | best undenied ≥ `LeanMargin` × runner-up | `FamilyIdentification.leaningOf` | completes a quorum | no | `family.<f>.leans` |
| quorum | ≥3 supporting, +1 per dissenting family; a film is weighed only as a group of picks, so it always has a taker | `Agreement.agreed` | `Quorum` 3 | no | `agreement.quorum` (the rule's own verdict) |
| turned down | a family weighed it and leaned to another it does not contradict | `Agreement.supported` | veto | no | `family.turnedDown` |
| dissent | a family took another film the title names | `Agreement.agreed` | raises the quorum | no | `family.dissent` |
| listing facts | every dated, credited listing credits the record (same director, year ±1) | `Agreement.listingVotes` | +1 vote | no | `listing.facts` |
| listing runtime | every timed listing within `RuntimeSlack` 5 min | `Agreement.listingVotes` | +1 vote beside the facts | no | `listing.runtime` |
| contradicted by the listing | year >1 apart, or another Latin-script director | `Agreement.contradictedByTheListing` | veto | no | `listing.contradicts` |
| runs short | the venue's plausible feature runtime >`RuntimeShort` 10 min under every record runtime and over half the longest, no part billed, the film neither silent nor this year's; the refusal's reason kept on the verdict (`StoredVerdict.refused`) and explained | `Agreement.runsShort` | veto | no | `listing.runsShort` |
| dated apart | a year the title (its pieces naming the film, bracketed years out) bills >1 from the record, not an anniversary's; reason kept as above | `PosterEvidence.datingApart` | veto | no | `edition.apart` (the fill's broader `editionsApart`) |
| venues (wide billing) | ≥`WidelyBilled` 3 venues, the film this year or last | `Agreement.supported` | +1 vote | no | `venues.current` |
| title names it | the title is, or carries whole (≥4 letters), a record title | `Agreement.namesIt` | required | no | `title.namesIt` |
| another's own title | the title is another weighed film's original title, a translation of the agreed one | `Agreement.anothersOwnTitle` | veto when completed | no | `title.anothersOwn` |
| bills several / stage work | "+", double bill, two quoted titles / an opera or ballet (`StageWorks`) | `ListingShape.billsSeveral`, `stagesAWork` | veto | no | `bill.several`, `stage.work` |
| poster vote | the one candidate a venue poster matches within `VoteBits` 4, none vetoing | `PosterEvidence.vote` | takes the film | no | `poster.vote`, `poster.match` |
| poster near | nearest 5..`VetoMatchBits` 8 bits | `PosterEvidence` | — | no | `poster.near` |
| poster veto | another candidate ≤8 bits while this one >`VetoBits` 10 | `PosterEvidence.veto` | veto | no | `poster.otherMatches` |
| editions apart | listing and record number different editions | `PosterEvidence.editionsApart` | not compared | no | (input filter) |
| family question policy | first hit or a shared word, ≤`Records` 6; director searches IMDb/Wikidata only; Latin-only titles for RT/MC | `FamilyLookups` | — | no | (what is asked, not evidence) |
| same film across families | shared cross-id, else `equivalent` facts (year ±1, runtime ±2, director, shared title) | `Agreement.sameFilm` | — | no | (joins contenders) |
| learned decorations, decoration score, segment / token models | strip venue banners and formats from titles | `TitleDecorations` (the learners offline: `TitleDecorationsLearner`, `DecorationScore`, `DecorationSegments`, `DecorationTokens`) | learned | yes | upstream: search titles and the title relation |
| constraint edges | must-links by tier (pinned, film, sanitised title, search form, segment, catalogue id); cannot-links | `ConstraintEdges`, `ConstraintSolver` | tiers | cannot-links yes | upstream: the clusters |
| pins, fact (title) rules | curation; normaliser rules | `PinConstraints`, `TitleNormalizer` | hard | no | hard constraints, never weighed |
| pending (combined branch, not on main 2026-10-05) | relays' broadcast date, programme banners, venue-page facts, catalogue-id votes, Filmweb/Wikidata identities, double programmes | agreement | — | no | phase 2 |

Family ids (RT and Metacritic slugs, Filmweb ids) only IDENTIFY a family's film; no feature reads a URL slug.

### 20.2 Dataset

`integration.IdentityUnifiedDataset` (`def main`, a fixed pool of `--threads` cluster workers): for every cluster of the
recorded full corpora — the unmatched ones as the unmatched-cluster fixture holds them, with the agreement stage's
takes by `UnmatchedClusters.replay` — every CONTENDER (a TMDB candidate some node did not deny, or a film a family took
or leans to, joined across families and to TMDB by ids, else by facts) with every signal above. Offline: the families'
answers come from the fixture and prod's export (`KINOWO_IDENTITY_FAMILY_SEED`), posters from
`KINOWO_IDENTITY_POSTER_CACHE` only — nothing new is asked. Labels: HAND (`identity-judgements.tsv`, judged per
listing as the ratchet judges a take; the known wrong model takes, Teksańska masakra at JDK and Ktoś całkiem obcy, are
added there) and WEAK (the model's take on a matched cluster, its other contenders negative; left out where a venue
poster or a family names another film). The rows are checked in at
`test/resources/fixtures/identity-unified/training.tsv.gz` (25,251 contenders, 6,756 clusters; 1,551 hand, 22,661 weak).

### 20.3 Fit

`scripts.IdentityUnifiedFit`: an L2 (1.0) logistic regression, each weight held to its signal's direction
(`LogisticFit.fitSigned`, an active set, deterministic); five folds by VENUE; the cut is the lowest held-out best
contender above every held-out new-wrong take (by hand label) and every take moving today's film. Pinned in
`worker/src/test/resources/identity-unified-weights.json` (offline: nothing in production reads it); `IdentityUnifiedFitSpec` refits it from the checked-in rows.
Relearn: `CORPORA=… FIXTURES=… [FAMILY_SEED=…] [POSTER_CACHE=…] MONGODB_URI=<throwaway> scripts/identity-calibrate.sh --unified`. `--takes` re-emits the same
way and checks in only `takes.tsv.gz`, what `MatchedTakesLabelSpec` grades, leaving the fitted rows as they are.

### 20.4 Measured (2026-10-05, weights `unified-0773e56c`)

Held out: log-loss 0.012 (hand rows 0.124), accuracy 99.7% (hand 96.1%). Largest weights: rule.calibrated 7.1,
rule.title 5.9, rule.imdb 5.6, rule.director 4.2, rule.stage 3.6, family.imdb.took 2.7, family.filmweb.took 2.5,
production.season 2.4, poster.otherMatches −2.1, model.deniedBySome −1.5, poster.match and poster.vote 1.4 each,
agreement.quorum 0.9. Held at 0 by their direction: rule.pooled, family.turnedDown, family.dissent,
listing.runtime, title.anothersOwn, stage.work. Ablation (hand log-loss): dropping the family takes 0.124 → 0.144, the
model 0.136, the rules 0.133, the posters 0.127 (and 8 held-out wrong takes against 3); every other group ≤ 0.001.

Against today's stack: 0 switched listings; the ratchet's fixture 38 right / 0 wrong against today's 416 / 0; the whole
corpus loses 7,501 listings (UK 4,896, US 1,717, DE 432, PL 346, ES 110) and gains none. The cut (0.991) stands above
seven hand-wrong takes the linear model scores ≥ 0.93 (PL "Zamki na piasku" → 1972 "Sandcastles", "LALKA / DOLLY" →
2026 "Lalka", "Manon" → 1949, "Obcy w domu"; UK RBO "Tosca" → the 2025/26 record; DE André Rieu → "Tage wie diese";
US "MetOpera: Rigoletto" → the Royal Opera's), which the stack's conjunctions (quorum AND no turn-down AND the title
guards) refuse and a sum of independent weights does not. Verdict: as one argmax-and-cut decision the unified model is
not yet a replacement, and the agreement stage is redundant for nothing; phase 2 wires the learned weights in as
explained, measured evidence beside the rules, retiring a rule only where its replacement keeps these numbers.

### 20.5 The hybrid (phase 1b): guards hard, the score in place of the thresholds

`UnifiedEvidence.Guards` — several works billed, a double programme, a stage work, another film's own title, the venue's
year or director against it, a venue poster naming another candidate, a family turning it down — veto a contender
before it is scored (a film the model's own rules took passed the model's guards instead, as today; the learned
cannot-links already drop a film every node denies). The score (`identity-unified-hybrid-weights.json`, refitted on
the 15,465 guard-passing rows, monotone, venues held out) replaces the hand-set thresholds among the rest. A decision
explains itself as `UnifiedWeights.decision`: taken / vetoed by <guard> / not taken against the cut, the guards
passed, and every signal's weighted contribution.

Measured (2026-10-05): cut 0.992; 0 switched; the ratchet's fixture 27 right / 0 wrong against today's 416; the whole
corpus loses 7,621 listings (UK 4,925, US 1,762, DE 435, PL 390, ES 109), gains none. Of the unified model's six
held-out wrong takes ≥ 0.90, the guards veto three (PL "Manon", UK RBO "Tosca": stage work; PL "Obcy w domu": another's
own title); three pass every guard and still score ≥ 0.95: PL "Zamki na piasku" → "Sandcastles" (1972) (IMDb and
Filmweb take it, no TMDB record — today only `Quorum` 3 refuses it), PL "LALKA / DOLLY" → 2026 "Lalka" (IMDb takes
it, two families take another film — today the quorum raised per dissenting family refuses it; the monotone fit holds
`family.dissent` at 0, no data making it negative), DE "André Rieus Weihnachtskonzert 2026" → "Tage wie diese"
(`agreement.quorum` fires on it in the dataset though the stage's replay takes nothing — a discrepancy to trace before
phase 2). So the hybrid makes no hand-set constant redundant yet: `Quorum`, `Takers`, the per-dissent quorum rise,
`WidelyBilled` and the poster bits all still refuse takes the fitted score would make.

### 20.6 Combining the signals: strategies compared (phase 1c, on main 7383c96f8's agreement)

`scripts.IdentityUnifiedStrategies` runs every strategy on the same rows and bar (the ratchet's fixture by hand label;
the corpus switched / lost / gained against today; corrections of MODEL takes judged by hand labels only, the
unlabelled written to `test/resources/fixtures/identity-unmatched/review-candidates.tsv` for review). The rows now carry
the combined batch's signals too (`broadcast.take`, `listing.catalogue`, the venue-page facts in `listing.facts`, review
sites alone no agreement). Measured 2026-10-05 (the dataset's fixture counts 438 right today; the ratchet spec 444 — six
listings whose take is no contender of the dataset):

| strategy | ratchet right | wrong | switched | lost | gained | corrections right / wrong / unlabelled |
|---|---|---|---|---|---|---|
| today's cascade | 438 | 0 | 0 | 0 | 0 | 0 / 0 / 0 |
| greedy forward selection, in sample | 1,346 | 0 | 0 | 0 | 921 | 2 / 0 / 0 |
| greedy forward selection, held out by venue | 1,349 | 3 | 0 | 0 | 929 | 2 / 0 / 0 |
| likelihood ratios + precision cut | 205 | 0 | 0 | 748 | 1 | 0 / 0 / 0 |
| weighted majority vote + cut | 21 | 0 | 0 | 932 | 1 | 0 / 0 / 0 |
| stacking (monotone logistic, hand ×30) + cut | 1,262 | 24 | 6 | 122 | 1,038 | 1 / 0 / 611 |
| priority with vetoes + cut | 388 | 0 | 0 | 564 | 0 | 1 / 0 / 0 |
| boosted trees depth 3 + cut | 11 | 0 | 0 | 942 | 1 | 0 / 0 / 0 |

Greedy accepted, in order: `venues.current` as a FILL (the one guard-passing contender billed at ≥3 venues, released
this year or last: +903 labelled listings — the K-pop tours IMDb alone holds, ×391 each in the US), `poster.match` as a
CORRECTION (+5), `and.posterTakers`, `family.metacritic.leans`, `listing.catalogue`, `model.deniedBySome` as fills
(+1 or +2 each). Every single-family take as a fill adds wrong films (IMDb 11, Wikidata 10); the guards as corrections
of model takes drop right ones (stage work 936, several works 288). Held out, the same selection makes 3 wrong
listings: the fill needs the hand review the file lists before it can be wired.

### 20.7 Shipped: the selected fill rule (2026-10-05)

Two more guards came out of greedy's held-out wrong takes: `title.namesNone` (the agreement's own requirement that the
title name the film: PL "Baczne oczka" → "Pucio kocha zwierzaki") and `edition.apart` (`PosterEvidence.editionsApart`:
"League of Legends Worlds 26" → the Worlds25 record). The rest came from rules one fold's labels alone carried, so the
selection now keeps a rule only when greedy also selects it with every fold's venues held out (STABLE selection):
`venues.current` as a FILL, nothing as a CORRECTION (`poster.otherMatches` was selected by 4 of 5 folds). Pinned in
`identity/src/main/resources/identity-unified-rules.json` (guards, fill and correct lists, measured numbers), written by
`scripts.IdentityUnifiedStrategies`, refit by `identity-calibrate.sh --unified`, checked by `IdentityUnifiedFitSpec`.

`AgreementStage` applies it last, after the agreement, the posters' vote and the broadcast join: for a cluster the
families agree on nothing for, `UnifiedRules.filled` over `UnifiedEvidence.contenders` (the cluster's own TMDB candidates
none denied, and the families' takes and leans) takes the one contender no guard trips that its rule's signal fires on —
for `venues.current`, billed at ≥ 3 venues and released this year or last. Stored with the verdict (`StoredFill`), taken
as `ResolverDecision.Basis.Filled` — a TMDB film, else IMDb's id once TMDB's `/find` is asked (a new question: the
hermetic recordings need a fresh "Record scrape fixtures" run) — unless a venue poster names another candidate. The
decision explains itself: `filled by venues.current: '<title>' <id> — guards passed: …; signals: …`. Verdicts carry the
rules' version beside the code's: a refit decides them all again. Metric: `kinowo_worker_identity_agreement_taken{kind="filled"}`.

Measured on the ratchet (main's capture, the answers the fill asks added): 1,334 right / 0 wrong listings against
main's 444, none lost or switched; the gain (+889) is US 782, UK 67, DE 24, PL 16 — three films only IMDb holds:
SEVENTEEN World Tour 'NEW_', TOMORROW X TOGETHER World Tour 'ACT : TOMORROW' and Pip and Posy and Friends (plus
Kino Powiśle's Così fan tutte, a broadcast-join take the added answers reach). Held out twice (selection inside
each fold) the procedure makes 1 wrong listing (PL "Zamki na piasku", by a rule an inner selection kept); the shipped
rule alone makes none on any cluster.

### 20.8 Removed after the agreement's leave-one-out ablation (2026-10-05)

`scripts.IdentityAblation` (branch `measure/identity-ablation`, offline) replayed the unmatched-cluster fixture with
each signal of the agreement stage switched off in turn. Three came out, each measured on its own commit by the ratchet
(1,335 right / 0 wrong, unchanged), the stage's takes over the fixture, and the resolver's decisions over the five
recorded corpora (`IdentityResolveDumpIntegrationSpec`, replay only), all identical:

- **`Agreement.Takers`** (1): a film is weighed only as a group of families' picks, so it always has a taker; leans
  and corroboration still never make an agreement alone.
- **The older double-bill rule**: a title billing two works its facts both fit. The newer one — a "+" joining two
  whole works is neither film (`MultiFilmBill.billsTwoWholeWorks`) — refuses every bill it did (PL 25 and UK 227 listings refused
  in the dump, before and after), and the fill's `bill.bothWorks` guard went with it: `bill.several` already refuses
  any "+" bill a fill could take. The unified weights were refit without the signal; the selected rules are unchanged.

Kept: the **poster veto**, and **the model's lean as TMDB's vote** (`ResolverDecision.leaning` before `candidate`).
The ablation saw no film move without the lean, but one decision does: PL Kino Światowid's "AKW: Powoli", whose best
candidate is another film (18,240 at 18.0%) while the model leans to "Powoli" (2023). With the lean Filmweb's take is
agreed; without it the venue poster takes the same film — basis `Poster`, the agreed Filmweb id lost.


### 20.9 Pinned fills, and what the unmatched clusters' triage added (2026-10-05)

A triage of every labelled-right TMDB film the ratchet left untaken (an offline probe over the fixture, not kept)
filed each under retrieval, scoring, a guard, or the agreement. What it added, each measured on the ratchet:

- **`families.current`, a PINNED fill** (`UnifiedRules.pinned`, `UnifiedEvidence.PinnedSignals`): two families take
  the film, one of them a film database's, released this year or last — the families' counterpart of `venues.current`
  for a film one venue bills (PL "TAJNY AGENT", "Everest: Druga strona", "Kino Zmysłów: Vincent. Legenda oceanu").
  Hand-measured, not selected: its signal is no fitted feature, so the selection never weighs it; `rulesOf` carries
  it and its `pinned.*` measures across a refit. Taken as `Basis.Filled`, explained `filled by families.current: …`,
  counted by `kinowo_worker_identity_agreement_taken{kind="filled"}`. Ratchet: +5 listings, 3 films, 0 wrong.
- **A title naming a film whose own title leads with an article the venue drops** (`Agreement.namesIt`): DE
  "Camp der Verlorenen" names TMDB's "Das Camp der Verlorenen" (Sembène's *Camp de Thiaroye*), which `title.namesNone`
  vetoed. Two words after the article at least. Ratchet: +1 listing, 1 film, 0 wrong.
- **An event a "+" joins to the film is no second work** (`ListingShape.billsSeveral` reads `MultiFilmBill.billsTwoWholeWorks`, the
  model's own rule, in place of any spaced "+"): PL "11. UFF - Gala otwarcia + Demony", which IMDb and Filmweb take.
  Ratchet: +1 listing, 1 film, 0 wrong (the venue posters the newly open clusters show filed by the fill spec).
- **A screen adaptation of a stage work** (`Agreement.screenAdaptation`): a listing naming a stage work vetoed every
  agreement (`stagesAWork`), its screen namesakes included. It no longer does when no listing bills a house, a relay or
  a season (`billsAHouse`), the model's own lean or best candidate is the agreed film (`ModelVote`) and its record is no
  season production — US "MOTHER!", PL "Pasażerka - … pokaz filmu + dyskusja". A relay the cluster's screening days name
  ([[Broadcast]]) still wins over such an agreement: PL Kino Amok bills the Met's "Manon" bare, and Wikidata and Filmweb
  take Clouzot's (the ratchet's one wrong without that). "OPERA-COSI FAN TUTTE" bills a house: never Tinto Brass's.
  Ratchet: +2 listings, 2 films, 0 wrong.
- **A title ENDING in a stage work's name bills the work only beside a house, a relay or a season**
  (`StageRelays.billedIn`'s `housed`, read off `namesAHouseOrRelay`, `TitleSeason` and a short season "26-27", or a piece
  its caller already read off a season title, `seasonNamed`): the words
  before the work are then its composer's or its house's ("Opera-makbet", "MET Manon", "Met Opera 2026/27: Camille
  Saint-Saëns SAMSON ET DALILA", ES "EVENTOS 26-27  EL CASCANUECES"). Elsewhere they make another title, and 248 of
  prod's billings (2026-11-11, all five countries) read as relays: "I Play Rocky" (the musical "Rocky"), "Wild Horse
  Nine" ("Nine"), "The Cat in the Hat" ("The Hat"), "All About My Mother" ("Mother"), "Dune (1984)" (the opera "1984"),
  the Lord of the Rings films (the musical) — their posters out of the evidence (`PosterEvidence.shows`) and their
  searches the stage path's. A title or piece that IS a work's name whole still bills it ("Skrzypek na dachu", "Los
  miserables (2019)"): nothing in a bare title tells the 1971 film from the musical, which the agreement's
  `screenAdaptation` and the families' takes decide. A name venues bill a work by whole goes in
  `identity-stage-works-extra.tsv` ("Andrew Lloyd Webber's Starlight Express"). What-if 2026-11-11, all five
  countries, every family: 2 takes moved, DE Apollo Hannover's live variety evening "Club Mix-Show" off "Die Truman
  Show" to none (a wrong take, unjudged); 0 right lost, 0 new wrong.
- **`family.filmweb.took&!model.unscored`, a second pinned fill** (REMOVED 2026-10-14, §20.19; from the search sweep, branch
  `measure/identity-film-search`): the one guard-passing contender Filmweb takes that the model scored too — Filmweb
  votes in Poland alone. PL "Bohater" (Farhadi's), "BEZ KOŃCA 2D PL LOLO", "NADZIEJA", "Wymarzony" (Herry's *Pupille*,
  judged from the venue's page). `UnifiedRules.fires` reads a rule as `&`-joined terms, `!` an absence. Ratchet: +4
  listings, 4 films, 0 wrong. Since 2026-10-13 `&!model.vetoedAbove`: never a namesake beside TMDB's first hit when the
  release veto took that hit out — the veto adds no evidence for the namesake, and Filmweb's take of the bare title names
  the film Poland knows just as the veto does (PL Kino za Rogiem Cafe's "Stan wyjątkowy": Hřebejk's 2024 film, the first
  hit, vetoed; Brešan's 2018 one filled on Filmweb's and IMDb's takes). Only the first hit: "Bohater" is Farhadi's
  (19th), beside vetoed namesakes 12th and 17th of a noisy search. Ratchet: −1 wrong on the recapture of recording
  38103789067, 0 right moved on it or on the checked-in fixture.
- **Two more title shapes** (`IdentityMeasures.delimitedPieces`): what an upper-case banner of two words or more runs
  into with an unspaced colon ("KINO NA NIEDZIELE:CAMINO DLA OPORNYCH"), and the one quoted title ending a billing
  after a banner's stop ('Kino Kobiet - KLAPS! "Jak żyć żeby nie zwariować"'). The whole-corpus dump takes both films
  (Compostelle, "Jak żyć, żeby nie zwariować"). A third, a title's head before a sentence's stop ("FRIDA KAHLO.
  IKONICZNA ARTYSTKA"), was measured and dropped: it gained Frida Kahlo but switched the sequel "Szkoła magicznych
  zwierząt. Tajemnica szkolnego podwórka" to the first film and lost "Avengers: Koniec Gry. Dogrywka".
- **`Acceptance.LeanMargin` 2 → 1.25** (from the search sweep): a no-match leans to its best film at 1.25 times the
  runner-up's probability, the model's and each family's alike. Ratchet: +6 listings (DE "Mein neues altes Ich", IMDb's
  lean completing Wikidata's take), 0 wrong; the model's leans moved over the whole corpus are the dump's.

### 20.10 Mixed clusters and fact contradictions: measured, nothing to ship (2026-10-05)

The triage's two remaining classes, measured before any rule was written:

- **Mixed clusters** (listings of different films joined into one cluster). Every whole-corpus cluster (the five recorded
  corpora, the resolver alone) whose members' own facts conflict — two members crediting different people
  (`directorRelation` = `different`), or stating years more than one apart — is ONE film: 25 clusters credit two
  people (UK/US Met and Royal Ballet relays crediting the house, the conductor or the choreographer beside the stage
  director ×19; "Vincent. Legenda oceanu", "Tedi i magiczna lampa", "Dracula" (1931), "Back to the Beginning: Ozzy's
  Final Bow" (UK, US): a co-director or a respelling; "Pasażer Andrzej Munk": the lecturer), 15 state years apart
  (a re-release's or restoration's year beside the film's). A cannot-link on different credited directors would split all 25 wrongly.
  In the unmatched clusters' fixture the one conflict is PL "Dyrygent" (Patria's Provazník, Kino Marzenie's Wajda,
  Kozienice bare): its capture's corpus recorded Patria's listing before its scraper read the director, and its facts
  were written onto the captured listings afterwards. On those facts the resolver already keeps the two apart (the
  learned listing-listing cannot-link) and takes each its own director's film — Patria and Kozienice Broken Voices
  (1483477), Marzenie Wajda's 1980 film: 3 listings, 2 films right, as own matches (`MixedClustersSpec`). US
  "MetOpera: Carmen (2009)" ×514 is no mixed cluster: one title, one Flicks catalogue id and 240′ at every venue.
- **Guard denials from bad source data.** What each source states of the contested fact, for every labelled film a
  runtime, year or director contradiction denies (Menopause Mystery, the one TMDB-side error — 90′ against the
  venues' 77′ and IMDb's 75′ — is taken since `LeanMargin` 1.25):

  | film | the venue | TMDB | the families | the wrong fact |
  |---|---|---|---|---|
  | PL The Last Laugh (1924) | 73′ | 90′ | IMDb 90′, Wikidata 101′, Filmweb 88′ | none: a silent film's running time is its projection speed's |
  | PL Quo Vadis? (1924) | 94′ | 137′ | IMDb, Wikidata 90′ | TMDB's |
  | PL Without Anesthesia (Elbląg) | 101′ | 131′ | IMDb 131′, Wikidata 110′, Filmweb 125′ | the venue's |
  | PL Vincent. Legenda oceanu (Parczew) | 9′ | 91′ | IMDb 91′ | the venue's (a typo) |
  | UK NT Live: A Streetcar Named Desire | 200′ | 174′ | IMDb 180′ | none: the venue's is the screening's, intervals in |
  | US MetOpera: Carmen (2009) ×514 | 240′ | 166′ | — | none: the relay's, intermissions in |
  | DE Queen: Hungarian Rhapsody | 115′ | 91′ | IMDb, Wikidata 90′, RT 97′ | the venue's (the event's) |
  | DE Nine to Five (1980) | 2025 | 1980 | IMDb, Metacritic, Filmweb 1980 | the venue's |
  | US A Night at the Opera (1935) | Edmund Goulding | Sam Wood | IMDb credits both, Wikidata and RT Sam Wood | TMDB's (incomplete) |
  | DE Das doppelte Lottchen (2007) | Michael Schaack | Toby Genkel | Wikidata, Filmweb Genkel | TMDB's (Schaack co-directed) |

  A consensus where a contradiction counts only if the venue's value is not backed by the majority of the sources
  stating the fact (TMDB the outlier) reaches two denied candidates over the whole fixture: Quo Vadis? (1924), right,
  and NT Live's "A Midsummer Night's Dream" against "Straight Line Crazy", wrong — and takes neither: no family takes
  Quo Vadis? (Wikidata and Filmweb lean to it), and no title names Straight Line Crazy. Crediting a director any source
  credits frees A Night at the Opera, which two families take — short of the quorum, with nothing else voting. Where
  the venue's fact is the wrong one, every source of the candidate agrees against the venue — exactly as they do when
  the venue is right and the candidate is another film (DE "Der kleine Maulwurf", the venues' 1968 Miler against IMDb's
  and Wikidata's 2011 compilation), so no consensus over the candidate's sources tells the two apart. Not shipped: 0
  films gained. Not measured yet: a running time compared only for films after the silent era (it frees The Last Laugh
  and Quo Vadis? for the families' own resolves, which then ask TMDB films the fixture does not hold — a re-capture
  first), and a relay's billed running time read as the screening's (Carmen ×514, Streetcar).

### 20.11 Correcting the model's own takes (2026-10-06)

Nothing read the model's MATCHES again: the agreement stage asked its families and posters only of the clusters the
model left unmatched. The model-take audit (`test/resources/fixtures/identity-unmatched/model-take-audit.tsv`, the five
recorded corpora, 6,438 takes) measured each kind of evidence against them:

| evidence against the take | takes it contradicts | the model wrong |
|---|---|---|
| a venue poster matches another candidate, not the take (`PosterEvidence.veto`) | 10 | 4, 1 unsure (the rest TMDB duplicates and re-release records, a festival's artwork) |
| ≥2 families take another film, none the take's (a 150-take sample a country, all of ES) | 9 | 1 |
| the venue's own year or director contradicts the take's record | 63 | 0 (production years, director aliases) |
| an exact catalogue id names another TMDB film | 3 | 0 (the venue's link wrong each time) |
| the venues' Filmweb programmes list another film under the title on its days (prod PL) | 2 | 2 |

The stage now reads every model take (`OwnMatch`, `PooledMatch`) against them (`agreement.Correction`): its venue
posters first against the take's own posters, the other films its listings' title searches find hashed only where none
of the take's comes within `VetoBits` (64 poster questions handed at a time: a one-off backfill of every take's
posters); once a poster vetoes the take, the families and — in Poland — the venues' Filmweb programmes
(`VenueListings.listed`, `/api/v1/showtimes/cinema/<id>`, else the town's; half the cluster's listings at least named
by one film, none by another). The take is WITHDRAWN (`Basis.Withdrawn`) when the programmes list a film whose year or
director the take's record contradicts, or when the poster and more families than take the take's film name one film
sharing no director with it; it is SWITCHED (`Basis.Corrected`) only where two kinds of evidence name the same TMDB film
sharing no director with the take (Filmweb's own family pick is not counted beside its programmes). Each correction is STORED with
the agreement's verdicts (`identity_agreements`, `correction|<cluster>`: the film, the line, the 64-bit digests of the
question ids it read, whether it waits), trusted at boot as a verdict is, and read again only when its take's listings
move (a digest of their keys, posters and days, read without decoding an answer) or an answer it read is filed again;
a take never read at its shape, or read waiting on an answer since filed, is read at once; a decided one a deploy's new
rules left stale is read again 200 an apply (`CorrectionsPerApply`), standing as decided meanwhile, so the backfill
spreads over applies. The programmes are no FILL for an unmatched cluster: the +1 film they gained there (Kino CK Lublin's
"Lalka") did not pay for ~250–520 Filmweb requests a day; read only for a take a poster questions, they cost a few.

Whole-corpus dump against main (the five corpora, every answer asked): 3 clusters (6 listings) switched, 0 withdrawn,
each one the audit confirmed wrong — PL Kino JDK "Teksańska masakra piłą mechaniczną" → the 1974 film (poster + IMDb,
Wikidata, Filmweb), PL "Ktoś całkiem obcy" (Kino Kryterium and Kino Seniora's Luna, Oaza, Sława) → *I Was a Stranger*
(Filmweb's programmes + poster), US Alamo Drafthouse Indianapolis "The Vanishing" → Sluizer's 1988 film (poster +
Wikidata); 0 right takes lost. Left standing: PL "Akademia Pana Kleksa - warsztaty i film" (IMDb takes the model's
film), UK/US "Queen Rock Montreal" (re-release records sharing Saul Swimmer). Cost (`integration.ModelTakeCorrectionCost`,
the five corpora's stages together, a restart over the stored verdicts): a cold apply 1.56 s CPU / 583 MB against
1.53 s / 570 MB without corrections (+2%), a warm one 150 MB against 138 MB; the heap held is the stored corrections
alone. A first deploy's apply reads 200 takes a country afresh: 7.6 s CPU / 5.0 GB, against 3.8 GB for the stage's own
first apply with no verdict stored.

**Prod, 2026-10-06.** Teksańska masakra is corrected live (1974). "Ktoś całkiem obcy" was not: its correction waited
for ever on Kino Kryterium's poster, which `bilety.ck105.koszalin.pl` times out from the worker's IP as it does its
pages (17 poster tasks, `network`/`timeout`, ≥10 attempts each). Its posters now go through the venue's Zyte route
(`ShareCardWiring.posterEgressRoutes`), as its scrapes do. And no correction waits on a poster for ever any more: a
poster whose fetch fails on the queue's `GiveUpAttempts`th attempt is GIVEN UP on — filed as no poster,
marked unread, tried again after `UnreadAge` (since 2026-10-24 counted by `QuestionMemory`: `QuestionPolicies.PosterGiveUpAttempts`
failures in a row, `PosterUnreadAge`). An unread venue poster is no evidence. The take is read as one a poster
questions (the programmes, the families), and is corrected only where that evidence decides it without the poster.
Families alone never do.

**A failed poster read is not data (2026-10-07).** Prod had filed all 226 biletyna.pl venue posters as `hashes: null`
for a year: the origin refuses the worker's IP (403) as it does its pages, and a refusal was filed as "no poster" —
Binti, Fritzi and the rest lost their poster evidence. Now (a) a venue poster not hashed, whatever the reason, is filed
UNREAD (`PosterAnswerStore.file`), and a legacy `null` without the flag ages as an unread one (`UnreadAge`, a week
from its filing: prod's biletyna posters are asked again from 2026-10-13); (b) a filed poster answer
past its age (`Age`, `UnreadAge`) is read meanwhile and ASKED AGAIN (`PosterAnswers.fresh`, as a family's stale answer
is) — before, only a missing answer was ever asked, so `UnreadAge` never fired; (c) poster routes are read off the
scraper catalog (`CinemaScraperCatalog.egressByHost`: the MSI and biletyna tables' non-direct egresses), so biletyna's
posters go through the residential proxy its scrapes use, and Kino Kryterium's through Zyte, with no host list beside
them. Kino Kryterium's 16 posters were hashed through Zyte on 2026-10-06 17:00 UTC, and "Ktoś całkiem obcy" is corrected
live to *I Was a Stranger* (1193128) by the families and its poster.

**Posters hashed again, compactly and drained (2026-11-11).** A film's document now records the cap its posters were
chosen under (`cap`; unmarked = 8): once `PosterEvidence.FilmPosters` rises, one holding as many as a lower cap is asked
again (`PosterAnswerStore.wanted`). Hashing a film again reuses each filed hash by its TMDB path (`PosterHashing.film`),
downloading only the posters TMDB added. Its paths are filed as one string (`PosterAnswers.pathsValue`; the old arrays
still read): ~9 bytes of BSON framing a path saved in the answer cache every TMDB answer shares (7.4% of the five
mirrors' 5.7 MB of film poster documents). A poster asked AGAIN (attempted before: stale, its cap raised, a failure
retried) waits on nothing, so the stage hands those `CorrectionPostersAtOnce` (64) at a time beside the corrections'
posters (`AgreementStage.Pass.wanted`): a renewal of thousands drains over applies, never one burst on the queue.

**A young film's posters asked again weekly (2026-11-11).** 3% of the right venue-film pairs matched only TMDB's posters
of the research's day, not the set filed before TMDB had the local artwork (15 of 22 films released within ~60 days).
A film filed within `QuestionPolicies.YoungFilmWindow` (60 days) of its release, either side — the day read off its
stored TMDB record at filing — is marked `young` and asked again after `YoungPosterAge` (7 days) rather than `PosterAge`
(a year); only the paths TMDB added are downloaded. ~140 `/images` asks a day over the five countries.

**A superseded relay (`Broadcast.superseded`).** US Oriental Theatre Milwaukee's "NT Live: All My Sons" (10–11 October
2026) is the National Theatre's 2026 van Hove broadcast on Milwaukee Film's own page. Flicks links it to its 2019 Old
Vic page, so the listing states 2019 and Herrin, and the model took the 2019 record. A relay's take is WITHDRAWN when
all of these hold:
- every listing bills a house's relay of the record: a house word, and a banner on the work the record also bills
  under one (`StageRelays.billing`);
- nothing the venue states itself ties it to the record. No title dates the record's year. No listing whose facts are
  its own, rather than a listings site's catalogue entry (Flicks' film page), states the record's year or director;
- TMDB dates the record's broadcast more than a year (`RelayRunDays`) before the first screening;
- TMDB dates a later record with the very same title within that year.

An encore of an old production with no newer record of its title stands.

Measured on prod, every relay-worded take of the five countries (112), with TMDB's dates and searches:

| | wrong take withdrawn | right take withdrawn | kept |
|---|---|---|---|
| first rule | 2 | 1 | 109 |
| narrowed rule | 2 | 0 | 110 |

- The two wrong takes withdrawn: US "NT Live: All My Sons" (Oriental) and US "NT Live: Hamlet". Burns Court's own page
  bills the 2026 Abeysekera broadcast; Flicks links it to Cumberbatch's 2015 page.
- The right take the first rule withdrew: US "Stage Fright", Hitchcock's 1950 film, in Camelot Theatres' retrospective.
  Its title holds the house word "stage" but bills no relay.
- Kept by its title year: "Phantom of the Opera (1943)".
- No case was ambiguous.

**Matched takes against the hand labels.** The ratchet replays only the clusters the model leaves unmatched, so a wrong
film the model takes outright never reached it. `MatchedTakesLabelSpec` judges every take of the unified rows
(`identity-unified/training.tsv.gz`, matched clusters included) by `labels.tsv`. A wrong take fails unless the spec lists
it with the reason it still stands. The rows are recorded, so a resolver change is graded only once they are emitted
again. A captured sample of matched clusters, replayed as the ratchet replays the unmatched ones, would grade the
current code; it is not built.
### 20.12 Conjunctions of weak signals (2026-10-06)

Signals that failed alone, combined so each one's failure mode is covered by another, measured on one bar: the ratchet
(`UnmatchedClustersRatchetSpec`, 1,357 right / 0 wrong before), the resolver-only whole-corpus dump against main (the five
recorded corpora, no live gaps) for a resolver change, films gained as distinct (country, labelled-right film) pairs.
The screen is `scripts.IdentityConjunctionProbe` (`sbt "worker/Test/runMain scripts.IdentityConjunctionProbe <out.tsv>"`):
every contender of every cluster the ratchet's replay leaves untaken, with its signals, poster distance, popularity,
release, running time and labels; `--alloc <runs>` measures the replay's allocation.

The ceiling first: 28 untaken clusters hold a labelled-right contender. A guard holds 22 of them (`title.namesNone` 11,
`family.turnedDown` 7, `title.anothersOwn` 4, `stage.work` 4, `listing.contradicts` 3); 6 pass every guard.

| combination | films gained | wrong | switched | verdict |
|---|---|---|---|---|
| a film-database family's take AND the venue's year and director (`family.facts`, a pinned fill) | +1 (PL "11. UFF - Dowżenko. Pierwsze spojrzenie") | 0 | 0 | **shipped** |
| the same with `title.namesNone` lifted | +2 | 1 (PL "Akademia Polskiego Filmu: W kręgu kina społecznego" → Strachy 1938), 8 unjudged | – | no |
| a family's take AND the model's lean | +1 | 1 (PL "FRANZ KAFKA" → the 1992 film; Holland's 2025 is labelled) | – | no |
| a family's take AND the model's best candidate | +1 | 5 listings ("LALKA / DOLLY" → Lalka 2026, "Recepta na szczęście 2") | – | no |
| two families AND the model's best | 0 | 1 (DE André Rieu → "Tage wie diese") | – | no |
| a single family AND the nearest venue poster (≤ 8, ≤ 12 bits, nearest of the contenders ≤ 16) | 0 | 0 | – | nothing to gain: no right contender's poster is near |
| families' takes less turn-downs and dissent ≥ 2 (a majority overriding `family.turnedDown`) | 0 | 2 (PL "Okładka „Tempo”", "Zamki na piasku") | – | no |
| the one contender left when every rival trips a guard, AND a family's take / the title naming it | 0 | 2 / 4 | – | no |
| two families' leans AND the venue's facts, or the model's lean | 0 | 0 | – | nothing to gain |
| VETO a namesake that is a short (≤ 40′) AND less popular than a feature namesake beside it | 0 | 0 | 0, 1 right lost (PL Kino Goplana's "Sukienka", Łysiak's 2020 short) | no |
| the same, popularity also < 1 | 0 | 0 | 0 (fires on 176 listings' candidates, moves no decision) | no gain |
| the release veto's vetoed rivals also out of the calibrated score's `rivals` (not only the class) | 0 | 0 | 0 (12,361 confidences moved) | no gain |

On the fixture's contenders the short-AND-obscure veto fires on 44 labelled-wrong films and no right one (a short alone
vetoes 4 right films, low popularity alone 17, unreleased alone 39) — a sound veto, but the films it vetoes were losing
already. Not measurable offline: the synopsis, Trakt and Filmweb-programme conjunctions (the fixture holds no synopsis,
Trakt is not on main, and no programme is captured for an unmatched cluster), and "unreleased AND not released in the
country", which can only veto fewer namesakes than the shipped release veto. `family.facts` costs nothing measurable: the
replay of every capture allocates 3,109–3,124 MB against main's 3,112 MB, the heap after it 344–358 MB against 344 MB.

### 20.13 The review pages' 46 marks: labels, and the rules they suggested (2026-10-06)

The two review pages (the model's candidates for unmatched clusters; the labelled films the ratchet can match) gave 46
marks. Folded into `labels.tsv` ("review page: …" / "matchable page: …"): the 21 review answers were there already;
"It (1990)" (UK, US) and "Dni Kina Niemego - Portier z Hotelu Atlantic" are events, so their labelled films (the 1990
miniseries' IMDb and RT ids, The Last Laugh) became WRONG; "Funny Girl - The Musical"'s tt37775809 is TMDB's 2026
"The Musical", wrong; "FRANZ KAFKA" is Holland's 2025 *Franz* (tmdb 1157322), not Dumała's 1992 short; the Kinoteka
"Niebezpieczne związki" recall row, malformed since it was written, now names tmdb 1598667. The two RBO-season rows
(Macbeth, La Fanciulla del West as the Met's records) wait on RBO = Met being confirmed.

Each mark's WHY, from the contender probe (`scripts.IdentityConjunctionProbe`): most "none"/"event"/"bill" marks were
no takes already (their candidates under the cut); the misses are retrieval (TMDB's "Johnny" and "Wspinaczka" result
pages hold neither the 2022 *Johnny* nor *Girl Climber* — the programme prefix IS stripped, the search is asked), the
venue page's synopsis (Kawalski's *Lalka* behind "Lalka PREMIERA", *Znachor* behind "…Gatunki międzywojnia: Melodramat":
the fixture holds no synopsis), or a guard the right film rightly trips (FRANZ KAFKA's 2025 film: `title.anothersOwn`,
`family.turnedDown`; NT Live Hamlet 2015: `stage.work`, only IMDb leaning). The ratchet bar: ≥1 right gained, 0 wrong,
no right take moved; a guard is kept at 0 gain when it guards labelled-wrong contenders and no right one.

| rule | right gained | wrong | moved | contenders newly guarded | verdict |
|---|---|---|---|---|---|
| `edition.apart`: a year the title bills > 1 from the release of a film whose title numbers nothing ("Disney Junior Cinema Club 2026" ≠ 2024, "Siostry (1972)" ≠ 2005) | 0 | 0 | 0 | 18 wrong (11 guard-free), 62 unjudged, 0 right | **kept** (guard) |
| `bill.several`: the programme a "+" bill's last work runs into after a spaced dash is the bill's ("Basia… + Kocia Szajka - Festiwal TAURON…") | 0 | 0 | 0 (whole corpus: e2e unmoved) | 1 wrong ×51 listings, 0 right | **kept** (guard) |
| `title.namesIt`: no film named only by words the normalised title drops ("Lalka PREMIERA" ≠ *Premiera* 1976) | 0 | 0 | 0 | 3 wrong, 0 right | **kept** (guard) |
| `title.anothersOwn` += named only within another candidate's longer billed title ("Kacper i Emma – najlepsi przyjaciele" ≠ the 2026 *Najlepsi przyjaciele*; an article longer is the same name) | 0 | 0 | 0 | 21 wrong (7 guard-free), 3 unjudged, 0 right | **kept** (guard) |
| fill `and.leanTakers&!family.dissent`: a family takes the model's lean, none takes another | +1 listing (US "Reel Rock 19") | 0 | 0 | – | **kept** (pinned) |
| fill `count.takers2&venues.current`: two families (review sites count) take a current film ≥3 venues bill | +4 listings, 1 film ("LALKA / DOLLY" → *Dolly* 2026) | 0 | 0 | – | **kept** (pinned) |
| fill `model.lean&count.leaning&title.namesIt`: the model's lean, a family leaning too, the title naming it | +2 listings, 2 films (Kino CK Lublin "Lalka", "…Konkurs Czarny Koń Filmu : REDUTA") | 0 | 0 | – | **kept** (pinned); two weak signals — its only wrong contender (DE André Rieu → *Tage wie diese*) is now held by the year guard ; since 2026-10-13 `&film.current` (released this year or last, as the other weak-signal fills ask), after it filled PL Kino Kosmos's restored Kłyk western with the 2010 Korean *The Man from Nowhere* |
| a subtitle the film lacks ("Bhutan - Trails of Happiness" ≠ *Bhutan* 1928): the film one dash/colon piece, a later piece unexplained | – | – | – | 2 wrong, but 4 RIGHT (Mroki / Pianista "- Kino Konesera", "SKRZYŻOWANIE - 50 na 51 - spotkanie…", "The Taxidermist \| Splat!FilmFest") | rejected: the cleaned title keeps those programme tails, so nothing tells them from a subtitle |
| prefix programmes ("edukacja MH:", "19. FGA:", "WAJDA: re-wizje:") | – | – | – | – | nothing to build: already stripped and searched; the misses are TMDB's result pages |
| "zestaw" / "DOUBLE BILL" / "Konkurs … Set 2" | – | – | – | – | already `bill.several` (`Agreement.Bill`) or under the cut |

Together: the ratchet 1,386 → 1,393 right listings (1,385 → 1,392 expected lines), 0 wrong, 0 lost; the agreement and
identity unit suites and `FilmScheduleEndToEndSpec` unmoved (no snapshot shifted — the `bill.several` change is the one
the resolver reads, and no whole-corpus decision moved). Allocation per replay of every capture (`--alloc 10`):
3,160 MB against main's 3,151 MB (+0.3%, the per-cluster title runs the `title.anothersOwn` extension tokenises once a
contender); no map is held past a cluster.

### 20.14 The last labelled-but-unresolved classes: root causes, and why none is fixable at 0 wrong (2026-10-06)

The ratchet (`UnmatchedClustersRatchetSpec`) stood at 1,390 right / 0 wrong. Each class below was read off the fixture
with the contender probe (`scripts.IdentityConjunctionProbe`, plus a throwaway per-cluster dump of the families'
verdicts, every contender's signals and a re-resolve of the captured listings). The bar was the same as before: a
general mechanism, ≥1 right gained, 0 wrong. **No production change shipped: ratchet 1,390 → 1,390 right, 0 wrong;
allocation unchanged** (`--alloc 5`: 3,197 MB median per replay of every capture, heap after GC 360 MB, against main's
3,197 MB, measured with `ThreadAllocation`). One constraint applies to every retrieval fix: the ratchet replays the
CAPTURED model decisions, and its `Replay` fails on any TMDB question the capture does not hold (`unanswered`). A new
search, in the resolver (`NodeCandidates.of`, which the stage also calls through `AgreementStage.searchedFilms`) or in
the stage, cannot be graded until the fixture is re-captured (below).

1. **Programme prefixes whose film TMDB's search misses.** The prefix is no cause: "19. FGA:" is stripped into
   `searchTitle`, and "edukacja MH: Johnny"'s segment "Johnny" is searched too. The cause is TMDB's yearless pl-PL
   search (`TmdbClient.searchAsRanked`, `worker/.../TmdbClient.scala:114`; one page, TMDB's order). Per film:
   - *Johnny* (2022, tmdb 920220): not on the first page of 20 "Johnny" hits (Johnny English ×3, five other
     "Johnny"s). The venue states no year, the film's original language IS Polish, IMDb's suggestions for "Johnny" omit
     tt15538570. Retrieval is nonetheless solved downstream: Wikidata takes Q117428966, whose cross-ids name tmdb 920220,
     so the agreement holds it as a contender. Two things then block it: Filmweb only LEANS (two Filmweb "Johnny"s:
     2022 and *Petite nature* 2021), and `title.anothersOwn` fires (`Agreement.anothersOwnTitle`, `Agreement.scala:374`).
     The guard fires because Filmweb's *Kiedy dorosnę* (2010) has the original title "Johnny" and the film's own records
     carry none (Filmweb leaves out a Polish film's original title). Narrowing that guard gains nothing: the one rule
     shape that would then take it, one family's take + another's lean with no dissent, also takes the labelled-WRONG
     *Sonbahar* for "Filmowe popołudnie dla dzieci: Jesień".
   - *Wspinaczka* (*Girl Climber*, tmdb 1461058): TMDB holds no Polish title for it, so "Wspinaczka" returns 4 other
     films. IMDb's suggestions list 7 others. Filmweb's search lists it 2nd of 8 "Wspinaczka"s and leans to the 2017
     one. Searching TMDB by Filmweb's original titles would retrieve it, but no venue fact (no year, director or runtime)
     picks it from 8 namesakes, and the families do not pick it. Unfixable.
   - *Mam rzekę we krwi* (Filmweb 10118870, *I Follow Rivers*, Barbora Hollan): TMDB's pl-PL search is empty, and IMDb
     suggests *In My Blood It Runs* (wrong). Filmweb TAKES it, alone. TMDB does hold it under the original title (its
     public search: *I Follow Rivers* 2025, id 1647235), so this one IS a retrieval gap. The general fix would search
     TMDB by the original title of a film-database family's pick when TMDB knows the film under no title the venue bills.
     The model would then score the record, and the pinned `family.filmweb.took&!model.unscored` fill could take it: at
     most +1 listing. Not built, because it asks TMDB searches the capture does not hold. Measure it after a re-capture
     (item 5), with the fill (`integration.UnmatchedClustersFill`) asking the new searches live.
2. **"NT Live: Hamlet" (US ×4) → 396227 (2015).** The guard is `stage.work` (`ListingShape.stagesAWork`;
   `UnifiedEvidence.scala:199`): `identity-stage-works.tsv:342` lists Q631016, Ambroise Thomas's opera *Hamlet*. Narrowing
   the guard to keep plays out frees nothing, because 396227 has no signal to take it on. Its only signal is IMDb's
   suggestion order (IMDb leans; one family). The model's best is the labelled-wrong 2010 production (436484, 37.1%:
   TMDB rank 1). Both records share title, alternative titles and house, and a third production exists (IMDb
   tt37511206, 2026, 180′). The venue states only a running time, 204′, which sits nearer the WRONG one (210′ against
   217′). No general rule tells the productions apart. The guard also does real work: it keeps Olivier's and Branagh's
   *Hamlet*, which the families weigh, off the relay. Kept.
3. **"Pociąg "Czerwona Ruta"" (PL) → 1479369 (TMDB "Потяг «Червона Рута»").** The film is already the cluster's sole
   TMDB candidate (the model's best, via IMDb's suggestion; `venues.current`; IMDb leans). It is vetoed by
   `title.namesNone` (`UnifiedEvidence.scala:192`), and the model scores `title=none`. A transliteration-aware title
   comparison was measured offline over all five captures, with Ukrainian and Russian romanised in Polish, English and
   German conventions and every TMDB hit's Cyrillic title compared against every listing. It names no right film this
   one lacks. "Pociąg" is a TRANSLATION of "Потяг", not a transliteration ("Potiah"), so at best 2 of 3 words agree. The
   7 clusters it does match are films already named by a Latin title (Pianista, Blisko, Rembrandt, Hamlet ×3) and one
   labelled-WRONG film: FRANZ KAFKA → Dumała's 1992 *Франц Кафка*. Even with the guard lifted, no fill takes a film that
   no family takes (§20.12: "the one contender left … AND a family's lean" adds wrong takes). Not built.
4. **"Dyrygent" cluster join.** The capture's corpus joined Kino Marzenie (Wajda, 1980), Patria (Provazník) and
   Kozienice (bare) into one cluster. Today's resolver over the captured listings splits them: Marzenie → 95269, and
   Patria + Kozienice → 1483477. That is 3 listings and 2 films, all right, as OwnMatches; the learned cannot-link,
   `denies-film` and `different-films` keep them apart. `MixedClustersSpec` now also pins Kozienice. A re-capture would
   NOT raise the ratchet by these 3: the fixture captures only clusters the model leaves UNMATCHED, so they would leave
   it as model takes, graded by the whole-corpus snapshot (`expected-schedules.txt`) instead.
5. **Re-capturing the fixture: one command.** `scripts/identity-capture.sh [--dry-run] [--heap 12g] [cc...]`
   (`scripts.IdentityCapture`, unit-tested by `IdentityCaptureSpec`) does what were four hand steps:
   1. fetches the newest successful "Record scrape fixtures" run's corpora (`scrape-fixtures-<cc>`) and the enrichment
      trees recorded with them (`enrichment-<cc>-<run>.tar.*` on the `convergence-fixtures` release) into
      `target/identity-capture` (`KINOWO_IDENTITY_CAPTURE_WORK`), skipping a country already holding that run's;
   2. exports prod's `identity_family_answers` (`kinowo`, `kinowo_<cc>`) read-only over the prod tunnel
      (`scripts/local-mirror/prod-tunnel.sh`) for `KINOWO_IDENTITY_FAMILY_SEED`;
   3. runs each country's capture tool (`integration.UnmatchedClustersCapture`) in a JVM of its own (`--heap`, default
      12g) against the it/ Mongo (`127.0.0.1:28017`) in a database of its own (a fill is handed no Mongo), every
      directory argument defaulted (a variable you set is kept) and the TMDB key read from the secrets vault, never
      `.env.local`. `--parallel N` (default 2) runs that many countries side
      by side, largest first, as many as memory holds beside 4 GB; one JVM each, never countries sharing one (a
      whole-corpus resolve holds its country resident, and an OOM then takes one country down, not two). They split one
      budget of 4 live reads per host (`KINOWO_IDENTITY_LIVE_PER_HOST`, `tools.HostPacing`), each halving its own on a
      429 or 503;
   4. prints each phase's time and throughput.

   Capture or fill is decided per country, and said: it FILLS (`integration.UnmatchedClustersFill`, which only answers
   the questions a change newly asks of the fixture's clusters: minutes, no download, no prod read) when `<cc>.json.gz`
   exists and its decisions are unchanged under the current code — `<cc>.inputs`, stamped by every capture, names the
   same recording and the same hash of the code that decides them (`IdentityCapture.DecisionInputs`: the resolver, its
   calibration, the title rules, the TMDB lookups and the corpus replay, not the agreement stage) — and CAPTURES
   otherwise. `--capture` / `--fill` override it.

   `--dry-run` prints the plan (downloads, exports, each JVM's command and variables) and touches neither prod nor the
   network. Weekly, `.github/workflows/identity-capture.yml` runs the same command (Monday 08:00 UTC, after the Sunday
   night recording, so it is judged before Thursday's refit), one runner per country, prod read over the
   read-only CI tunnel, and pushes the refreshed fixture with the re-baselined `expected-matches.tsv` as ONE branch,
   `chore/identity-capture`; the ratchet's unjudged and wrong takes go to the run's summary and its `identity-ratchet`
   artifact. It opens a PR only when that ratchet is already green; otherwise judge on the branch and run
   `gh workflow run identity-capture.yml -f open-pr=true`, which re-checks the branch and opens the PR once green. Then run the ratchet: every new take has to be judged into `labels.tsv`, and `expected-matches.tsv`
   re-baselined (takes the model now makes leave the fixture, as with Dyrygent).

### 20.15 The local review app's 60 answers: labels, and the rules they suggested (2026-10-06)

The 60 answers given in the local review app (`/debug/review`) were folded into `labels.tsv` through `LabelsExport`'s own
rules (a "film" answer rules out the shown film only where it is provably another — every pair here was two TMDB ids):
**39 rows added, 1 flipped, 35 already there.** The flip is PL "The Taxidermist | Splat!FilmFest" → *13 Souls* (tmdb
1686904), hand-labelled right before, now WRONG; the RBO season's Met records (*Macbeth* 1703622, *La Fanciulla del
West* 1703629) are labelled RIGHT ×3, superseding §20.13's "wait on RBO = Met". Ratchet before any rule, labels folded:
1,390 right / 0 wrong.

WHY each was unmatched, read off the fixture (contender probe, a per-cluster dump of the model's and the agreement's
decisions): of the 37 "right"/"film" answers, **20 are already taken right on the ratchet** (WAJDA: re-wizje, Lalka ×2,
Once Upon A Time in America, Pettersson und Findus Mitmachkino 2, Volcanoes 3D, Binti, Mroki, Kino Zmysłów's Vincent,
DOBRY CHŁOPIEC, Sukienka, DKF: Wieloryb, SKRZYŻOWANIE, Pianista, Maria's Lovers, Penguin Island, Ghost School and Krew
za krew by a TMDB duplicate / Wikidata id labelled right): the review queue showed a state older than the code. **3
clusters were the gradable gap** (the RBO season, below); "edukacja MH: Johnny" stays §20.14's `title.anothersOwn`.
**13 are not in the fixture** (Digger, the four decorated Vincents, Inna Mamusia - maraton, Ice Cream Man 2D napisy,
CBeebies Panto 2026: Treasure Island, GONE WITH THE WIND (2026), Konwicki Ostatni dzień lata, 55 rocznica premiery
„Skrzypka na dachu”, the second RBO Macbeth cluster ×77) and need a re-capture (§20.14 item 5) to be graded. Every
wrong/bill/event answer in the fixture stays refused (Ken Russell's The Devils takes *The Devils*, not *Altered States*;
Fritzi takes its own film; LoL Worlds 26 PL/UK, Royal Ballet & Opera 2024-25: Romeo and Juliet and DE "To The Bone"
take nothing).

| rule | right gained | wrong | moved | verdict |
|---|---|---|---|---|
| **A relay's credited production** (`Broadcast.Billing.credits`): the broadcast join's banner check passes for a record of ANOTHER house when a film database's record of that house's production of the work (its title billing the house and the work, within a year) credits the director every listing credits — the families' answers for the listings' own searches (`AgreementStage.productionsOf`), read only for a record every listing fits but by its banner. UK Flicks' "RBO Cinema Season 2026-27" credits Richard Jones (IMDb's and RT's Met *Fanciulla*: Jones, 195′, as the venue) and Louisa Proske (RT's Met *Macbeth*); TMDB's records credit nobody | +70 listings, 2 films (Fanciulla ×46 on the Met's day and its encores, Macbeth ×24 three days after) | 0 | 0 (e2e unmoved) | **kept** |
| the same reading the banner "RBO Cinema Season" as no house (dropping the banner check where a listing credits a director) | – | – | – | rejected unmeasured: a listing crediting any director would take another house's record ("ROH Live: Macbeth" crediting Phyllida Lloyd → the Met's); the credit must be the record's house's production's |
| **A marathon of one title** (`MultiFilmBill.billedOne`, `Acceptance.billedAlone`): a programme word that is the whole piece after a spaced dash ("Inna Mamusia - maraton") no longer refuses the one eligible candidate titled exactly as the piece before it, when no eligible candidate's title extends that piece (a franchise) | 0 on the ratchet (not in the fixture); unit test: Inna mamusia taken, "Piraci z Karaibów - maraton" and "Władca Pierścieni - maraton (wersja reżyserska)" (both in the PL corpus) refused | 0 | 0 (e2e unmoved) | **kept** (gate: unit + e2e; needs a re-capture to grade) |
| the same in the families' agreement (`ListingShape.billsSeveral`) | – | – | – | rejected: without the candidate set it cannot see the franchise — "Władca Pierścieni - maraton" would agree on Bakshi's 1978 film |
| a quote further into a billing as its title ("55 rocznica premiery „Skrzypka na dachu”") | – | – | – | rejected: §20.9 keeps such quotes out on purpose (a talk's or concert's subject: 'Wojciech Cejrowski i „Prawo Dżungli”'), and the quoted form is a genitive ("Skrzypka", the film "Skrzypek") TMDB's search would not find |
| a bracketed current year as a re-release's ("GONE WITH THE WIND (2026)" → 1939) | – | – | – | rejected: the `edition.apart` guard refuses exactly this (§20.13), and a 2026 remake of the title would read the same |
| a director's surname heading the title ("Konwicki Ostatni dzień lata") | – | – | – | not built: nothing but retrieval (a surname alone searches no person); needs a re-capture to measure |
| the decorated Vincents ("/dubbing/", "\| 2D \| Dubbing", "\| 6+ \| PREMIERA!!!", "/ dubbing - Nasze Kino", "- seans") | – | – | – | nothing to build in the cleaner: every one already searches "Vincent. Legenda oceanu" as a piece; the miss is TMDB holding no Polish title for 677558, which the families' fill (`families.current`) already takes where Filmweb and IMDb do (Kino Zmysłów's) |
| programme prefixes / suffixes (WAJDA: re-wizje:, Kino Konesera, DKF:, Edukacja Młode Horyzonty, Splat!FilmFest, 24. FFOL) | – | – | – | nothing to build: each fixture cluster is taken; the wrong ones (Fritzi, The Taxidermist → *13 Souls*) stay untaken |
| UFF as a banner, per-language runtimes and editions (Once Upon A Time in America) | – | – | – | left to the branches fixing them |

Together: ratchet **1,390 → 1,460 right listings, 0 wrong, 0 lost**; common identity (669) and worker identity/review
(226) suites green; `FilmScheduleEndToEndSpec` unmoved (no snapshot shifted). Allocation per replay of every capture
(`IdentityConjunctionProbe --alloc 5`, `ThreadAllocation`): 3,247 MB against 3,214 MB without these rules (+1.0%: the
70 newly taken relays' broadcast joins and their productions' reads); no map is held past a cluster. Open: "The
Taxidermist | Splat!FilmFest" keeps `letterboxd:13-souls` labelled right beside the new wrong *13 Souls* TMDB row — the
two disagree, and the cluster's take (IMDb tt40381362, "The Taxidermist", Paulo Nascimento) is labelled right; one of
them needs the user's judgement.

### 20.16 The re-capture, and the rules every review answer now grades (2026-10-07)

**The capture.** §20.14 item 5's recipe over recording 37407719592 (the nightly "Record scrape fixtures" run of
2026-10-06; no dispatch needed), with the TMDB key's single `.env.local` line for the live gaps. The first capture read
none of the venue pages the recorded tree lacks, and one unread page holds its whole cluster's fill (US "SEVENTEEN World
Tour 'NEW_'": 1 of 392), so the capture now reads them live — the page and every API gap ending in its slug (Alamo's
`…/presentation/<slug>`) — and a second run answers them from `target/identity-live-gaps`. The capture now carries
release dates (`releases`, `releaseCountries` on ~99% of films), venue synopses and casts, and the runtimes per (probe: scripts/venue-replay / the capture's counts of releases, releaseCountries per film, base: not yet measured)
translation ("cuts").

| | PL | UK | DE | ES | US |
|---|---|---|---|---|---|
| listings / clusters, old capture | 666 / 374 | 1,081 / 47 | 91 / 43 | 10 / 3 | 1,783 / 60 |
| listings / clusters, re-capture | 558 / 328 | 1,132 / 55 | 86 / 42 | 8 / 2 | 809 / 46 |

US halves because the model itself now takes SEVENTEEN, TOMORROW X TOGETHER and HYBE (its IMDb-only fallbacks) once
their pages are read. One capture cycle (capture 3–4 min, fill 25 s, ratchet 15 s, whole-corpus dump 7 min) runs in
about 11 minutes once the pages are stored.

**From an empty store** (re-capture of 2026-10-07, same recording). A capture with no stored pages lost 187 right takes:
the API gaps a page's detail sits in are now matched by catalogue id too (Cineworld's `movies?…&ids=<id>`, UK RBO
Macbeth ×77), a replay gap is never remembered as an answer (it read "read, empty" for every venue after the first), the
unread pages of the model's POOLED takes are read too (UK CBeebies Panto ×110, else taken as the 1950 *Treasure
Island*), and a country is captured again while each capture reads more (at most 4). Reading every unread page instead
would cost UK ~1,600 reads, US ~2,400, PL 18 (nearly all own matches); the bound reads UK 43, US 113, PL 9, DE/ES 0.
Re-baseline: 507 right / 0 wrong; the 27 lines that left it are right in the whole corpus (Swan Lake ×23, Ocean
Odyssey, Pip and Posy now model takes; Binti and Fritzi at Terminal Kultury, whose biletyna.pl posters prod files as
unreadable — `hashes: null` for all 205 — so the fixture's poster take is gone while a local read still takes them).

**Re-baseline.** The ratchet replays only the clusters the model leaves unmatched, so 1,172 of the old 1,460 right lines
left it: every one was checked against the whole-corpus final decisions (`IdentityResolveDumpIntegrationSpec`) — 1,155
are still taken right (by the model, its fallback or the stage), 16 left the corpus, and one is lost: US "Exhibition on
Screen: Rembrandt" (Enzian), whose Flicks page now states 2014, 100′, UK/NL against the labelled 2018 record (needs the
user's judgement). New ratchet: **534 right / 0 wrong** (de 44, pl 73, uk 412, us 5). The wrong takes the new data
showed, each checked on prod (read-only) and fixed at the root with a failing test first, or its label corrected:

| finding | prod | resolution |
|---|---|---|
| PL Multikino ×16 "Fallen Angels by Noël Coward" → Dhont's *Coward* (Tchórz) | served | an author's credit closing a title names no film; no learned decoration cuts into it (`IdentityMeasures.creditedWork`) |
| PL Kino Amok "Manon" (3 Apr 2027, the Met's day) → Clouzot 1949 | served | a model take of a screen adaptation yields to the relay its day names (`AgreementStage.correctionOf`'s `relayed`); a house's production taken never does (UK Met Così ×151 kept) |
| PL Kino Kinematograf's lecture „Bestia” (1917) + „Cud nad Wisłą” (1921) → *Bestia* | served | a raw title quoting two dated works bills several (`ListingShape.quotesSeveralDated`); quotes alone lost the Wajda retrospective „10 na 10” |
| PL "Kacper i Emma – najlepsi przyjaciele…" → the 2026 short *Najlepsi przyjaciele* | served | the pooled rule refuses a film named only within another candidate's longer title (`Agreement.namedWithinAnother`); in every calibrated rule it lost *Frida: Viva la Vida* |
| US Burns Court "NT Live: Hamlet" → 2015 (Sarasota bills the 2026 broadcast) | served | **OPEN**: the listing now clusters with venues whose 2015 relay is right, so the superseded-relay withdrawal (all listings) keeps it |
| DE Studio-Kino "Till Eulenspiegel" (recall target 1975) | — | label corrected: the venue and its Filmstarts id 228585 bill Theede's 2014 film |
| PL "Everest: Druga strona" → 1603262 (old expected: 1714568 "Everest North") | — | both TMDB records are the film (IMDb's tt38691481 is *Everest: The Other Side*): both labelled right |
| PL Kino Iluzjon "Lalka" → Has 1968 | — | right (its page 2457); its two "Lalka" listings share venue and title, which a label cannot tell apart |

The model's own matched takes were graded by `MatchedTakesLabelSpec`'s check over unified rows re-emitted from the
re-capture (`integration.IdentityUnifiedDataset`): the five labelled-wrong takes above (Fallen Angels' row aside, already
moved). The checked-in rows are NOT replaced: `IdentityUnifiedFitSpec` holds the shipped fill rules and weights to them, so
new rows ask a unified refit, its own measured change (follow-up). Since 2026-10-18 the spec grades its own file instead,
`identity-unified/takes.tsv.gz` (the emit's rows today's stack takes), re-emitted alone by `scripts/identity-calibrate.sh
--takes` as the code moves: the 10-18 re-emit over recording 38713274617 struck 16 cured `rows` known-wrongs, and would
have moved the fitted fill rules (`venues.current` selected) had it replaced the training rows.

Losses the re-capture exposed in code, fixed the same way: the broadcast join read Flicks' catalogue page (an old
season's page: UK "MetOpera: La Fanciulla del West" ×9, "Samson et Dalila" ×2, "Royal Opera House: Carmen" ×13) as the
venue's year, denying the broadcast's record before its day was read — its year is now the catalogue's claim
(`Broadcast.Billing.stated`) and the relay's candidates are read without the page (`AgreementStage.uncatalogued`), which
also takes "Royal Ballet: Swan Lake" ×23; and an agreement only review sites make kept the fill from being read (US "A
Prayer for the Dying" ×7, PL "LALKA / DOLLY" ×4).

**The review answers (`review page:`, 89).** Wrong answers: 57 refused, 6 not in the corpus, **0 taken**. Right answers:
19 taken, 4 not in the corpus (Hard Boiled at Münster, Діґґер, Moon: Panda i ja - AF, Wielicka's decorated Vincent), 3
untaken. Rules tried on the gradeable ones (bar: ≥1 right gained, 0 wrong, nothing lost — ratchet and whole corpus):

| rule | right gained | wrong | lost | verdict |
|---|---|---|---|---|
| a director's surname heading the title credits him (`IdentityMeasures.creditedByTitle`: "Konwicki Salto") | +1 (Salto 1965) | 0 | 0 | **kept** |
| an anniversary re-release: its original title searched without the anniversary, its year the anniversary's (`anniversaryYear`: "Drácula. 30 Aniversario", 2022 → 1992) | +2 | 0 | 0 | **kept** |
| a film named only within a longer candidate title, refused in every calibrated rule | +0 (withdraws 1 wrong) | 0 | 1 (*Frida: Viva la Vida*) | rejected; pooled rule only **kept** (withdraws 1 wrong, loses 0) |
| two quoted works (any) bill several | +0 (withdraws 1 wrong) | 0 | 8 (the „10 na 10” Wajda retrospective, „POPtok”: *Inni*) | rejected; two **dated** quoted works **kept** |

Not built: "19. FGA: Wspinaczka" (§20.14: retrieval), "11. UFF - Teatr weteranów" (TMDB holds only "Театр ветеранів"; a
title transliteration was measured and rejected in §20.14), "BAMSE - MALUTKA PRZYGODA WIELKIEGO MISIA" (Cinema1 states 2026
against the PL 2024 release: `year.delta`=2, −4.90; the refit's relearn below did not move it). F1, F3 and F4 block none of
these gains and stay as they are. Whole corpus against the batch16 code on the same recording: 74 listings moved — 55 from no film to the right one,
17 from a wrong film to the right one, 2 from a wrong film to none — and nothing else.

**Refit** (`scripts.IdentityRefit --apply --relearn year.delta,titleYear.delta,runtime.delta`): nothing kept — every
proposal lost right takes or took a wrong one (the cannot-link cut down: 85 lost; `runtime.delta` relearned: 16 lost;
`titleYear.delta`: 1 wrong).

Allocation per replay of every capture (`IdentityConjunctionProbe --alloc 5`): 3,514 MB against 3,390 MB for the batch16
code on the same capture (+3.7%: the relays' catalogue-blind candidate read, the review-only clusters' fills, the model
takes' relay check); no map is held past a call.

### 20.17 Namesakes the billing itself rules out (2026-10-13, recording 38355584482)

Of the recapture's 101 WRONG listings, 16 were a namesake the billing's own words rule out, and each is now a guard:

- **A block of shorts** (`MultiFilmBill`): "Shorts" beside other words, and any "Kurzfilm…" compound — DE "SHORTS ATTACK!
  THE KIDS ARE ALRIGHT" ×9, "Kurzfilmtag Oktober: The Kids Are Alright 2026": IMDb, Filmweb and RT took The Who's film.
  And its banner siblings (`NoFilmMembers.billingUnderBanner`): a member whose words are all a marker bill's, with a
  word beside the film's title, is decided with the bill — DE "Pornfilmfestival: The more the merrier" beside "…
  Warm Up: The more the merrier - shortfilms presented by Paulita Pappel" is no 1943 Stevens film.
- **A silent film** (`ListingShape.billsASilentFilm`, `SilentEraEnd` 1936): "Stummfilm", "silent film", "film niemy",
  "cine mudo", "film muet" contradict a sound-era record (`Agreement.contradicts`) — "STUMMFILM MIT TOBIAS RANK:NOSFERATU"
  took Eggers' 2024 film.
- **A series banner naming a namesake's director** (`Agreement.billsAnothersDirector`, also `title.anothersOwn` for the
  fills): "Hitchcock & Chabrol: Blood Relatives" is Chabrol's 1978 film, which Wikidata took and IMDb weighed.
- **Adam's ballet "Le Corsaire"** in `identity-stage-works-extra.tsv`: Wikidata files 130 ballets under "ballet"
  (Q15079786), a class `scripts/identity-stage-works.py` never asks for. Adding the class was measured and not taken: it
  brings "The Outsiders", "Apollo", "Rodeo", "Parade", "Spartacus" and "Romeo and Juliet" in as stage works.

Measured and dropped, each losing right takes the same evidence cannot tell apart: `!family.dissent` on the Filmweb fill
(fixes DE "Ogin-sama", "Sparrows", "DIE INSEL DER DÄMONEN"; loses 9, Arsenal's "Kaidan", "Ototo", "Mozu" among them —
the same shape, a family's take of the classic against another's of its namesake); a dissenting family that weighed the
agreed film counted twice (loses "Gloria!", does not move PL "edukacja MH: Binti"); a Cineamo feed link to another TMDB
film as one dissent (loses 11, its links being the operator's guess, `FeedLink`).

### 20.18 Suspect takes: the whole corpus's wrong takes, found by their own evidence (2026-10-13)

`UnmatchedClustersRatchetSpec` judges only the clusters the model leaves unmatched, so a wrong film the model or the
agreement takes outright stood until a capture happened to surface it (the 10-12 capture: 100+ long-standing ones).
`SuspectTakes` reads every take after the fact — a listing, the record taken, the decision — and names why it is
suspect, never vetoing it:

- **fragment** — the billing bills several works (`ListingShape.billsSeveralBeside`); or no word of any of the film's
  titles is in it (the corpus's common words aside; never a stage relay, whose record titles the house); or, for a film
  older than last year, the film's title is one piece of the billing and another piece bills a work's words — no banner
  billed beside two films taken, no event, edition or format word, not the film's director nor its other titles.
- **era** — the venue states a year more than 3 from the film's (the film newer, or older and not billed as old); or the
  film is 30+ years older than the screening, nothing bills an old film (retrospective/silent/edition/anniversary words,
  the director named, a re-release TMDB dates), and another billing of the same title was taken as a film 30+ years newer.
  A feed's copied year is no venue's statement.
- **runtime** — a short (<40 min) for a feature-length listing or a title three venues bill; else a stated runtime 30
  min and 30% SHORTER than every runtime TMDB states (cuts included); a listing running longer is the venue's slot
  (wine, Q&A, adverts: 2026-10-28, 33 recorded billings, every judged one right; wrong recall unchanged at 49/80).
- **sequel** — `IdentityMeasures.numbersAnotherInstalment`, never a relay's season number.
- **feed** — a Cineamo TMDB link to another film, on an agreement/fill take only (the model's own takes overrule a link
  on their evidence, `FeedLink`).
- **route** — a fill rule alone took it.

Measured over every labelled pair of the five recorded corpora (recording 38363428661, `scripts.SuspectTakesMeasure` over
`integration.SuspectTakesDump`), a pair read as a take whether or not today's stack takes it:

| signal | wrong flagged (208) | right flagged (273) |
|---|---|---|
| fragment | 88 (42%) | 27 (9.9%) |
| era | 29 (14%) | 2 (0.7%) |
| runtime | 17 (8%) | 10 (3.7%) |
| sequel | 2 (1%) | 0 |
| feed | 0 | 0 |
| route | 0 | 11 (4.0%) |
| any | 127 (61%) | 47 (17%) |

Recall stops at 61% because ~80 of the wrong pairs are namesakes the listing's own evidence cannot tell apart — a
bare "Lalka" between Has' 1968 and Kawalski's 2026 film, "Silent Night" the relay or a film, the families' must-not
candidates never taken — which no listing-local signal reaches at a judgeable queue. Measured and dropped: names-none on an exact title run rather
than on no shared word (69% recall, but the queue 306 → 631 billings, title respellings — "Hayfever" — and
untranslated records); era on any old film three venues bill (+6 wrong pairs, but DE's era queue 5 → 63 — "Die Hard",
"Hocus Pocus", "Drei Haselnüsse für Aschenbrödel" are programmes, not namesakes); a fragment of a current release
(subtitles and local titles: "HAMNET - Halte dein Herz offen"). Those stay the agreement's and the labels' to settle.

**The audit** (`CountryConvergenceBehaviour`, "the identity takes should report every suspect take labels.tsv has not
judged"): after the settle, every take of the projection is judged by `tools.SuspectTakesAudit` — a suspect billing no
judgement judges and `test/resources/fixtures/identity-judgements.tsv` does not tolerate in scope `served`, and a take a label calls wrong,
go to `<corpus>-suspect-takes.md` on the run's summary page and to `<corpus>-suspect-unjudged.txt`; every suspect and the
takes themselves (`<corpus>-takes/<cc>.json.gz`, what the measure reads with `--dumps`) to the diagnostics artifact. The
baseline was armed with the suspects standing on 2026-10-13 and only shrinks (`SuspectTakesAuditSpec`); a line no take
stands for any more is named in the leg's log for striking.

It REPORTS and never fails (2026-10-14). Armed as a whole-corpus gate (10-13), it judged each new recording as much as
the code: a suspect last night's recording brought turned every push red, and the red-build gate held unrelated pushes
behind it. Two halves now:

- **The code's**: the identity takes check (`scripts/ci/identity_takes_diff.py`) resolves ONE recording at the base and
  the head; an unjudged suspect the head takes that the base did not take, or did not flag, FAILS the row (unless
  `accepted.tsv` accepts the move); one standing at both is listed on the summary, never failed; one the head no longer
  takes is counted as cured.
- **The recording's**: the newest recording's unjudged suspects (and its corpus-shape findings) go to the **Identity
  findings report** (`.github/workflows/identity-findings-report.yml`) — one issue per country, updated in place with
  the triage commands, closed when empty, and red once a finding has stood untriaged for more than three days. Not a
  red-build gate: it is data to triage, which no code push breaks or mends.

**The gauge** `kinowo_worker_identity_suspect_takes{country,signal}`: `SuspectTakeCount`, over every WRITTEN projection of
the whole corpus (hourly) — never one the shrink guard held back — on a thread of its own, off the projection's path: the
projection hands it the resolution and goes on; only the latest hand-off waits, the same decisions over the same listings
are not counted twice, and none is counted while the heap held ≥ 70% of its maximum after its last collection
(`tools.HeapPressure`). It holds nothing between counts; one count allocated (measured on the recorded corpora) ES 26 MB,
PL 130 MB, UK 277 MB, DE 342 MB, US 360–468 MB in 0.1–1.6 s, each billing asked once however many venues bill it; the
agreed films' records are read in one prefetch.

### 20.19 Fills on one weak source, traded at the wrong-match rate (2026-10-14)

The user's rate: a wrong match is worth up to ~100 missed ones, the goal zero wrong. Of the capture's 41 WRONG takes, 20
were FILLS, and five changes to the pinned fills (`identity-unified-rules.json`) take 16 of those listings off, measured
on the unmatched-cluster capture (`UnmatchedClustersRatchetSpec`), each changed listing read by hand:

| change | wrong cured | right lost | right gained | new wrong |
|---|---|---|---|---|
| drop `family.filmweb.took&!model.unscored&!model.vetoedAbove`: one database's take of a bare title is a namesake as often as the film (13 wrong of its 26) — DE "Sparrows", "Ogin-sama", "DIE INSEL DER DÄMONEN", "CLOSE YOUR EYES", "Like Father, Like Son", "Ladies Night", "Newborn" ×2 (now Cineamo's 2026 film, by the model's lean) | 12 | 12 | 2 | 0 |
| `family.feedLink` (pinned, `&!family.dissent`, `&film.current`): a film database's take AND the listings' TMDB-keyed feed link naming one film — two independent sources; contested by another family's namesake, only a current release (DE Schloß-Theater's "Ladies Night" evening: Cineamo's 2005 TV film and Wikidata's take, IMDb a short) | 0 | won back 3 (Amadeo, The Arab ×2) | 5 (This Is Ballroom, Black Water ×2, Camouflage OmU, An einem Tag im September) | 0 |
| `and.leanTakers&!family.dissent` → `&film.current`, plus `&count.takers2`: one family's take of the model's lean, an older namesake fitting an evening as well (UK "THE COMIC STRIP", NT Live "Hay Fever", DE "KF: Out of the Box") | 3 | 1 (Tschaikowsky, 1971) | 0 | 0 |
| `title.anothersOwn` += another candidate's titles name more of a listing's billing (`Agreement.namesMoreThanIt`): DE Acud's "BARWY OCHRONNE / CAMOUFLAGE" is Zanussi's, "Camouflage" in English — the cluster joins two bare "CAMOUFLAGE" venues, which go with it | 1 | 2 | 0 | 0 |
| `family.director` (pinned): a database's take the venue's director credit names, no year stated | 0 | 0 | 1 (UK "The Misanthrope (NT Live)") | 0 |
| **total** | **16** | **12** (Kaidan, Mozu, Ototo, Ping Pong Session, UNSPOKEN, Der nackte Wahnsinn, New Dawn, NADZIEJA, Wymarzony, Tschaikowsky, 2 × Camouflage) | **8** | **0** |

`model.vetoedAbove` and `CandidateEvidence.releaseVetoed` went with the Filmweb fill, the only rule reading them.
They came back (2026-10-14) for `family.releaseKept&!model.vetoedAbove`: a film database's take of the namesake the release
veto KEPT — TMDB dates its release in the venue's country and took out a namesake beside it for having none — unless the
vetoed namesake was the search's first hit. Two sources, a family's pick and a distributor's release; on the capture it
wins back PL "NADZIEJA" (Mucha's 2007 documentary) and "Wymarzony" (Herry's 2018 film), no new take otherwise, and none of
the 12 Filmweb-fill wrongs carries a veto; "Stan wyjątkowy" (the vetoed first hit was the venue's film) stays out. Left:
DE "ATMOS: Michael" (Cineamo links Dreyer's 1924 film and copies its year; Filmweb takes it too — `family.feedLink`,
which since 2026-10-18 does not fire where the copied year denied TMDB's first hit, the 2026 biopic: the family's take
then agrees with the feed's copy, no second source), and `model.lean&count.leaning&title.namesIt&film.current`'s three (UK "Obsession (PG)", "Hocus
Pocus", "Song Sung Blue- The Music of Neil Diamond"): a current namesake against a classic's re-run, no signal apart
from its 11 right takes (Resident Evil and Street Fighter are the same shape, and right).

### 20.20 A banner names no work: the calibrated rules refuse a banner-only overlap (2026-12-14)

DE "Exhibition on Screen: Renoir und die Liebe [2027]" (3 spellings, 9 venues) took Exhibition On Screen's 2020 "Frida
Kahlo" (607710) by `favoured-calibrated`, and its family pooled back to it by `unrivalled-calibrated`: the series shares
its director (Ali Ray), running time (90') and year window, and the title overlapped the record only by the banner. TMDB's
"Renoir & Love" (1747216) has no German title, so no search reaches the right record.

Both calibrated rules now carry the check `NamesAnotherWork` (`AcceptanceRuleTable`), refusing a candidate when its title
relation is `overlap` and `IdentityMeasures.namesAnotherWork` holds:
- every own title with a banner ("X: Y") bills a relay's banner before its colon (`RelayBanner.billed`: "Exhibition on
  Screen", "NT Live") and shares no word after it with any of the record's titles, and
- every title of the record carries a word of 4+ letters the listing lacks (the record names a work of its own).

The relay banner keeps a title whose work sits BEFORE the colon: PL Kino Rialto's "MUNCH: MIŁOŚĆ, DUCHY I WAMPIRZYCE"
translates the subtitle of "Munch: Love, Ghosts & Lady Vampires" (978505, the e2e corpus), sharing no word after the
colon. The last clause keeps the same shape where no banner tells it: UK "Polar Express: Christmas Eve PJ Party 2026"
(5255) and "HIGHLANDER: 40th ANNIVERSARY VHS SCREENING" (8009) carry every word of their record's title. Without it
(banner-only overlap alone) those two were lost; requiring any title relation but `overlap`/`none` lost 9 PL Vermeer and
68 UK takes. Measured: the what-if over the mirror cures the 9 DE Renoir takes to none and moves nothing elsewhere; CI
measures 49177916557 (DE) and 49187475624 (all countries) LANDABLE, TRANSIENT OK (the pinned recording holds no such
take). Pinned by `IdentityMeasuresSpec` ("a title naming another work of its banner") and the drift slice of Mephisto
Ulm's billing.

## 21. The rules, consolidated (2026-10-06)

Every rule is inventoried in [identity-resolver-rules-inventory.md](identity-resolver-rules-inventory.md): where it
lives, what it reads, what pins it, how often it fires on the five recorded corpora, and which other rule implements the
same concept. The consolidation kept every DECISION (proof below) and gave each concept one place.

### 21.1 One place per concept

- **Facts** — `FactRelations`: two years are near within `YearWindow.PublishedAdjacency` and apart only when both are
  stated; two credits are the same person, another person (same script), or other PEOPLE sharing no name's stem
  (`acrossScripts`: the agreement's listing contradiction reads one script, a correction any). Read by the agreement's
  votes and contradictions, `Agreement.equivalent`, the broadcast join's fit and credits, `Broadcast.superseded`,
  `Correction`, `PosterEvidence.editionsApart`, the acceptance rules' title-year checks and the measures.
- **A listing's shape** — `ListingShape`: a stage relay (`stagesAWork`, `billsAHouse`, `relays`), a bill of several works
  (`billsSeveral`, `billsSeveralBeside`), a festival's programme slot billed in place of a film (`programmeSlotOf`:
  "…Horror Film Festival 2026: Opening Night" — an event, and `CandidateScoring.namesOnlyAProgrammeSlot` denies the
  films that only share the slot's name), and whose facts it carries (`venueStated`). Read per call, never held per
  listing (the worker's heap carries every listing). `NonFilmEvents` (an event no database holds) reads `relays`;
  `PosterEvidence.shows` reads the relay and bill predicates; the catalogue take, the fill's guards and the refit tools
  read the rest. `Broadcast.billsAProduction` reads a family HIT's title, not a listing.
- **Catalogue provenance** — `CatalogueSources` (which ids and pages are a feed's or a listings site's catalogue),
  `Listing.factsFromCatalogue` (facts copied from one), `ListingShape.venueStated` (no catalogue page linked at all).

### 21.2 The rule registries, in order

Each stage tries its rules in a fixed order, and the order is behaviour: the first to take decides. The orders live in
code as registries (`AcceptanceRuleTable`'s rows: its `aloneRules`, in the order `Acceptance.refusals` names them, and its `pooledOrder`;
`AgreementTakes.FallThrough`); `IdentityRulesDocSpec` fails when this table and the code disagree.

| stage | # | rule | takes when |
|---|---|---|---|
| alone | 1 | season-production | the title names a season and one record is its production (pre-empts the rest) |
| alone | 2 | sole-work | the title is one first-ranked film's work, no other the title names |
| alone | 3 | favoured-calibrated | the calibration accepts it and its facts favour it over the runner-up |
| alone | 4 | exact-top-hit | an exact title that is its search's first hit, nothing against it |
| alone | 5 | segment-top-hit | a piece of the title names the first hit and stands for the whole |
| alone | 6 | sole-result | the only film a title search returns, the title naming it |
| alone | 7 | imdb-suggested | IMDb's suggestion for the title, by its year, director or as the only one |
| alone | 8 | directors-work | the credited director's film sharing the title's work |
| alone | 9 | directors-title | the credited director's film of the exact title |
| alone | 10 | dated-title | the film of the title from the year the title dates |
| alone | 11 | house-production | the record billing the work under the listing's house |
| alone | 12 | season-record | the one season record carrying the title, or of the season its screenings broadcast it in naming its work under its house (pre-empts the rest when of that season) |
| alone | 13 | relay-record | the one record of the relay's house, its stage work and the season its title, field or banner dates, learned vetoes lifted for a house named in particular (`RelayStage`; pre-empts the rest) |
| alone | 14 | relay-director | the one record under the relay's banner crediting its credited director, of the season it screens in and aired by its first screening's year, when no record bills its work under its house (docs/design/relay-director.md) |
| pooled | 1 | season-production | as alone, over the cluster's pooled evidence |
| pooled | 2 | unrivalled-calibrated | the calibration accepts it and no namesake out-fits it |
| pooled | 3 | exact-top-hit | as alone |
| pooled | 4 | imdb-suggested | as alone |
| agreement | 1 | poster-vote | one candidate a venue poster matches within 4 bits, none vetoing it |
| agreement | 2 | broadcast | the one record of the billed stage work broadcast on a screening day |
| agreement | 3 | fill | the first selected unified fill rule's film, unless a venue poster vetoes it |
| agreement | 4 | catalogue | the film the listings' own catalogue ids name |

Around them: `billsSeveralWorks` gates every acceptance rule, `editionNamed` and `takesNoBill` filter what they take; in
the agreement stage an event (`NonFilmEvents`) is asked nothing, the families' agreed film is taken before the table's
rules (and yields to `broadcast` for a listing billing a stage work), and a model take is read for correction in its
own fixed order — a superseded relay, the venue posters, the venues' programmes (only once a poster questions it), the
families (only then), `Correction.decide`.

### 21.3 Loops

Measured over the five captures (6,005 resolves), the full corpora and the hard clusters: `Families.grow` always ends
in two rounds, the second confirming; it now stops after one when the films taken merge no family (6,004 of the
captures' 6,005 resolves). `IncrementalResolver.update` takes at most 2 rounds, `IdentityMeasures.shapes` at most 6
(p99 3) — both already worklists over finite sets. The refit's `CaptureReplay.spliced` is one union-find pass. Every
other loop is a single pass, a union-find, or capped (§4 of the inventory).

### 21.4 The equivalence proof

`scripts.IdentityEquivalence <dir>` (removed 2026-10-15; in git history) wrote every cluster's decision over the five captures — the agreement over the
captured no-matches, and the resolver over the captures' listings with the agreement over that — with its members,
film, basis, fallback, agreeing families, lean, confidence, full explanation and every trace rule and candidate denial,
and each replay's thread allocation; `IdentityResolveDumpIntegrationSpec` writes every listing's decision over the
five full corpora. Each consolidation step's two runs were byte-identical to the baseline's.
