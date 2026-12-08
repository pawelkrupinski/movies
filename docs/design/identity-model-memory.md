# The identity model's memory per film

The owner, 2026-12-08: shrink the identity model's memory per film, as the lasting fix for the workers' heap growth.
Design and record: what the model holds, what each candidate change would cut per unit of complexity, and the stages
taken. Every stage is TAKE-NEUTRAL (the same takes, proved by `scripts/identity-what-if` over all five countries). The
identity stamps did NOT carry: stages 1 and 2 (342ee7d186, d96d68acc4) landed in a batched push that wrote no carry rows,
and stages 4 and 6 change a record codec (`IdentityAnswerBson`), which a what-if never carries; each deploy re-resolves
what its bumped stamps reach (the owner, 2026-11-30: that cost is no reason to avoid a change). R1 (no temporary wrong resolves) and R3 (new facts always wake) are untouched: no stage changes
what is decided or when, only how a held value is laid out or shared.

## 1. The evidence

Heap dumps of 2026-12-07 22:31, read with headless Eclipse MAT 1.17 (retained sizes; a field's EXCLUSIVE retained size
counts only what nothing else reaches, so values shared between two maps show under the corpus, not under either map).

|                         | worker-uk | worker-de |
|-------------------------|-----------|-----------|
| live heap               | 512 MB    | 446 MB    |
| `LiveCorpus` retained   | 130.7 MB  | 122.2 MB  |
| records held (`records`) | 35,171   | about 41k |
| nodes held              | 8,519     | –         |
| listings held           | 39,318    | –         |

probe: MAT `show_retained_set 0x<LiveCorpus>` and `oql "SELECT x.services$identity$LiveCorpus$$records._size ... FROM services.identity.LiveCorpus x"` over the dump,
base: 2026-12-07 22:31 dumps (`requested-1796682702737.hprof` UK, `requested-1796682716215.hprof` DE), figures as in the table.

Old gen levels off within a pod at 434-440 MB (growth, not a leak), and full GCs rose from about 3 to 10-40 an hour when
about 100 UK venues moved off Flicks (UK films 1954 -> 2760, listings flat at about 28k). The cost per unit is the same in
both countries; the unit that grows is the CANDIDATE FILM: every film a held node's search names keeps a record, a base
candidate, a candidate, its best hits and its index entries.

## 2. The breakdown

### 2.1 The top contributors (UK, retained)

| # | what | UK | DE | per unit |
|---|------|----|----|----------|
| 1 | the film records (`Film`, shared by `records`, `base`, `candidates`) | 41.3 MB | 47.4 MB | 1.17 KB a film |
| 2 | the node evidence's `MeasuredListing`s (`measured` 20.0 + `published` 8.4) | 28.4 MB | 19.4 MB | 3.3 KB a node |
| 3 | `bestHits` (a film's best hit per question; the `Hit`s alone 5.5 MB) | 8.4 MB | 9.5 MB | 240 B a film |
| 4 | `reachers` (the nodes reaching each film) and `nodes` (`LiveCorpus.Node`) | 6.2 + 6.2 MB | 3.5 + 4.8 MB | 176 B a film |
| 5 | `filmsByKey` (the films filed under each own-title key) | 5.0 MB | 5.7 MB | 140 B a film |

Then `records`, `base`, `candidates` (2.4-2.7 MB each: the LongMaps' arrays, an `Answer` and a `Candidate` a film),
`named` 2.5, `members` 2.5, `askers` 2.2, `groups` 1.7, `listings` 1.5, `groupView` 1.3 MB.
probe: MAT `oql "SELECT x.<field>.@retainedHeapSize ... FROM services.identity.LiveCorpus x"` (one column a field) and
`show_retained_set SELECT OBJECTS x FROM services.identity.measures.Film x;`, base: the 2026-12-07 dumps, figures as in the table.

### 2.2 A film record, field by field (UK, retained over all 35k)

cast 7.8 MB (`FilmCast`: an `int[]` per name inside an `int[][]`, 230,303 name arrays) · alternativeTitles 5.9 · the
`Film` objects themselves 5.7 (160 B each, of which 76 B are the 19 lazy-cache slots, null on a resident record) ·
directors 3.1 · countries 2.8 · releases 2.7 · title forms 2.2 (computed on 1,103 RESIDENT records: a leak, below) ·
releaseCountries 1.9 · popularity 1.4 (a `Some` and a `Double`) · released 1.3 · originalTitle 1.3 · title 0.9 ·
originalLanguage 0.6 (the `Some`s; the code is interned) · year 0.6 · runtime 0.5 (the `Some`s).
probe: MAT `show_retained_set SELECT OBJECTS x.<field> FROM services.identity.measures.Film x;` per field, base: the
2026-12-07 UK dump, figures as listed (DE: cast 8.3, alternativeTitles 6.9, directors 3.6, countries 3.2, forms 2.8 MB).

Held but never read after its resolve: the title forms of those 1,103 records (`LiveCorpus.retitle` handed
`CorpusContext.titlesByFacts` the resident records, whose lazy caches then stayed with them; every other reader gets a
fresh copy, the corpus's own rule since `candidate(id)`). Held twice: every film's `Candidate` (35,171 in `base` and an
equal one in `candidates`: a refile makes a new base candidate, and `candidates` kept its older equal one). Wrapper
overhead: the cast's array per name, the `Option`s of the small fields, a `List` cell per title, director and country.

### 2.3 A node's evidence

Each node's `Evidence` caches `measured` and `published` (two `MeasuredListing`s of 248 B, 45 lazy-cache slots each), and
their caches, filled by the regions that resolve the node and by the corpus's own reads (`groups` holds `measured`):
shapeWords 3.5 MB, ownForms 2.9, billedWorks 2.8, billedTitles 2.6, numberedShapes 2.3, bannerCuts 1.4, ... (UK).
`CorpusContext.evidenceOf` says why: what it caches is computed once. The learned decorations are one non-empty instance
in prod, so `published` (decorations dropped) is never equal to `measured` and cannot share it.

## 3. The candidate changes, ranked by MB per unit of complexity

| stage | change | UK | DE | complexity |
|-------|--------|----|----|------------|
| 1 | `FilmCast` held as ONE `int[]` (each name its count of pairs, then its pairs) | 4.5 MB | 4.8 MB | none: one class's private layout |
| 2 | lean resident records: `retitle` reads fresh copies; one `Candidate` a film | 2.8 MB | 3.6 MB | none: two lines, the corpus's own rule |
| 3 | lean node evidence: `evidenceOf` hands a copy, as `candidate(id)` does | about 7 MB (measured, 4.2) | about 5 MB | small code; +4-5% resolve CPU (measured, 4.2): NOT TAKEN |
| 4 | a record's interned small values: year / runtime / language `Some`s, country codes | 3.9 MB | 4.5 MB | small: the two decoders |
| 5 | a `Film`'s 19 lazy caches behind one holder | 2.5 MB | 2.9 MB | small, but one more indirection |
| 6 | `bestHits`' hits hold their record's own title, original title and year | up to 3.6 MB | up to 4.1 MB | small: one pure function |
| 7 | the per-film index sets (`reachers`, `filmsByKey`, `reachedByKey`) unboxed | 8.1 MB (measured, 4.5: `reachedByKey` alone) | 4.4 MB | small: one set type, the node's own array |

probe (stages 1, 2, 4, 5): the MAT field queries of 2.2 over the next dump, base: 2026-12-07 22:31, the field figures of 2.2;
stage 1 = the cast's `int[][]` + `int[]` (6.94 MB) less one array a cast (230,303 names, 1.12 pairs a name over a 500-array
sample: 2.46 MB); stage 2 = the leaked forms (2.0 MB on the 1,103 resident records) + one `Candidate` a film (0.84 MB).
probe (stage 3): `scripts/identity-boot-cost --runs 5` (CPU) and the held-evidence probe of 4.2 (memory), base: 28.4 MB UK /
19.4 MB DE of `MeasuredListing`s, after: measured in 4.2, not taken.
probe (stages 4, 6): the MAT `show_retained_set` queries of 4.3 and 4.4 over the 2026-12-07 dumps, base and figures there.
probe (stage 7): the MAT `show_retained_set` queries of 4.5 over the 2026-12-07 dumps, base and figures there.

Stage 3 is the largest single cut but reverses a deliberate trade (each region would recompute its nodes' caches), and
what it frees depends on which caches the corpus's own reads and the title groups' readers (`VenueBacking`) still fill on
the resident objects: it needs its CPU measured before it is chosen. Stage 5 adds an indirection a reader must hold,
which the simplicity rule weighs against 72 B a film. The owner decides on 3-7.

## 4. The chosen stages

Stages 1 and 2: the most memory for no added concept, take-neutral by construction (a layout and a sharing change).

### Stage 1: a film's cast in one array

`FilmCast` held each name's pairs as an `int[]` inside an `int[][]`: about 190 B of array headers a cast beyond the pairs.
It now holds one `int[]`, each name's count of pairs and then the pairs; `namedBy`, `pairs` (the stored form), `equals`
and `hashCode` (still `Arrays.deepHashCode`'s value of the old layout) read it name by name. `ListedCast.namesPairs`
takes the name's range.

- test: `CastEvidenceSpec` "be held in ONE array": a ten-name cast within 112 bytes (JOL `GraphLayout`; 312 before),
  and the pairs and hash an array per name gave.
- measured: probe: `scripts/sbt-warm "identity/testOnly services.identity.CastEvidenceSpec -- -z ONE"`, base: e9b91c7499
  312 B a ten-name cast, after: 112 B. In prod: probe: MAT `show_retained_set SELECT OBJECTS x.cast FROM services.identity.measures.Film x;`,
  base: 7.8 MB UK / 8.3 MB DE (2026-12-07), after: not yet measured (the next dump after the deploy; 3.3 MB projected).

### Stage 2: resident records stay lean

`retitle` handed `titlesByFacts` the resident base candidates (`base.get`); it now hands fresh copies (`base.get(_).map(fresh)`),
as every other reader of a record gets. And `recandidate` holds the base candidate itself in `candidates` whenever the film
has no venue titles: always the base's own instance, even when equal to the one held (a refile makes a new base
candidate), the moved-film check unchanged (`next != held`).

- test: `LiveCorpusSpec` "hold its records LEAN": over six seeded event sequences, no title form is held beside the node
  evidence (5-8 before), and the candidates held are one a film plus one a retitled film (2 a film before).
- measured: probe: `scripts/sbt-warm "identity/testOnly services.identity.LiveCorpusSpec -- -z LEAN"`, base: e9b91c7499 seed 1
  20 candidates for 10 films and 5 title forms on records, after: 10 and 0. In prod: probe: MAT
  `show_retained_set SELECT OBJECTS x.forms$lzy1 FROM services.identity.measures.Film x;` and the `Candidate` count, base:
  2.2 MB of forms and 70,342 candidates UK (2026-12-07), after: not yet measured (the next dump).

### Projected

UK old gen after GC: the dump's 512 MB live heap less stages 1 and 2 (7.3 MB) is about 505 MB, and the 434-440 MB
plateau about 427-433 MB; with stage 3 at its upper bound, about 410 MB.
probe: the worker's `jvm_memory_used_bytes{area="heap",id="G1 Old Gen"}` after a full GC, a week after the deploy, base:
434-440 MB (2026-12-07), after: not yet measured.

## 4.2 Stages 3, 4 and 6 (the owner, 2026-12-08: "3 (measure CPU first), 4 and 6")

### Stage 3: measured, not taken

`evidenceOf` handing `evidence.copy()` was built and measured, then left out: it costs about the 5% of resolve CPU the owner
set as the bar, and frees about a third of what the table first said. Half of what a region's resolve caches on the
resident evidence comes back anyway: the title groups (`groups`, read by `VenueBacking` through `titleGroup`) hold the
resident `measured` listings, and every region reading a group fills their caches.

- CPU: probe: `scripts/identity-boot-cost --runs 5` over the 92 pinned slices, base: c128af0322 resolve 24.40 MB and 17.44 ms
  a family, boot 29.60 MB and 17.51 ms, after (the copy): resolve 25.45 MB (+4.3%, deterministic) and 18.38 ms (+5.4%), boot
  30.63 MB (+3.5%) and 18.24 ms (+4.2%); boot-steady unchanged.
- memory: probe: a JOL walk of `LiveCorpus.heads`' evidence after `resolveRegion` over the same slices (the region reading
  the resident evidence vs a copy; a throwaway runMain, not kept), base: 13.2 MB held after the events, 27.5 MB after a
  resolve, after: 20.7 MB with the copy (-25%). On prod's 28.4 MB UK / 19.4 MB DE of `MeasuredListing`s: about 7 / 5 MB.
- A cheaper shape would have to keep the caches the title groups' readers need and drop the rest: a split of
  `MeasuredListing`'s 45 caches, a concept to hold, for a few MB. Not proposed.

### 4.3 Stage 4: a record's small values shared

`RecordValues` (immutable tables, built once) holds one `Some` per year and runtime below 2200, one per ISO 639-1 language,
one `List` per single ISO-3166-1 country and one `String` per code; both record decoders (`IdentityAnswerBson.recordOf` /
`hitOf`, `TmdbFilmRecord.parse`) hand those out in place of what they decoded.

- test: `IdentityAnswerBsonSpec` and `TmdbFilmRecordSpec` "share its small values": two decodings hold one instance of each,
  and a second equal record (roots) holds 448 bytes beside the first.
- measured: probe: `scripts/sbt-warm "identity/testOnly services.identity.IdentityAnswerBsonSpec -- -z small"`, base: c128af0322
  the four values apart, after: 448 B a second record, all shared. In prod: probe: MAT `show_retained_set SELECT OBJECTS x.year
  FROM services.identity.measures.Film x WHERE x.year.value != null` (and `runtime`, `originalLanguage`, `countries`; single
  lists `AND x.countries.value.next.head = null`), base: 2026-12-07 UK year 0.55, runtime 0.53, language 0.56, single-country
  lists 1.84 MB (28,681 of 35,936), multi-country codes 0.42 MB (17,319 Strings): 3.9 MB UK; DE 0.63 + 0.60 + 0.64 + 2.10 +
  0.50 = 4.5 MB. after: not yet measured (the next dump).

### 4.4 Stage 6: best hits on their record's strings

A recorded film's hits restate its record (both decoded from one stored document), so `refile` holds them through
`Film.sharingRecord`: each hit's title, original title and year the record's own instances where equal, the same map when
all are. What `Candidate.of` reads is unchanged; nothing is dropped, so a record that later reads otherwise still finds
the hits whole. (Keeping only some fields was the table's first idea; a record can be re-read as awaited, when
`Candidate.of` needs the hit's title again, so dropping them would not be take-neutral.)

- test: `LiveCorpusSpec` "hold a recorded film's best HITS on its record's own title and year": over six seeds, with hits
  and records decoded from raw BSON as the store does, no `String` or `Some` held by a recorded film's hits beside its record.
- measured: probe: `scripts/sbt-warm "identity/testOnly services.identity.LiveCorpusSpec -- -z HITS"`, base: 43c9e2bbb5 every
  hit's title held beside its record's, after: none. In prod: probe: MAT `show_retained_set SELECT OBJECTS x.title FROM
  services.identity.vocabulary.Hit x` (and `originalTitle`, `year`), base: 2026-12-07 UK 45,789 hits, all held by `bestHits`:
  titles 1.11, original titles 1.82, years 0.70 = up to 3.6 MB (DE 52,202 hits: up to 4.1 MB), freed where a hit equals its
  record; after: not yet measured (the next dump).

Projected with stages 1, 2, 4 and 6: the UK plateau of 434-440 MB about 423-430 MB.
probe: the worker's `jvm_memory_used_bytes{area="heap",id="G1 Old Gen"}` after a full GC, a week after the deploy, base:
434-440 MB (2026-12-07), after: not yet measured.

## 4.5 Stage 7: each node's reached films unboxed (the owner, 2026-12-08: "7 if 3 disappoints")

The table's three index sets, measured one by one before building anything, were not what their names suggested:

- `reachedByKey` (per title key, each node's reached films) held `live.reached.toSet`: a boxed `Set[Int]` per node, made
  from the node's own unboxed array. 8.07 MB UK (156,725 `Integer`s, 52,018 trie nodes) and 4.37 MB DE; MAT's field
  figure missed it, the sets being shared with the `reachedView` and the slices that read them.
- `filmsByKey`: 5.0 MB UK, but its keys (strings) and map nodes are most of it; the boxing is 1.35 MB (39,743 `Integer`s),
  95% of the sets one film (`Set1`, 32 B with its `Integer`). An array set is 40 B for one member: NOT TAKEN, it would grow.
- `reachers`: a set of node keys a film, references, nothing boxed: out of this stage.

So stage 7 is `reachedByKey` alone: a node holds its reached films as a `tools.SortedIntSet` (one ascending `int[]`, a
binary-search `contains`), and `reachedByKey` files that instance itself. It equals, and content-hashes as
(`ContentHash`: sets order-free by member), the `Set[Int]` it replaces, so the slices, their digests and every
decision read the same values; `billedFilms` reads the members ascending, the order the node's `Seq` gave.

- test: `LiveCorpusSpec` "hold each node's reached films UNBOXED by title key": over six seeds, no `Integer` held by
  `reachedByKey` (8-11 a seed before); `SortedIntSetSpec`: equal to and hashing as the `Set[Int]` of its members.
- measured: probe: `scripts/sbt-warm "identity/testOnly services.identity.LiveCorpusSpec -- -z UNBOXED"`, base: 711ddb0140
  seed 1 10 `Integer`s, after: 0. In prod: probe: MAT `show_retained_set SELECT OBJECTS n.value FROM
  scala.collection.mutable.RedBlackTree$Node n WHERE n.value.elem1 != null UNION (SELECT OBJECTS n.value FROM
  scala.collection.mutable.RedBlackTree$Node n WHERE n.value.rootNode != null)` (the sets valued trees hold: 7,908 UK),
  base: 2026-12-07 8.07 MB UK / 4.37 MB DE, after: not yet measured (the next dump; about 16 B a node, the set's own
  object, projected).
- CPU: probe: `scripts/identity-boot-cost --runs 5`, base: 711ddb0140 resolve 23.12 MB and 18.11 ms a family, boot
  28.07 MB and 17.80 ms, boot-steady 8.85 MB and 5.99 ms; after: dd65d9f02c resolve 23.12 MB and 17.89 ms, boot 28.08 MB
  and 18.12 ms, boot-steady 8.84 MB and 6.03 ms (bytes within 0.1%, times within 2%, both ways).
- `LiveCorpus`'s frozen `fanout` row (13) is left: `SortedIntSet` is data (immutable, no effect), so it moves no
  collaborator count, and cutting four collaborators is a split of the corpus's refresh steps, not this stage.

Projected with stages 1, 2, 4, 6 and 7: the UK plateau of 434-440 MB about 415-422 MB.
probe: the worker's `jvm_memory_used_bytes{area="heap",id="G1 Old Gen"}` after a full GC, a week after the deploy, base:
434-440 MB (2026-12-07), after: not yet measured.
