# The identity model's memory per film

The owner, 2026-12-08: shrink the identity model's memory per film, as the lasting fix for the workers' heap growth.
Design and record: what the model holds, what each candidate change would cut per unit of complexity, and the stages
taken. Every stage is TAKE-NEUTRAL (the same takes, proved by `scripts/identity-what-if` over all five countries), so the
identity stamps carry; R1 (no temporary wrong resolves) and R3 (new facts always wake) are untouched: no stage changes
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
| 3 | lean node evidence: `evidenceOf` hands a copy, as `candidate(id)` does | up to 20 MB | up to 15 MB | small code; CPU cost unmeasured |
| 4 | a record's interned small values: year / runtime / language `Some`s, country codes | 3 MB | 3.5 MB | small: the two decoders |
| 5 | a `Film`'s 19 lazy caches behind one holder | 2.5 MB | 2.9 MB | small, but one more indirection |
| 6 | `bestHits` keeps only what `Candidate.of` reads of a hit | up to 5 MB | up to 6 MB | moderate |
| 7 | the per-film index sets (`reachers`, `filmsByKey`, `reachedByKey`) unboxed | up to 5 MB | up to 5 MB | moderate |

probe (stages 1, 2, 4, 5): the MAT field queries of 2.2 over the next dump, base: 2026-12-07 22:31, the field figures of 2.2;
stage 1 = the cast's `int[][]` + `int[]` (6.94 MB) less one array a cast (230,303 names, 1.12 pairs a name over a 500-array
sample: 2.46 MB); stage 2 = the leaked forms (2.0 MB on the 1,103 resident records) + one `Candidate` a film (0.84 MB).
probe (stage 3): a dump after it deploys, `show_retained_set SELECT OBJECTS x FROM services.identity.measures.MeasuredListing x;`
and the worker's drain time (`identity_model_drain_seconds`) and CPU, base: 28.4 MB UK / 19.4 MB DE, CPU not yet measured.
probe (stages 6, 7): MAT `oql` per field over the dump, base: the 2026-12-07 field figures of 2.1, not yet measured past them.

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
