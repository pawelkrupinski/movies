# Listing and film text forms: read once per side, not per pair

Approved by the owner on 2026-12-06 as a staged plan. A JFR profile of the UK convergence leg showed no hotspot (no own
method above 2.2% of `identityTick`), but regex was about 20% of its CPU over some 20 call sites, and `ListingScoring`
about 32% inclusive over dozens of measures. The root cause is one shape: the measures re-derive the same LISTING and FILM
text forms (deburred tokens, keys, a title's work before its subtitle) for every (listing, candidate) pair they weigh,
and a film's titles run to dozens of alternatives.

The fix is the one `MeasuredListing` and `Film` already use for `ownForms`, `shapes` and `titleKeys`: each side's forms
are read off its titles once, as plain immutable values, and the measures read them. No memo map, no cache with state
of its own, no thread local; a `lazy val` of a case class is computed once from its fields and never written again.

## The probe

Every stage is measured the same way, base and head back to back on one machine:

- probe: `scripts/gov-run --job convergence-local --cores 4 --mem 8 -- scripts/convergence-local.sh --i-need-a-local-leg uk convergenceUkWithoutOrder`
  with `JDK_JAVA_OPTIONS=-XX:StartFlightRecording=...,settings=profile`; the figures are the leg log's
  `identityTick done in W s, cpu C s` lines (summed over the boot's ticks) and the JFR `jdk.ObjectAllocationSample`
  weight inside the ticks, folded by streaming `jfr print` (never a whole recording in memory).
- The stop rule: stage 2 starts only when stage 1 cut `identityTick` CPU by 10% or more; each later stage needs 5%.

## Stage 1: works, edition words and title words

What moved to once per side:

- `WorkMeasures.ListingWorks` (on `MeasuredListing.titleWorks`): the own titles' and the original's keys, their works
  before a first comma, colon or dash, the pieces a dash parts, the works before a subtitle dash.
- `WorkMeasures.FilmWorks` (on `Film.titleWorks`): each title's work before a subtitle dash, keyed, the own titles'
  works, and the leading works keyed with their word counts. `billsWorksOfTwoTitles` had keyed every alternative
  title's work per pair.
- `MeasuredListing.editionWords`, read against the existing `Film.titleWords` by `DecorationWords.editionBilled`: the
  runtime measure's edition test tokenised every title of the film per pair.
- `ListingShape.showsOwnRecord` reads `Film.titleWords` instead of tokenising the film's titles per call.

Equivalence: `TitleWorksEquivalenceSpec` (worker) reads every scored (listing, film) pair of the five unmatched-cluster
captures and every drift slice by the new forms and by a frozen copy of the per-pair code: 55,222 pairs, byte-identical
at 4ced4e27b6. The spec and its copy were retired in the same landing.

Measured (identityTick over the boot's ticks, CPU-s; allocation in the ticks):

- probe: the leg above (pinned pair 47511710417), base: 2026-12-06, 9659da678d, identityTick CPU 463.1 s over all ticks
  (342.7 s in the boot's three), wall 128.2 s in the boot's three; allocation sampled under `resolveRegion` 594 GB.
- after: 2026-12-06, 4ced4e27b6, identityTick CPU 442.5 s over all ticks (-4.4%; 321.2 s in the boot's three, -6.3%),
  wall 115.7 s in the boot's three; allocation under `resolveRegion` 510 GB (-14%). `WorkMeasures.workOf` (4.4% of the
  resolve's own first frames) and `DecorationWords.billsAnEdition` (1.4%) left the profile; `deburr` fell from 3.5% to 1.8%.
- what-if (pl de uk es us, base 9659da678d, head 4ced4e27b6): 0 takes moved in every country, transient OK.

The ticks split the boot's work differently from run to run on a loaded machine (the base's first tick took 219 CPU-s,
stage 1's 251), so the sum over all ticks is the figure compared, one run each.

Decision: STOP. Stage 1 cut identityTick CPU by 4.4%, under the 10% stage 2 needed. In the after profile no own first
frame under the resolve is above 2.3% (`isTokenRun` 2.3%, `containment` 2.2%, `TitleSeason.of` 2.0%, `BillingPieces.pieces`
1.3%), so no single next form holds the share this stage removed.
