# A kept billing tops up a feed link's overrule

Landed 2026-12-12, approved by the owner the same day (as "(a) a kept listing counts toward overruling a feed link to
its rival", narrowed by the measure below). The code is `FeedLinkOverrule.overruleBySources`, with a note in
`Authority`'s provenance table.

## What changed

A present listing's TMDB-keyed feed link is overruled when at least `FeedLink.OverrulingSources` (2) other sources back
a rival film the title names. Until now only PRESENT sources counted. Now a rival's count is the present sources, topped
up by the kept billings (`Listing.kept`) of the listing's OWN title group (`IdentityMeasures.titleGroups`), and only
where a present source already backs that rival. A kept billing never starts an overrule alone. It never keeps a link
standing either: whether the link stands is still the present sources' say (DE "Eternity", 871125cf7). `KeptOverruledApart`
is unchanged.

## Why

Retention exists so that a departure moves nothing: a kept listing keeps the family deciding as if its venue were still
there. The overrule did not follow that. DE "Lauras Stern", drift seed 33: Cinema 64's Cineamo entry links one film, two
other venues back the other and overrule it. With Movie Magic's scrape away, its listing was kept but no longer counted,
the rival fell to one source, the link stood, and Cinema 64, Movie Magic and Thalia Berlin flipped (3 flips, backlog
rows of 2026-12-11).

R1, no temporary wrong resolves: `KeptOverruledApartSpec`'s gap case puts one present source and one kept source behind
the rival, over 32 seeds. On main the linked listings take the linked film. With the change they take the rival every
time, never the linked film.

## The forms measured (DE, `scripts/identity-measure --countries de`, base 0903a37a82, pinned recording 47718159681)

| form | cures Lauras Stern | DE model moves |
|------|--------------------|----------------|
| prototype: kept counts toward any rival; `KeptOverruledApart` skipped when the kept node holds the rival (b) | yes | 18 lost (Dune), 15 gained, 1 new wrong: NOT LANDABLE |
| (a) alone: kept counts toward any rival | yes | 18 lost ("DUNE: PART THREE" 1170608 -> none) |
| (a), own title group only | yes | the same 18 lost |
| (a), own title group, only topping up a present source (landed) | yes | 0 |
| control: a comment-only change | -- | 0 |

- **(b)** joined kept nodes to overruled ones they agree with. That served "Heimsuchung" at 14 venues the 2019 film
  (Babylon Hagen's judged wrong: the venue bills Schlöndorff's 2026 film), and Neues Regina's "CHARLIE UND DIE
  SCHOKOLADENFABRIK (1971)" Burton's 2005 film. (a) alone cures Lauras Stern, so (b) was dropped.
- **Dune:** under (a), kept billings with no present source behind them started overrules. They took the take from 18
  "DUNE: PART THREE" listings (base: pooled into 1170608 by same-film x634; head: below threshold, a sibling's denial
  withdrawing the match). Requiring a present source removed every move.

## The whole measure (landed form)

- `scripts/identity-what-if --all`, all five countries (base 0406254886, head a129609342): 0 takes moved in each, TRANSIENT OK in each (UK run
  `--offline`: the base side's 60 live asks all failed, twice).
- `scripts/identity-measure --all-countries` (CI run 49008449791, whole corpus): LANDABLE, 0 moves at
  the model and final stages in every country, TRANSIENT OK in every country.
- Drift slice `test/resources/fixtures/drift-slices/de/cinema-64-lauras-stern-4bb3f036` (seeds 1-12 and 22): red on
  main (3 flips on seed 22), clean with the change. Its three `identity-flip-backlog.tsv` rows are struck.

## Why the what-if and the measure disagreed

On the prototype the what-if moved 0 DE takes, and the CI measure moved 34 at the model stage. They read different
corpora:

- The measure resolves the pinned recording: 24576 billed listings plus prod's kept set captured beside it
  (`prod-retained-de.json.gz`, 8056 lines; 31765 listings in all). Those kept "Dune", "Dune: Part Two" and
  "Heimsuchung" billings drove the moves.
- The what-if resolves today's prod mirror, and its kept set does not hold those billings.
- `identity-slice` with `--recording` resolves the billed listings only (24576), so it could not reproduce them either.
- The moves were model-stage only. The measure's final takes moved 0 at every step.

A change about kept listings needs the CI measure. A clean what-if or slice does not cover the kept set.

The identity stamps re-decide (no carry).
