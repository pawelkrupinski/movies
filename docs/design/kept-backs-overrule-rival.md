# A kept listing backs the rival of an overruled feed link

Landed 2026-12-12, approved by the owner the same day. It is the identity design change behind
`FeedLinkOverrule.overruleBySources` and `SourceCannotLinks.keptBesideOverruled`, and the "overrule" note in
`Authority`'s provenance table.

## What changed

- **(a) A kept listing counts toward overruling a feed link to its rival.** A present listing's TMDB-keyed feed link is
  overruled when at least `FeedLink.OverrulingSources` (2) other sources back a rival film the title names. Until now
  only PRESENT sources counted (`Authority.Act.Overrule`). The rival's backers are now counted as corroborating the
  rival (`Authority.Act.Corroborate`), and a kept listing (`Listing.kept`) may corroborate.
- **(b) `KeptOverruledApart` applies only when the kept node's film is not the overrule's rival.** A kept node held to
  the very film the overrule names agrees with the present sources. It is no longer kept apart from the overruled node.
- **Unchanged:** whether a link STANDS is still decided by the present sources alone. A kept listing never keeps a link
  standing against its rivals (DE "Eternity", 871125cf7), and a kept node pulling toward any film other than the rival
  is still kept apart.

## Why

Retention exists so that a departure moves nothing: a kept listing keeps the family deciding as if its venue were still
there. The overrule did not follow that. DE "Lauras Stern", drift seed 33: Cinema 64's Cineamo entry links the 2021 film
(tmdb:903746). Movie Magic and Thalia Berlin back the 2004 film (tmdb:12697), which overrules the link. When Movie
Magic's scrape was away, its listing was kept but no longer counted. The rival fell to one source, the link stood, and
the three venues flipped 2004 -> 2021 -> 2004 over the sequence (3 flips). Under (a) alone, the kept node of the 2004
film was still kept apart from the node overruled toward that same film, so (b) is needed too.

R1 (no temporary wrong resolves): the gap now keeps the take the full data makes. `KeptOverruledApartSpec`'s gap case
puts one present source and one kept source behind the rival, over 32 seeds. At origin/main the linked listings took
the linked film. At the change they take the rival on every seed and never the linked film.

## Measure

- Drift slice `test/resources/fixtures/drift-slices/de/cinema-64-lauras-stern-4bb3f036` (seeds 1-12 and 33): flips
  3 -> 0. The three `identity-flip-backlog.tsv` rows are struck.
- `scripts/identity-what-if --all`, all five countries, against origin/main 1b65c9e34: WHATIF_RESULTS.
- `scripts/identity-measure --all-countries` (CI, whole corpus): MEASURE_RESULT.

The stamps re-decide (no carry). The owner accepts the cost of re-evaluation.
