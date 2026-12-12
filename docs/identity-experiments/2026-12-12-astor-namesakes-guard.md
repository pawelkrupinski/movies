# 2026-12-12 — a bare title naming two films joins no decorated sibling by the title-segment link — PARKED (tags `experiment/astor-namesakes`, `experiment/astor-namesakes-narrow`)

- **Decision:** the owner, 2026-12-12: option (c). Change no resolver rule; record Astor as a known population flip
  (the slice committed, a `population` row in `identity-flip-backlog.tsv` beside the existing `drift` row for seed 615).
  Code kept as the tags `experiment/astor-namesakes` (481b105493, the prototype) and `experiment/astor-namesakes-narrow`
  (acb76cbcd6, variant (b) on top of the prototype).
- **The case:** DE drift seed 615, Astor Grand Cinema "Die Unbestechlichen" (a bare title, no facts), 891 -> 117 -> 891 as
  Cineplex Hamm's "The Untouchables - Die Unbestechlichen" (117) and ZOO PALAST's credited 1976 billing (891) arrive.
  A POPULATION effect, not incremental state: {Astor} -> 891; {Astor, Hamm} -> 117 (Astor joined to Hamm's own match by
  the tier-4 `title-segment` must-link, `ConstraintEdges.titleLink`, ConstraintEdges.scala:123-125); {Astor, Hamm, ZOO}
  -> 891 (the tier-1 `same-title` link to ZOO wins and cannot-links ZOO from Hamm). The input gate's hold on ZOO only
  decides when the arrivals happen. Prod never flipped it in 14 days (`flip-timeline`: no take change; prod serves 891).
- **The rule (prototype):** a bare node whose title names TWO takeable films (own, original or TMDB-alternative: 891
  exact, 117 alternative) is not joined to a decorated sibling by the segment link (`ConstraintEdges.namesakes`).
  **(b):** the same, but only where the bare listing's own search rank-1 film differs from the decorated sibling's film.
- **Variants** (same base for every number; both cure Astor: arrival walk passes, full-DE seed 615 0 flips):

  | | prototype | (b) narrowed |
  |---|---|---|
  | CI measure, final moved | 0 in all 5 | 0 in all 5 |
  | model lost (pinned recording) | PL 9, DE 2 | PL 7 (+1 gained), DE 1, UK 2 |
  | what-if DE model / final | 3 / 4 | 2 / 2 |
  | what-if UK | model: Fishguard right-lost; final 0 | model: Fishguard right-lost; final right-lost 3 (Cosi fan tutte 1702775 -> none: Empire Halstead, Fishguard, Riverside Woodbridge) |
  | DE moves | LIEBE x2 456935 -> none; IL KINO none -> 82485; Kurbelkiste "Transit" none -> 471853 | LIEBE x2 456935 -> none only |
  | blast radius (listings reachable) | PL 41/95, DE 120/173, UK 35/116 | PL 11/49, DE 5/57, UK 13/107 |

- **Judgements (evidence; no rows written):** IL KINO "TRANSIT - STORIES OF TRAVELLERS AND MIGRANTS" -> 82485 is WRONG
  (title and one OmeU slot only; its kinoheld slug is a programme; 82485 is Negret's 2012 thriller at 39%; none is
  right). Theatr Gwaun Fishguard "Romeo and Juliet" -> 1702789 is RIGHT (synopsis "The Royal Ballet", 2h50 with two
  intervals; siblings take it; identity-judgements.tsv line 2176), so its model loss is a real right-lost in both variants.
- **Why parked:** both variants lose judged-right takes (Fishguard in both; (b) also loses three right UK final takes)
  and the prototype adds one new wrong final take (IL KINO), against a flip prod has never shown. The cost outweighs a
  cure for an arrival-order-only shape.
- **Next angle:** a signal other than the namesakes test that keeps decorated-relay siblings (Fishguard's "Royal Ballet"
  relays) joined, or the Grinch family's contested-family-takes-no-film stage (flip-unification stage 5), which may cure
  both shapes together. Strike the backlog rows when the listing stops flipping.
