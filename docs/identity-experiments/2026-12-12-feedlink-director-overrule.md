# 2026-12-12 — one source's exact credit of a newer film's director overrules a feed link to an older namesake

- **Decision:** the owner, 2026-12-12 ("yes"): identity design, landed under `Identity-Design:` this file, measured on
  the whole corpus in every country. Stamps bump (accepted).
- **The case** (identity-flip-backlog.tsv, DE drift seeds 33 and 615; explorer run 48729679313, every move labelled
  answer/population, no lag): "Lauras Stern" at Cinema 64, Movie Magic and Thalia Berlin. Four bare listings carry
  Cineamo's link `cineamo:12697m` to the 2004 film; two Joya Thome listings credit her, the director of the 2021 film
  (TMDB 903746). `FeedLink.OverrulingSources = 2`: two sources overruled the link, so while both Joya Thome listings
  were billed the cluster took 2021; when one left, a single source stood against the link, the link held and the take
  fell back to 2004 -- and flipped back when the listing returned. Astor "Die Unbestechlichen" (seed 615) is the same
  shape.
- **Ruled out:** state levers -- StandingTakes (decision 2026-12-05: a joiner keeps the cluster's take, it does not
  pin a take against a departure), hysteresis (dropped 2026-10-19). The flip is the rule's answer to two populations,
  so the rule is what changes.
- **The rule** (`FeedLinkOverrule.creditedRival`, `VenueBacking.exactDirectorCredits`, `FeedLink.director`): after the
  two-source rule and the current-release rule (ecedac9aa, CAMOUFLAGE), a SINGLE other source overrules the link when
  it backs a rival that is NEWER than the linked film (both years known) and credits one of that rival's directors
  EXACTLY (the same name's words in any order, `PersonKey`; no transliteration or spelling slack), and the linked
  film's record credits no such director (an unknown director counts as shared: the rule does not fire). Two guards
  the existing cases forced, found by running them: the node's titles alone must name BOTH records exactly (true
  namesakes: the operator's pick between them is a coin's toss a credit settles -- DE Metro-Kino's "Billie", linked
  to the 2020 "Billie - Legende des Jazz", judged right, would otherwise move to Sheri Hagen's 2026 "Billie" that one
  Hansa Kino listing credits), and the node's own listing must neither date the linked film (as the current-release
  rule asks: Melodie's "Spider-Man" [2002]) nor credit any director of its own. The last came from the first what-if
  (2026-12-12, prod mirror, all five countries): its one move was a right->wrong, DE ScharfrichterKino's
  "Alpha (dir. Ducournau)", which Cineamo links to her 2025 film. One source credits Shiv Rawail's 2026 "Alpha", and
  the rule took it although the venue's own title credits Ducournau. A first guard, asking the venue's credit to be
  the linked film's director, did not hold: "Ducournau" alone is no same-person credit of "Julia Ducournau", and the
  second what-if moved the same take. Any director the venue credits now keeps the link (a bare listing is the
  case the rule is for). Exactly one rival must qualify.
- **An existing test changed meaning:** `IdentityResolverCasesSpec` "stand while a single source contradicts it" (Karla)
  had its one source credit the 2025 film's director exactly -- precisely the shape this rule now overrules on. Its
  source now states the year and running time only, which still stands as one claim against another.
- **Why narrow:** a year alone names every film of that year, and a near spelling may be another person, so ordinary
  single-source disagreement still stands as one claim against another ("Kohlhiesels Töchter"). A director credit is
  the strongest fact a listing carries about which namesake it bills; an operator picking a TMDB record from a search
  is likeliest to pick the older, better-known namesake, so only the newer rival is admitted. The two-source and
  current-release rules are unchanged. It reads only values the overrule already has (the pool's records, the title
  groups' listings): no new pass, stage or state.
- **Tests:** `IdentityResolverCasesSpec` "A feed's TMDB link ..." -- fires (one source credits Joya Thome, the 2004
  link overruled, 903746 taken); does not fire on a year-only source, a transliterated credit ("Joya Tome"), an older
  rival, a director the linked film shares; two sources still overrule as two sources.
- **Measured:** see "Result" below.

## Result

(filled in after the what-if and the full measure)
