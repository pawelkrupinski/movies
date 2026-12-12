# 2026-12-12 — one source's exact credit of a newer film's director overrules a feed link to an older namesake — DROPPED (tag `experiment/feedlink-director`)

- **Decision:** the owner, 2026-12-12: dropped ("see if you can find another way"); investigate the agreement stage's
  take instead. The code is kept as the tag `experiment/feedlink-director` (`git log main..experiment/feedlink-director`:
  the rule 7d047b5ff3, its two guards 5f0ee4b42b and deb98142c6, the drift slice cd35f0039d).
- **The case** (`identity-flip-backlog.tsv`, DE drift seeds 33 and 615; explorer run 48729679313): "Lauras Stern" at
  Cinema 64, Movie Magic and Thalia Berlin. Four bare listings carry Cineamo's link `cineamo:12697m` to the 2004 film;
  two Joya Thome listings credit her, the director of the 2021 film (TMDB 903746). `FeedLink.OverrulingSources = 2`:
  while both Joya Thome listings were billed, two sources overruled the link and the cluster took 2021; when one left,
  one source stood against the link and the take fell back to 2004, flipping back when the listing returned. Astor
  "Die Unbestechlichen" (seed 615) is the same shape.
- **The rule** (`FeedLinkOverrule.creditedRival`, `VenueBacking.exactDirectorCredits`, `FeedLink.director`): after the
  two-source and current-release rules, a SINGLE other source overrules the link when it backs a rival NEWER than the
  linked film (both years known), credits one of that rival's directors exactly (`PersonKey`, words in any order, no
  spelling slack), and the linked film's record credits no such director. Exactly one rival must qualify.
- **Guards the cases forced:** the node's titles must name both records exactly (true namesakes only: DE Metro-Kino's
  "Billie", judged right on its 2020 link, would otherwise move to the 2026 "Billie" one Hansa Kino listing credits);
  the node's own listing must neither date the linked film (Melodie's "Spider-Man" [2002]) nor credit any director of
  its own (the first what-if's one move, right -> wrong: DE ScharfrichterKino's "Alpha (dir. Ducournau)", where one
  source credits Shiv Rawail's 2026 "Alpha"; "Ducournau" alone is no same-person credit of "Julia Ducournau", so a
  guard matching the venue's credit to the linked director did not hold).
- **Measured:** the guarded rule's `scripts/identity-what-if` over pl us uk de es on the prod mirror: 0 takes moved in
  all five countries (clean, but no cure in prod's current corpus either).
- **Why dropped:** it does not cure the flip. The full-DE replay (CI run 48918390173, `IdentityDrift de --seed 33`)
  went from none -> 12697 -> 903746 -> 12697 -> 903746 on the base to none -> 903746 -> 12697 -> 903746 under the rule.
  The remaining 2004 take is at step 6 ("gone": one Joya Thome listing leaves) and is served by the AGREEMENT stage
  ("Agreed: filmweb, imdb, rt, wiki agree on 'Laura's Star' (2004)"), while the model has nothing to serve -- not by the
  feed-link overrule. A rule change that leaves the flip in place is identity design with no payoff.
- **Next angle:** the agreement stage's gap handling after a departure (the owner's 2026-12-12 decision (2)): whether
  serving a ratings-site consensus the model has not confirmed is an R1 temporary wrong take, and whether the gap should
  keep the previous take or stay undecided instead.
