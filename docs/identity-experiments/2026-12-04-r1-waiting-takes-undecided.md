# R1: a waiting take served undecided instead of its provisional film (parked)

Tried 2026-12-04 as step 0 of `docs/design/resolver-answer-snapshot.md` section 7, kept as the tag
`experiment/r1-standing-undecided`.

## What R1's check found on main

`TakeFlips.wrongTakes`, run over every drift slice's gated replay (`IdentityDriftSlicesSpec`, 12+ seeds each), lists
each film a listing was served that is not the full data's take and that answers alone took away. A film taken away by
listings arriving or leaving is the population's, not a gap's.

- 77 violations (listing x seed) on 23 listings, in 19 slice parts.
- 74 are PENDING takes: the cluster's take awaits a TMDB search or a pool record, and the stage serves the decision on
  the inputs as they stand (identity-flips-structural step 6, 2026-10-31). Most are first takes at boot.
  - DE Bambi "Les Misérables" is served tmdb:1241803 where the full data takes no film.
  - UK Broadway Nottingham "The Devils" is served tmdb:72899 where the full data takes tmdb:31767.
  - PL Centrum 3D Przemyśl "DKF - ZNIKNIĘCIE" is served tmdb:8740 where the full data takes tmdb:1644.
- 3 are DECIDED takes with nothing awaited: DE Filmwelt Grünstadt "Titans" takes tmdb:1690206 at the step that filed
  the fill and the answers, and the full data takes no film. Not chased further.

## The fix tried

`StandingTakes.standing` served a waiting take as it stood only when it had no film or kept the cluster's last settled
film. Otherwise it served the settled take within the hold's bound, or the take with no film (Pending).

- The Pending violations went to 0.
- **The final takes moved.** Clusters whose waits never resolve now end with no film. In the replays these are
  questions left in backoff, never given up. Examples:
  - UK Prince Charles "Some Like It Hot (1959)" ends at no film instead of tmdb:239.
  - The RBO Live operas end at no film.
  - The Dracula 1958 listings end at no film.

  The check then counted 90 decided takes against those moved finals.
- A no-film wait decided at a step where nothing moved also read as a new flip: UK Regal Stowmarket "Manon".

## Why parked

Serving a wait as undecided is R1's rule. On main it is only sound once every wait ends: answered, or given up, so that
no listing stays Pending for good. Without that, R1 trades a short wrong take for a lasting missing one. The owner has to
decide whether a wait that never ends should give up, or keep the listing undecided until data arrives. After that, the
fix is the 30 lines in the tag, plus a what-if over pl us uk de es.
