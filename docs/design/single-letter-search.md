# A single letter is no title search piece (2026-12-06)

The owner approved options 1 and 3 on 2026-12-06, after Verify scrape recording #96.

## What happened

PL Kino Wisła bills "24. Festiwal TERRA - NOWA ZELANDIA - W POSZUKIWANIU KIWI", a travel talk. The case split
(`TitleShapeMeasures.caseSplit`) reads a word in capitals as two letters or more. So the run of capitals closing the
billing stopped at the preposition "W". The split left "24. Festiwal TERRA - NOWA ZELANDIA - W", and its spaced dash
left the bare "W". TMDB ranks Oliver Stone's "W." (2008) first for that search.

On day one of the recording the listing took "W." by `favoured-calibrated` (own match, 39-51%). On day two the
festival's banner recurred, and the tag denial (`NamingPieces.namesOnlyATag`, `CorpusContext.TagSpread`) cured it. It
was a wrong take from a bad search piece, not a gap in the data (R1).

## Rule 1: a single letter is searched only as a whole title

`SearchMeasures.searchQueries` drops a query that holds one letter and no other letter or digit ("W", "W.", "M"),
unless one of the listing's own titles or its original title holds that letter and no other letter, whatever year
or certificate beside it ("M", "W.", "M (1931)"). A one-letter piece cut from a longer billing names no film; a
billing that is the letter alone names the film it is the title of.

- Films titled by one letter in prod on 2026-12-06 (the local mirror's `identity_listings`, all five countries): PL
  KinoPort "X", DE Gloria & Gloriette "X", DE Schlosstheater Münster "M". Each bills the letter alone, so each is still
  searched as billed. `IdentityResolverCasesSpec` holds "M", "M (1931)", "X" and "W." (2008) taking their films.
- A one-letter title billed inside a longer one ("Retrospektywa Langa: M") is no longer searched by the letter. It
  is still reached by its director's filmography, its original title, the IMDb lookups of the whole title, and
  any other piece. Prod held no such listing on 2026-12-06.
- A digit is no letter: "9" is still searched.
- The case split's own cut at a one-letter word is fixed at its root by the follow-up below.

## Rule 3: the next-day test reports takes that cross a denial

`CountryConvergenceBehaviour`'s next-day test compares the model's decisions of day one and day two, listing by
listing (`CorpusDiff.denialCrossings`). It reports every listing that took a film on one day and was `Vetoed` on the
other, whichever way, with both headlines and the veto's explanation. A one-day wrong take that cures itself is then
printed and counted. Before, it was either churn (#96, red) or hidden by the "learned corpus moved" exemption (#97).

It is a report, not a check. A denial threshold (`TagSpread`, `BannerSpread`) is a fact about the corpus, and a new
day may cross it either way. The red stays reserved for what the code adds (convergence-fixture-fill.md, "Capture,
then verify").

## Follow-up: a one-letter word heading words in capitals is the run's (2026-12-06)

Rule 1 stopped the bare letter from being searched, but the case split still cut the billing in the wrong place. It
searched "24. Festiwal TERRA - NOWA ZELANDIA - W" and "POSZUKIWANIU KIWI", and for PL "Misiowe Poranki: W KRAINIE DZIADKA
DO ORZECHÓW" it searched "Misiowe Poranki: W" and "KRAINIE DZIADKA DO ORZECHÓW". None of these pieces is a title of the
billing, and a film titled by one of them whole would be taken (`IdentityResolverCasesSpec`, "A one-letter word heading a
billing's words in capitals").

`TitleShapeMeasures.caseSplit` now counts ONE capital letter as part of a run of capitals (`headsCapitals`) when a word in
capitals follows it and either of these holds:
- it opens the billing, or follows a word of the run ("NOWA ZELANDIA - W POSZUKIWANIU", "KUBUŚ PUCHATEK I PRZYJACIELE");
- a stop parts it from the word before ("Misiowe Poranki: W KRAINIE", "Lalka. W DRODZE", "Gwiezdne wojny. A NEW HOPE").

Then the TERRA billing holds a programme's parts in its run and is not split, as "24. Festiwal TERRA - BANGLADESZ - …"
already was. The Misiowe billing's run starts right after its colon, which the case split leaves to `SearchTitles`.

What stays ambiguous, and how it is read:
- **Polish and Czech one-letter words** (W, Z, I, A, O, U) and **English "A" and "I"** heading a run are the run's, by the
  rule above.
- **Roman numerals and a name's letter.** A one-letter numeral or initial that a bare space ties to a word in lower case
  belongs to the title before it: "Rocky V NEW RESTORATION", "Malcolm X …" and "Plan B …" still split after the letter.
  The rule never asks whether a letter is a numeral, only where it stands.
- **One-letter titles** ("M", "X", "W."). A billing that is only the letter has no lower case and is never case-split.
  One billed after a word in lower case ("Retrospektywa Langa M NEW RESTORATION") stays with that word, as above.
- **A letter followed by lower case** ("UK PREMIERE A Film about Love") opens no run, so "A Film about Love" stays whole.

