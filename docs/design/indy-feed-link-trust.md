# The Indy feed link: stands unless the venue contradicts it

The owner's decision, 2026-12-06: the UK Indy Systems venues' TMDB link (`SourceReliability.Indy`, `Fact.Link`) gets ONE
trust level stronger than `Support`. Every other feed stays as it is.

## The level: `Trust.StandsUnlessContradicted`

`SourceReliability.Trust` is `Decide, StandsUnlessContradicted, Support, Ignore`. The new level is read as `Support`
everywhere (no reader compares against it but one), except in `FeedLinkOverrule.overrule`, where a link of that trust:

- **stands** against rivals other sources back: no `OverrulingSources` count, no current release billed at more
  venues (`FeedLinkOverrule.overruleBySources` is the Support path, unchanged);
- **falls** only to the venue's own facts against the linked TMDB film (`FeedLinkOverrule.contradiction`): a year more
  than one apart (`FactRelations.yearsApart`, the listing's field or its title's bracket), another director
  (`FactRelations.otherPeople`), or a feature-length running time where the linked film is a short
  (`ShortFilms.featureLengthFor`, the same line SuspectTakes' runtime signal reads); or to a title naming another film
  exactly and the linked one not at all (`titledRival`, unchanged).

The facts are read off the listing whoever states it. A fact the feed copied from its entry agrees with the linked film
by construction, so a disagreement can only be the venue's own.

What it does NOT change:
- **never a veto, never alone**: `linkDecides` stays false for Indy, so `ConstraintEdges` keys the link beside the
  title, the agreement's `Catalogue` never takes it directly, and `family.feedLink` still needs a database family's take;
  a standing link denies no other film;
- Indy's copied facts (year, directors, runtime, original title) stay `Support`; poster and text stay `Ignore`;
- `SourceReliabilitySpec` keeps "no feed decides a film" and adds that only Indy's link stands unless contradicted.

Cost to a reader: one more enum case, one helper (`linkStandsUnlessContradicted`), and one branch in
`FeedLinkOverrule.overrule`; every other reader of `Trust` compares against `Decide` or `Ignore` and needs nothing.

## Why only Indy

The operators pick the film from TMDB, and the measurement says the pick is right far more often than the title's other
sources are when they disagree with it:

- 182 of 183 films carrying an Indy id over every UK Indy venue named the right film (2026-12-06); the one wrong, a
  ballet relay, is why relays carry no id (`IndyShowingsParser`).
- Against prod's served takes: 1 real disagreement in 499 (Nuisance Bear, below).
- 99.0% right (Wilson 94.6–99.8) on the mirror, against Cineamo's 98.6% (97.9–99.0). Cineamo's misses (DE "Karla",
  "Jin-Roh", "Eternity", "Ebenezer", "Papayas grosse Reise", ...) are exactly the cases the source count overrules; Indy
  showed none of that kind.

## Nuisance Bear

UK Grosvenor Cinema Glasgow's "Nuisance Bear" [89′]: Indy links 865342, Osio Vanden and Weisman's 2021 short (its
release date the listing's year upper bound, their names copied); prod serves their 2026 feature, 1595210, which every
other UK venue bills. Under the new level the two sources backing the feature no longer overrule the link, but the
venue's own 89 minutes against a short do: the link is overruled ("the venue's own running time 89′ contradicts it"),
the short denied, and the listing keeps the feature (`IndyFeedLinkSpec`, with the rival's sources and without).

The risk that stays: an Indy link to a wrong film the venue states nothing against now stands where two other sources
would have overruled it (the spec's last case: a Nuisance Bear listing with no running time keeps its link). Measured,
that is at most 1 in 183 links, and the what-if below found no such take moved.

## R1 and R3

- **R1**: the contradiction reads only the listing's own facts, which arrive in the same scrape answer as the link; the
  Support path's overrule waited on OTHER venues' listings arriving, so the new level removes a cross-venue timing
  dependency rather than adding one. A gap (no running time) leaves the link as the listing states it.
- **R3**: the facts read are the listing's own; any change to them changes the listing and re-resolves its family. No
  new state is kept (the overrule memo lives for one pool).

## What-if

`scripts/identity-what-if --base 295e435ca4 --head ac61617033 --all pl us uk de es` (2026-12-06, the mirror's UK listings
carrying Indy ids: 445 films at 25 venues; published as `what-if-verdict-f13356e1a8a074527a97d08626367e53.json`): PL,
US, DE, ES 0 takes moved; UK 4 model takes, 2 final, no transient. Every final move is a cure:

- Regent Street Cinema London's and Scotsman Picturehouse Edinburgh's "Miracle on 34th Street", 10510 (the 1994 remake,
  prod's take) -> 11881 (the 1947 original): Indy links 11881 at both, and both pages credit George Seaton, Edmund Gwenn
  and Maureen O'Hara at 97 and 92 minutes (the remake runs 114). The link had been overruled by the remake's backers
  among the title's other venues.
- Model only (the final take unchanged): Scotsman's "Festive Fizz & Flick: Miracle On 34th Street" gains 11881 (prod's
  take); Empire Theatre Halstead's "Miracle on 34th Street 1947" moves 11881 -> none in the model, its final take kept.

Nuisance Bear does not move: Grosvenor keeps 1595210, as the spec says.
