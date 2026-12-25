package services.readmodel

/** The name of one derivation: what a version of the projection code makes of an unchanged row. */
final case class DerivationVersion(value: String) derives CanEqual {
  override def toString: String = value
}

/** What a derivation change moved, and so what the pass that owes it has to re-project. `label` names it in the marker
 *  and the metrics; `reprojected`, what a finished pass says it re-projected of each row ("the cards of " each, or each
 *  whole). */
enum DerivationScope(val label: String, val reprojected: String) derives CanEqual {
  /** Only what a CARD shows moved (title, poster, facts, synopses, ratings, trailers, age rating):
   *  every card projects from the slots-only read, which leaves the `screenings` collection —
   *  most of the bytes a whole-row read pulls (US 260 of 341 MB, 2026-09-26) — unread. */
  case Cards extends DerivationScope("cards", "the cards of ")
  /** The screenings rows, or which cards a row produces, moved: every row is read whole. */
  case Full extends DerivationScope("full", "")
}

object DerivationScope {
  def parse(label: String): DerivationScope =
    values.find(_.label == label).getOrElse(throw new IllegalArgumentException(s"no derivation scope '$label'"))

  /** What a pass owes for several changes at once: cards alone only when every one of them was. */
  def union(scopes: Iterable[DerivationScope]): DerivationScope =
    if (scopes.forall(_ == Cards)) Cards else Full
}

final case class Derivation(version: DerivationVersion, scope: DerivationScope)

/**
 * Every derivation the projection has had, oldest first, the last being what this code derives.
 *
 * A new entry is owed exactly when projecting the checked-in derivation corpus — real stored rows,
 * `read-model-derivation-rows.jsonl` — gives a different read model than the one recorded beside
 * it (`read-model-derivation-hashes.tsv`): the SAME rows, the old code's output against the new
 * code's, so a scraper or fixture change that only moves the rows never counts. Until 2026-09-26
 * the version was the fingerprint of the whole read-model snapshot, which every scraper change
 * moved: five such deploys in an hour re-projected every country's corpus up to three times each,
 * ~43,000 whole-row reads that rewrote 36 documents. `FilmScheduleEndToEndSpec` regenerates the
 * corpus and names the entry to append; `ReadModelDerivationVersionSpec` holds this list to it.
 *
 * The history, not just the last entry, is what a worker needs: a store left several derivations
 * behind owes the union of their scopes (see [[owedSince]]).
 */
object ReadModelDerivation {
  val History: Seq[Derivation] = Seq(
    Derivation(DerivationVersion("2b3aef8d690fea26"), DerivationScope.Full),
    // web_screenings rows carry the listing keys of the slots they union (identity phase 4, §16).
    Derivation(DerivationVersion("e90186e6b0473c75"), DerivationScope.Full),
    // The card title reads a programme's lookup form with sensory / toddler / premiere tags off.
    Derivation(DerivationVersion("ae41b3a79c8e5a6b"), DerivationScope.Cards),
    // A premiere keeps its own row (split from its film), and a title's format words become chips.
    Derivation(DerivationVersion("793bbccad0b72e98"), DerivationScope.Full),
    // A card title drops a trailing "(YYYY)" equal to the year the card prints beside it.
    Derivation(DerivationVersion("1af346c3379caf11"), DerivationScope.Cards),
    // A film's first value among slots of equal priority is taken in name order, not the slot map's (its poster).
    Derivation(DerivationVersion("c2dcd1d6f117fd7d"), DerivationScope.Cards),
    // A title's search form re-peels the format tags a search strip exposes, and knows the strands the recorded
    // country corpora named (SearchQueryMarkersSpec): a card's lookup title moves with it.
    Derivation(DerivationVersion("b029df625de7c5a5"), DerivationScope.Cards),
    // A festival or club acronym tag ("11. UFF - <film>", "<film> | DKF") comes off the title a card shows and the
    // key it groups by, so the tagged listing joins its film's card.
    Derivation(DerivationVersion("acb3f7f8f6df518c"), DerivationScope.Full),
    // A card's poster fallback chain stops at three venues plus TMDB / IMDb (`MovieRecord.fallbackPosterUrls`).
    Derivation(DerivationVersion("0f72666029377308"), DerivationScope.Cards),
    // A live-relay broadcast's banner comes in one spelling ("NT Live: X", "X - National Theatre Live 2026",
    // "RBO 26/27: X (Royal Ballet)" → "National Theatre Live: X", "Royal Ballet & Opera: X"): one card per production.
    Derivation(DerivationVersion("a0adc5be65f4e421"), DerivationScope.Cards),
    // A card's lookup title reads the billing's work (`BillingParse.work`: a strand's piece off), and its display cases a
    // strand's banner apart from the work.
    Derivation(DerivationVersion("cab16a08fb4b51ac"), DerivationScope.Cards),
    // A card carries the curated spellings of its title the search matches (`ResolvedMovie.searchTitles`: the
    // sources' original titles and TMDB's English one).
    Derivation(DerivationVersion("93a1264d51df13fa"), DerivationScope.Cards),
    // A card says whether its film's identity is provisional (`ResolvedMovie.provisional`: the take Pending, decided on
    // the inputs as they stand while an answer it reads is not filed yet; identity-flips-structural step 6).
    Derivation(DerivationVersion("ac8a94f7a60569ff"), DerivationScope.Cards),
    // A card whose original title is not Latin script searches Metacritic and Rotten Tomatoes by a Latin-script one
    // (`RatingSearchUrls.englishSiteTitle`: TMDB's English title, a romanisation, the shown title).
    Derivation(DerivationVersion("127928f91657330c"), DerivationScope.Cards),
    // A '(re-release)' marker folds onto the film's own card and slug (`xtra-canonical-rerelease-paren-suffix`):
    // "Podziemny krąg (re-release)" is Podziemny krąg, no longer a card of its own.
    Derivation(DerivationVersion("28fba8b0a9f6dae1"), DerivationScope.Full),
    // A card's poster passes over a cinema's small resized copy (`ResizedPoster.isSmall`: WordPress's `-120x120`
    // thumbnail) for a full-size one, TMDB's among them.
    Derivation(DerivationVersion("b0935cfe4f554a57"), DerivationScope.Cards),
    // A card keeps the production countries `CountryNames.Polish` did not know until MSI's list folded into it (Kuba,
    // Chile, Kolumbia, RFN, Czechosłowacja, …): "Dobry, zły i brzydki" is Włochy, Francja, RFN.
    Derivation(DerivationVersion("f66e1ab477335012"), DerivationScope.Cards))

  def current: DerivationVersion = latestOf(History)

  /** The newest version of `history`, the table's last entry; an empty table is a programming error. */
  def latestOf(history: Seq[Derivation]): DerivationVersion =
    history.lastOption.map(_.version).getOrElse(throw new IllegalArgumentException("the derivation history is empty"))

  /** The pass a store derived under `recorded` is owed: none when it is current, everything
   *  (`Full`) when the version is unknown to this code or none was ever recorded. */
  def owedSince(recorded: Option[DerivationVersion], history: Seq[Derivation] = History): Option[DerivationScope] =
    recorded match {
      case Some(version) if version == latestOf(history) => None
      case Some(version) =>
        history.indexWhere(_.version == version) match {
          case -1    => Some(DerivationScope.Full)
          case index => Some(DerivationScope.union(history.drop(index + 1).map(_.scope)))
        }
      case None => Some(DerivationScope.Full)
    }
}
