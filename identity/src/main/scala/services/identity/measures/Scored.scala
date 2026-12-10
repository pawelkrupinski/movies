package services.identity.measures

import services.identity.vocabulary.Denial

/** A candidate scored for `listing`, which its own title searches ranked at `rank` (best,
 *  1-based). `seasonProduction`: the film's record names the listing's season production
 *  (`StageRelays.namesSeasonProduction`). `houseProduction`: the film's record bills the
 *  listing's work under the listing's own house (`StageRelays.billsUnderItsHouse`).
 *  `deniedBy`: whether a pin, not the listing's evidence, is (part of) why it is `denied`. */
private[identity] final case class Scored(candidate: Candidate, probability: Double, measures: Map[String, Measure], denial: Option[Denial],
                                          listing: MeasuredListing, rank: Option[Int],
                                          seasonProduction: Boolean = false, deniedBy: Scored.DeniedBy = Scored.DeniedBy.Evidence,
                                          houseProduction: Boolean = false, imdb: Option[Scored.ImdbPlace] = None,
                                          suggestedOnly: Boolean = false, soleResult: Boolean = false, imdbTitled: Set[String] = Set.empty,
                                          vetoedRivals: Int = 0, untaken: Option[String] = None,
                                          ownReach: Boolean = true) {
  /** `measures` with the namesakes the release veto ([[ReleaseVeto]]) took away from this film's rivals taken out of its
   *  `rivals` count -- never below none: the veto counts every namesake it took away, which can be more than `rivals`
   *  ranked against the film. */
  def unvetoed(measures: Map[String, Measure]): Map[String, Measure] =
    if (vetoedRivals == 0) measures
    else measures.get("rivals").collect { case Measure.Number(rivals) => measures.updated("rivals", Measure.Number(math.max(0.0, rivals - vetoedRivals))) }
      .getOrElse(measures)

  /** Is the film ruled out for this listing — `denial` says why. */
  def denied: Boolean = denial.isDefined
  /** Is a pin (part of) why it is denied? */
  def deniedByPin: Boolean = deniedBy == Scored.DeniedBy.Pin
  /** May a rule take it? Not a denied film, nor an UNTAKEN one — `untaken` says why: a film no rule takes that stays in
   *  the pool as a rival, so that leaving it out lifts no other candidate (a short beside the feature its title names,
   *  [[ShortFilms]]). */
  def takeable: Boolean = !denied && untaken.isEmpty
  /** Denied by the probability cut alone — no learned rule, no pin: the weakest denial, the listing's title and few facts
   *  reading low, which another listing's own match outweighs (`Families.deniedBySibling`, `Acceptance.soleResult`). */
  def deniedByCutOnly: Boolean = !deniedByPin && denial.exists(_.kind == Denial.Kind.ProbabilityCut)
  def category(measure: String): Option[String] = measures.get(measure).collect { case Measure.Category(value) => value }
  def number(measure: String): Option[Double]   = measures.get(measure).collect { case Measure.Number(value) => value }
  /** Does the listing ITSELF credit the film's director — its director field, or a banner its title bills the film under
   *  ([[IdentityMeasures.bannerNamesItsDirector]])? Not a credit its venue's text alone gives
   *  ([[IdentityMeasures.creditedByText]]): that weighs in the score, but a rule taking a film by its director at any
   *  probability was calibrated on billed credits, and a synopsis naming a staging's choreographer names every season's
   *  relay of it — UK Empire Theatre Halstead's "The Nutcracker" (the 2026/27 relay, 140 min, Peter Wright's) took
   *  Wright's 2009 recording at 4.7% by `directors-title`. */
  def ownCredit: Boolean = IdentityMeasures.sameDirector(measures) &&
    (listing.directors.nonEmpty || IdentityMeasures.bannerNamesItsDirector(listing, candidate.film))
  /** Does the listing's title NAME the film ([[IdentityMeasures.NamingRelations]])? */
  def titleNamesIt: Boolean = category("title").exists(IdentityMeasures.NamingRelations)
  // `suggestedOnly`: only IMDb's suggestions reached the film, under a title the listing does not carry
  // (IMDb matched another-language title of it) — a candidate for `Acceptance.imdbSuggested` alone.
  // `vetoedRivals`: how many of the namesakes its `rivals` measure counts the release veto took away ([[ReleaseVeto]]) —
  // still counted in its calibrated probability, never in the evidence class it is accepted by (`Acceptance.classAccepted`).
  // `ownReach`: the listing's OWN evidence reached the film -- its searches, its director walks, or an identically titled
  // listing's -- not only its title naming a film a sibling's search brought into the family's pool. A film only a
  // sibling reached is a candidate all the same, but no runner-up an own match must outweigh, nor a closer record it sits
  // inside (`favoured-calibrated`):
  // its presence hangs on which siblings are present.
  // `imdbTitled`: the listing's search titles IMDb lists the film under, in some language (an AKA: "Camino dla
  // opornych" is IMDb's Polish title of "Compostelle") — `Acceptance.imdbSuggested`'s titled rung.
}

private[identity] object Scored {
  /** Why a film is [[Scored.untaken]] when the billing names it only by the event it joins ([[IdentityMeasures.eventNamed]]). */
  val EventNamed = "named only by the event its billing joins"
  /** Where IMDb's suggestions for the listing's own title put the film: its 1-based place, among `of` films. */
  final case class ImdbPlace(place: Int, of: Int)
  /** What a [[Scored.denial]] comes of: the listing's own evidence (or none at all), or a pin on the film. */
  enum DeniedBy {
    case Evidence, Pin
  }
  /** A scored candidate the resolver takes, with the confidence it is taken at. */
  type Accepted = (Scored, Double)
}
