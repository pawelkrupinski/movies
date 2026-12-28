package services.identity.measures

import services.identity.vocabulary.NodeId

/** A node: the listings sharing one evidence. Named by its smallest listing's sort key. */
private[identity] final class EvidenceNode(val evidence: Evidence, val listings: Seq[Listing]) {
  /** Its first listing: a node is made of the listings sharing an evidence, so it holds at least one. */
  val first: Listing      = listings.headOption.getOrElse(throw new IllegalStateException("an evidence node holds the listings sharing its evidence: at least one"))
  val id: NodeId          = NodeId(first.sortKey)
  /** Its first listing's key: what the curation's pins are read by. */
  val key: models.ListingKey = first.key
  val weight: Int         = listings.size
  val venue: String       = first.venue
  val venues: Set[String] = listings.map(_.venue).toSet
  /** The title's words, once per node: `namesOnlyItsVenue` reads them against every candidate. */
  lazy val titleWords: Seq[String] = services.titles.TitleContainment.tokens(evidence.title)
  /** The country (ISO-3166-1) of its venue — what [[ReleaseVeto]] asks a namesake's releases of. */
  lazy val country: Option[String] = EvidenceNode.countryOf(first.cinema)
  /** Whether what its listings' cast fields list is the film's cast ([[CastEvidence.castIsTheFilms]]), once per node: its
   *  scope's billing, and the corroboration of each cluster holding it, ask it again — every scope a family's rounds
   *  build, every cluster a decision reads — and each asking walked every listing's title through the relay, stage-work,
   *  several-works and performance tests (a quarter of what kept spellings added to a UK resolve, JFR 2026-11-07). */
  lazy val castIsTheFilms: Boolean = CastEvidence.castIsTheFilms(listings)
  /** The evidence as text: title, stated year, directors. */
  def name: String        = s"'${evidence.title}'${evidence.statedYear.fold("")(year => s" [$year]")}" +
    (if evidence.directors.nonEmpty then s" {${evidence.directors.mkString(", ")}}" else "")
  /** [[name]] and how many listings share it — for a log line, never a stored trace (the count drifts tick to tick). */
  def label: String       = s"$name ×$weight"
}

private[identity] object EvidenceNode {
  /** The country (ISO-3166-1) of `cinema`. */
  def countryOf(cinema: models.Cinema): Option[String] =
    models.City.forCinema(cinema).map(_.country.language.getCountry).filter(_.nonEmpty)

  /** A venue's own name and its city's, as words: what a title piece naming the venue spells. */
  def placesOf(cinema: models.Cinema): Seq[Seq[String]] =
    (Seq(cinema.displayName) ++ models.City.forCinema(cinema).map(_.labels.nominative))
      .map(services.titles.TitleContainment.tokens).filter(_.nonEmpty)
}
