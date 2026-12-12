package services.identity

import models.TmdbId
import services.identity.measures.{FactRelations, Film, IdentityMeasures, Listing, MeasuredListing, SourceReliability}
import services.identity.vocabulary.CatalogueId

/** A TMDB-keyed feed's link of a node to one film ([[SourceReliability.tmdbLinked]]: Cineamo's or an Indy venue's [[SourceReliability.Fact.Link]]) that the title's other sources OVERRULE.
 *
 *  The feed's id is a HINT, not ground truth: the venue's operator picked the film from TMDB, and the facts the feed copies
 *  onto the listing are that record's, so they agree with the linked film by construction and say nothing about whether
 *  the pick was right. DE Cineamo links "Karla" at eleven venues to the 2006 film (9695m, its 99 minutes copied) and
 *  "Momo" at four to the 1986 one (2265m, its year copied), while every other source listing the title — Filmstarts'
 *  entry, kinoheld's page, Cineamo's own other entry — states the 2025 film's year and director.
 *
 *  Overruled when no source other than the feed's own entry backs the linked film ([[VenueBacking]]:
 *  a title naming it beside its year or director) while [[OverrulingSources]] or more back one film the title names as
 *  its own, whole or as one delimited piece — a link no one confirms against a film others independently state. DE Astor's
 *  "ATMOS: Michael", linked to Dreyer's 1924 film with its year copied, is the "Michael" other sources date 2026 and
 *  credit to Antoine Fuqua. The node is then read on its titles alone
 *  ([[Evidence.titlesOnly]]) and the linked film is denied it; a link another source confirms, or one only a single
 *  source contradicts, stands (DE "Kohlhiesels Töchter": Cineamo's 1962 film at one venue, kinoheld's 1920 one at
 *  another — two films, each named once) — but for a NEWER film whose director that source credits exactly, the linked
 *  older film not crediting that director ([[director]]): a credit names the film, not a namesake. DE "Lauras Stern",
 *  which Cineamo links at four venues to the 2004 film (12697m), is the 2021 film Joya Thome directed wherever a listing
 *  credits her; two such listings overruled the link, one did not, and the take flipped 2004 <-> 2021 as one came and
 *  went (drift seed 33, 2026-12-12) — and for a current release that source bills at more venues than the link,
 *  [[ReleaseVenues]] at least, against an older linked film ([[venues]]): the operator's pick is then an old namesake of
 *  the film opening that month. DE Werkstattkino's "CAMOUFLAGE", linked to the 2001 comedy (56085m) with its original
 *  title copied, is Gibalenko's 2026 film that Filmstarts' one entry dates and credits at three venues; it took the
 *  comedy whenever Gröben-Lichtspiele's Cineamo entry of the 2026 film, the second source, was away (convergence #2473).
 *
 *  Overruled too when no source backs the linked film and the venue's own title, read without the facts the feed copied,
 *  names another film exactly and the linked one not at all ([[FeedLink.TitledRival]]): the operator typed the title
 *  and picked the record from a search, and the title is the claim. DE Yorck's "Jin-Roh - Die Wolfsbrigade", linked to
 *  Kim Jee-woon's 2018 "Illang" with its 139 minutes and original title copied, is Okiura's 1999 anime. Never an older
 *  film against a link to a current release whose title carries the venue's at one edge (`FeedLinkOverrule.titledRival`): a
 *  release is billed under the head of its title, which an old namesake's record may carry whole. DE Cineamo's bare
 *  "Lieblingsmenschen", linked to Hufnagel's 2026 "Lieblingsmenschen - Die außergewöhnliche Freundschaft von Agnes &
 *  Amir", is no 65-minute 2021 "Lieblingsmenschen"; overruled, its 95 listings took none (2026-11-14). A current
 *  release the title does not carry is overruled still: Bundesplatz-Studio's "Der Diplomat", linked to the 2025 Indian
 *  "The Diplomat" with its year copied, is the 1995 Hessel documentary.
 *
 *  A link that stands unless contradicted ([[SourceReliability.Trust.StandsUnlessContradicted]]: an Indy venue's) is never
 *  overruled by the sources backing a rival, only by the titled rival above or by the venue's own fact against the linked
 *  film (`venueFact`: its year, director or running time — [[FeedLink.contradiction]]). */
private[identity] final case class FeedLink(id: CatalogueId, film: TmdbId, rival: TmdbId, sources: Int, venues: Int = 0,
                                            venueFact: Option[String] = None, director: Option[String] = None) {
  private def because: String =
    if (sources == FeedLink.TitledRival) s"its title names $rival exactly and $film not at all"
    else if (venues > 0) s"$sources other source(s) back $rival, a current release, at $venues venues against an older film's link"
    else director.fold(s"$sources other source(s) back $rival")(name =>
      s"$sources other source(s) back $rival, the newer film, crediting its director $name, whom the older $film does not credit")
  /** What the decision's explanation says of it. */
  def explanation: String = venueFact.fold(
    s"feed ${id.source} ${id.id} links $film, overruled: $because and none backs $film — its copied facts set aside")(fact =>
    s"feed ${id.source} ${id.id} links $film, overruled: the venue's own $fact contradicts it — its copied facts set aside")
  /** Why the linked film is denied the node. */
  def denial: String = s"its feed's link (${id.source} ${id.id}) overruled: " + venueFact.fold(because)(fact => s"the venue's own $fact contradicts it")
}

private[identity] object FeedLink {
  /** How many sources other than the feed's own entry must back a rival the title names to overrule the link. */
  val OverrulingSources = 2
  /** How many venues besides the node's must bill a current release a single source backs for it to overrule a link to an
   *  older film -- and more of them than bill the link, the node's own venue counted ([[FeedLink.venues]];
   *  `FeedLinkOverrule.currentRelease`: the release's venues besides the node's, `> node.venues.size`). The doc said "more than
   *  the link's own venues besides", one fewer than the code asks and was measured with (ecedac9aa; the review,
   *  2026-10-30). */
  val ReleaseVenues = 2
  /** The `sources` of a link overruled by the venue's own title naming another film exactly, no source backing either. */
  val TitledRival = 0

  /** Did the feed copy an original title the venue bills no title of — a title the link added, not the venue's? */
  def copiesAnotherTitle(listing: MeasuredListing): Boolean =
    listing.originalTitle.exists(copied => !(listing.rawTitle.toSeq :+ listing.title).map(IdentityMeasures.key).contains(IdentityMeasures.key(copied)))

  /** The venue's own fact the linked film's `record` contradicts, for a link that stands unless contradicted
   *  ([[SourceReliability.Trust.StandsUnlessContradicted]]): a year more than one apart, another director, or a feature's
   *  running time where the film is a short ([[ShortFilms.featureLengthFor]]; a short's slot is a programme's, never
   *  against a feature). Read off the listing whoever states it: a fact the feed copied agrees with its entry by
   *  construction, so a disagreement is the venue's own (UK Grosvenor's "Nuisance Bear" [89′], linked to the 14-minute
   *  2021 short). */
  def contradiction(listing: MeasuredListing, record: Film): Option[String] =
    if (FactRelations.yearsApart(record.year, listing.statedYear)) listing.statedYear.map(year => s"year $year")
    else if (FactRelations.otherPeople(listing.directors, record.directors.getOrElse(Nil))) Some(s"director ${listing.directors.mkString(", ")}")
    else listing.statedRuntime.filter(ShortFilms.featureLengthFor(record, _)).map(stated => s"running time $stated′")

  /** The one TMDB film the TMDB-keyed feeds link `listings` to, with the id that links it — the one definition every
   *  reader of a node's or a cluster's link reads. A listing no such feed lists is silent, not a dissent (a cluster spans
   *  venues no feed lists); listings linked to two films link none. The number is TMDB's: a resolve whose films are a
   *  family's own numbers reads it as nothing ([[IdentityLookups.numbersFilmsByTmdbId]], `FamilyScope.feedLinked`). */
  def linked(listings: Seq[Listing]): Option[(CatalogueId, TmdbId)] =
    listings.flatMap(SourceReliability.tmdbLinked).distinctBy(_._2) match {
      case Seq(link) => Some(link)
      case _         => None
    }
  /** The TMDB film of [[linked]]: what a reader comparing films alone asks. */
  def linkedFilm(listings: Seq[Listing]): Option[TmdbId] = linked(listings).map(_._2)
}
