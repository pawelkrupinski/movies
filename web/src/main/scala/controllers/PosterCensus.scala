package controllers

/** The country's served films — distinct across its cities — by the registrable domain their
 *  poster is drawn from ([[tools.PosterHost]]), `none` for a film served with no poster (its card
 *  renders the "no poster" placeholder), and per host the films whose poster image is shared with
 *  [[SharedPosterMin]] − 1 or more others. `offering`: per host, the films that carry its poster at all, on the
 *  card or among the fallbacks behind it -- the count that holds when a higher-ranked cinema lists the same films and
 *  its poster takes their cards, and falls when a scraper stops extracting the host's posters (Alert backtest #163).
 *
 *  WHY, AT THE WEB AND NOT THE WORKER: this is what the pages hand a browser, after projection and
 *  the read model's poster ordering — the layer the 2026-10-21 kinoheld outage sat right next to.
 *  It cannot see whether an image LOADS (that is the synthetic poster probe's job,
 *  synthetic-probes.nix), only whose image every card asks for. posters.rules alerts on a host's
 *  share collapsing, on the placeholder share jumping, and on a burst of shared images. */
final case class PosterCensus(byHost: Map[String, Int], sharing: Map[String, Int], offering: Map[String, Int]) {
  def render(country: String): String = {
    val sb = new StringBuilder
    val _ = sb.append("# HELP ").append(PosterCensus.PosterHostName)
      .append(" The country's served films (distinct across its cities) by the registrable domain of the poster their card draws, `none` for no poster (the card's placeholder), `other` for hosts under the floor.\n")
    val _ = sb.append("# TYPE ").append(PosterCensus.PosterHostName).append(" gauge\n")
    byHost.toSeq.sortBy(_._1).foreach { case (h, n) => line(sb, PosterCensus.PosterHostName, country, h, n) }
    val _ = sb.append("# HELP ").append(PosterCensus.SharedPosterName)
      .append(" The country's served films whose poster is one image three or more films share (a placeholder or a site-wide image, not a poster), by the image's registrable domain.\n")
    val _ = sb.append("# TYPE ").append(PosterCensus.SharedPosterName).append(" gauge\n")
    sharing.toSeq.sortBy(_._1).foreach { case (h, n) => line(sb, PosterCensus.SharedPosterName, country, h, n) }
    val _ = sb.append("# HELP ").append(PosterCensus.OfferingPosterName)
      .append(" The country's served films that carry a poster of this registrable domain, on their card or among its fallbacks; hosts under the floor are left out.\n")
    val _ = sb.append("# TYPE ").append(PosterCensus.OfferingPosterName).append(" gauge\n")
    offering.toSeq.sortBy(_._1).foreach { case (h, n) => line(sb, PosterCensus.OfferingPosterName, country, h, n) }
    sb.toString
  }

  private def line(sb: StringBuilder, name: String, country: String, host: String, n: Int): Unit =
    val _ = sb.append(name).append("{country=\"").append(country).append("\",poster_host=\"").append(host)
      .append("\"} ").append(n).append('\n')
}

object PosterCensus {
  /** Three or more films sharing ONE poster image is a placeholder, not a poster: a site-wide
   *  og:image (Kinoteka, 2026-10-06), a "coming soon" card (Multikino `wkrotce`), a not-found image
   *  (bilety24), kinoheld's `fallback-light.jpg`. Two is still a real pairing (a film and its
   *  dubbed screening under separate cards). */
  val SharedPosterMin = 3

  private[controllers] val PosterHostName = "kinowo_web_films_by_poster_host"
  private[controllers] val SharedPosterName = "kinowo_web_films_sharing_poster"

  private[controllers] val OfferingPosterName = "kinowo_web_films_offering_poster_host"

  /** A served film's posters: the one its card draws (`FilmSchedule.posterHref`) and the ones behind it, tried when it
   *  fails to load (`FilmSchedule.fallbackPosterHrefs`). */
  final case class CardPosters(drawn: Option[String], fallbacks: Seq[String])

  val NoPoster = "none"
  val Other    = "other"

  /** The census of `posters`: each served film's key (its slug, else its title) and its posters, every city's
   *  films in turn; a key seen again is the same film, its last posters kept. */
  def of(posters: Seq[(String, CardPosters)], floor: Int): PosterCensus = {
    // One entry per film: a film listed in five cities is one of the country's films.
    val postersByFilm: Map[String, CardPosters]   = posters.toMap
    val posterByFilm: Map[String, Option[String]] = postersByFilm.view.mapValues(_.drawn).toMap
    val hostByFilm = posterByFilm.view.mapValues(_.flatMap(tools.PosterHost.family)).toMap
    val counts     = hostByFilm.values.flatten.groupMapReduce(identity)(_ => 1)(_ + _)
    def label(host: String): String = if counts.getOrElse(host, 0) >= floor then host else Other
    val byHost = hostByFilm.values.groupMapReduce(_.fold(NoPoster)(label))(_ => 1)(_ + _)
    val filmsPerImage = posterByFilm.values.flatten.groupMapReduce(identity)(_ => 1)(_ + _)
    val sharing = posterByFilm.toSeq.collect {
      case (film, Some(url)) if filmsPerImage(url) >= SharedPosterMin => hostByFilm(film)
    }.flatten.groupMapReduce(label)(_ => 1)(_ + _)
    val offering = postersByFilm.values.toSeq.flatMap(p => (p.drawn ++ p.fallbacks).flatMap(tools.PosterHost.family).toSet)
      .groupMapReduce(identity)(_ => 1)(_ + _).filter(_._2 >= floor)
    PosterCensus(byHost, sharing, offering)
  }
}
