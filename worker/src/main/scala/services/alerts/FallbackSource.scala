package services.alerts

import models.WebediaTheaterId
import services.cinemas.ChainFlicksFallback.FlicksFallback
import services.cinemas.common.{FallbackAfter, SourceFallbackScraper}
import services.cinemas.de.GermanFeed

/** Which feed serves a venue once its own scrape keeps failing, and when it takes over: the decision the wiring only
 *  dispatches on (building the feed's client, reading its handle). */
sealed trait FallbackSource {
  /** The label of /uptime and the Telegram text; a stored spell keeps it, so a lone kinoprogramm.com link stays "Kinoprogramm". */
  def name: String
  def after: FallbackAfter
  /** A peer listing's empty spell is not paged (an aggregator primary is a peer of its aggregator fallback). */
  def primary: FallbackAlert.Primary = FallbackAlert.Primary.OwnSite
}

object FallbackSource {
  /** Separate failed runs of its primary before a German venue hands over: several, so one bad scrape, or two, rides out
   *  on the last good listing (German venues are scraped ~10-hourly, so a 6h window would hand over on the second failure). */
  val GermanFailedRuns = 3
  /** Separate failed runs before a Spanish venue hands to SensaCine (the 7-hourly sweep has the same 6h-window problem). */
  val SpanishFailedRuns = 2

  private def sixHours: FallbackAfter = FallbackAfter.FailingFor(SourceFallbackScraper.DefaultFallbackAfter)

  /** A US chain venue's flicks.us page, on the market its catalogue entry names. */
  final case class Flicks(fallback: FlicksFallback) extends FallbackSource {
    def name  = "Flicks"
    def after = sixHours
  }
  /** A German venue another source lists: its feeds in the order `GermanSources` keeps, the first listing a showtime serves. */
  final case class German(feeds: Seq[GermanFeed], override val primary: FallbackAlert.Primary) extends FallbackSource {
    def name  = feeds.map(_.label).mkString(" → ")
    def after = FallbackAfter.FailedRuns(GermanFailedRuns)
  }
  /** A Spanish venue read off taquilla.com or Artesiete's own page, where SensaCine read it before. */
  final case class SensaCine(theaterId: WebediaTheaterId) extends FallbackSource {
    def name  = "SensaCine"
    def after = FallbackAfter.FailedRuns(SpanishFailedRuns)
  }
  /** An eligible single venue in a Filmweb country: outside Poland Filmweb lists nothing, so a wrapper there could only
   *  page "Filmweb has nothing to serve" for a venue it never could have covered. */
  case object Filmweb extends FallbackSource {
    def name  = "Filmweb"
    def after = sixHours
  }

  /** Whether Filmweb can serve a venue: its country is on Filmweb and the venue is an eligible single one. */
  enum FilmwebListing derives CanEqual { case Lists, Unlisted }

  /** The venue's fallback, if any: Flicks, else the German chain (its primary a peer listing or not), else SensaCine, else Filmweb. */
  def choose(flicks: Option[FlicksFallback], german: Option[Seq[GermanFeed]], primary: FallbackAlert.Primary,
             spanish: Option[WebediaTheaterId], filmweb: FilmwebListing): Option[FallbackSource] =
    flicks.map(Flicks(_))
      .orElse(german.map(German(_, primary)))
      .orElse(spanish.map(SensaCine(_)))
      .orElse(Option.when(filmweb == FilmwebListing.Lists)(Filmweb))
}
