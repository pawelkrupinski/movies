package services.scrapes

import java.util.Locale

import scala.util.{Failure, Success, Try, Using}

import play.api.libs.json.Json
import services.scrapes.OwnSiteWire.given
import services.scrapes.VenueClosure.VenueSignal
import tools.{HttpStatusException, UnresolvedHost}

/**
 * What a venue's OWN website says about the venue — the evidence [[VenueClosure]]
 * needs before it calls a venue an aggregator dropped "closed".
 *
 * Closure: the site's host no longer resolves; the page answers 404/410; the domain
 * is parked or for sale; or the page announces a permanent closure. Life: the page
 * answers and announces nothing of the kind — a page that merely lists no showtimes is
 * NOT a closure, it is a venue we have no programme for. Anything else (blocked,
 * throttled, 5xx, timed out) is silent.
 *
 * The phrases live in `closure-notices.json`, which the retirement PR's live re-check
 * (`data/scripts/retire_venues.py`) reads too, so both sides judge a page alike.
 */
object OwnSiteEvidence {

  final case class Notices(closure: Seq[String], parked: Seq[String])

  lazy val notices: Notices = Using.resource(getClass.getResourceAsStream("/closure-notices.json")) { in =>
    Json.parse(in).as[Notices]
  }

  /** The signal `url`'s answer gives: its body, or why there is none. */
  def read(url: String, answer: Try[String]): VenueSignal = answer match {
    case Success(body) =>
      val html = body.toLowerCase(Locale.ROOT)
      lazy val text = org.jsoup.Jsoup.parse(body).text().toLowerCase(Locale.ROOT).replaceAll("\\s+", " ")
      notices.parked.find(html.contains).map(marker => VenueSignal.Closure(s"own site $url is a parked or for-sale domain (\"$marker\")"))
        .orElse(notices.closure.find(text.contains).map(phrase => VenueSignal.Closure(s"own site $url announces the closure (\"$phrase\")")))
        .getOrElse(VenueSignal.Life(s"own site $url answered with no closure notice"))
    case Failure(e: HttpStatusException) if HttpStatusException.isDurable(e.code) =>
      VenueSignal.Closure(s"own site $url answered HTTP ${e.code}")
    case Failure(UnresolvedHost()) =>
      VenueSignal.Closure(s"own site $url does not resolve (host ${hostOf(url)})")
    case Failure(e) =>
      VenueSignal.Silent(s"own site $url could not be read (${e.getClass.getSimpleName}: ${Option(e.getMessage).getOrElse("")})".take(300))
  }

  /** The host named in `url` — the JDK client's unresolved-address failure carries no message. */
  private def hostOf(url: String): String = tools.UrlHost.of(url).getOrElse("its host")
}

/** Each venue's own website, where we know it — keyed by display name, the wire key. */
trait VenueWebsites {
  def of(venue: String): Option[String]
}

object VenueWebsites {
  def apply(byVenue: Map[String, String]): VenueWebsites = byVenue.get(_)

  /** The checked-in list, `venue-websites.json`. */
  lazy val checkedIn: VenueWebsites = Using.resource(getClass.getResourceAsStream("/venue-websites.json")) { in =>
    VenueWebsites(listed(Json.parse(in).as[Map[String, OwnSiteWire.Website]]))
  }

  /** The venue-to-URL entries of a `venue-websites.json` body: the entries whose value is a string, the `_` notes left out. */
  def listed(entries: Map[String, OwnSiteWire.Website]): Map[String, String] =
    entries.collect {
      case (venue, OwnSiteWire.Website(Some(url))) if !venue.startsWith("_") => venue -> url
    }
}
