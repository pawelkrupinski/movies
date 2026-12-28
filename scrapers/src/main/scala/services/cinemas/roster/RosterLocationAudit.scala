package services.cinemas.roster

import java.time.LocalDate

import models.{CitySlug, GeoPoint}
import services.cinemas.common.ChainVenueId
import tools.Slugify

/** One venue the online audit checks: where we file it, and the source page
 *  that should agree. `expectedTowns` is [[models.City.townsOf]]. */
final case class AuditedVenue(citySlug: CitySlug, cinema: String, sourceUrl: String, expectedTowns: Seq[String],
                              /** The centre of the city page the venue is listed on. */
                              hub: Option[GeoPoint] = None) {
  def label: String = s"$cinema (/$citySlug/)"
}

/** What fetching a venue's source page came to. */
sealed trait SourceReading
object SourceReading {
  /** The page names a location. `finalUrl` is where the fetch's redirects ended. */
  final case class Located(published: PublishedVenue, finalUrl: String) extends SourceReading
  /** A venue page, but one naming no town — a layout change, most likely. */
  final case class Unlocated(finalUrl: String) extends SourceReading
  /** The source no longer knows the venue: a 404/410, or a redirect off every venue page. */
  final case class Gone(detail: String) extends SourceReading
  /** A fetch that failed for reasons of the moment (timeout, 5xx, throttling). */
  final case class Unreachable(detail: String) extends SourceReading
}

/** A problem the audit reports. A `failing` one fails the run; the rest are
 *  context for whoever reads the summary. */
sealed trait RosterFinding {
  def failing: Boolean
  def describe: String
}

object RosterFinding {
  final case class TownMismatch(venue: AuditedVenue, published: PublishedVenue) extends RosterFinding {
    val failing = true
    def describe: String =
      s"${venue.label}: source says **${published.town}**${published.street.fold("")(s => s" ($s)")}, " +
        s"we say ${venue.expectedTowns.mkString(" / ")} — ${venue.sourceUrl}"
  }
  final case class SharedAddress(venues: Seq[AuditedVenue], town: String, street: String) extends RosterFinding {
    val failing = true
    def describe: String = s"$street, $town is published for ${venues.size} venues: " +
      venues.map(v => s"${v.label} ${v.sourceUrl}").mkString("; ")
  }
  /** Coordinates the source publishes that put the venue further from the city
   *  page it is listed on than any venue we file on purpose — a venue wired
   *  under the wrong hub, or a source id that is another town's venue. */
  final case class FarFromHub(venue: AuditedVenue, published: PublishedVenue, km: Double) extends RosterFinding {
    val failing = true
    def describe: String =
      f"${venue.label}: source places it in **${published.town}**, $km%.0f km from /${venue.citySlug}/ — ${venue.sourceUrl}"
  }
  final case class StaleUrl(venue: AuditedVenue, finalUrl: String) extends RosterFinding {
    val failing = true
    def describe: String = s"${venue.label}: ${venue.sourceUrl} redirects to $finalUrl — wire the address the source publishes"
  }
  final case class SourceGone(venue: AuditedVenue, detail: String) extends RosterFinding {
    val failing = true
    def describe: String = s"${venue.label}: source no longer lists it ($detail) — ${venue.sourceUrl}"
  }
  /** Too many pages read no town: the audit, not the roster, is what broke — a
   *  source changed its layout, or started refusing us — and a run that checked
   *  almost nothing must not read as a clean one. */
  final case class LowCoverage(unchecked: Int, located: Int) extends RosterFinding {
    val failing = true
    def describe: String = s"$unchecked venue pages read no town (vs $located that did) — has a source changed its layout or started blocking us?"
  }
  final case class NoTownOnPage(venue: AuditedVenue) extends RosterFinding {
    val failing = false
    def describe: String = s"${venue.label}: page names no town — ${venue.sourceUrl}"
  }
  final case class NotChecked(venue: AuditedVenue, detail: String) extends RosterFinding {
    val failing = false
    def describe: String = s"${venue.label}: not checked ($detail) — ${venue.sourceUrl}"
  }
  /** A chain's venue list that could not be read this time — one finding for
   *  all its venues. Not failing when read from a datacenter address alone:
   *  Multikino's list sits behind Cloudflare, which refuses those outright, CI's
   *  among them. `diagnostics.ChainListEgress` fails it once the residential proxy was
   *  tried too. */
  final case class DirectoryNotRead(directory: String, venues: Int, detail: String, failing: Boolean) extends RosterFinding {
    def describe: String = s"$directory's venue list: not read ($detail) — its $venues venues not checked"
  }
}

/**
 * The pure half of the ONLINE roster audit: given what each venue's source page
 * said, name every place the roster and the sources disagree. `diagnostics.RosterAudit`
 * does the fetching; this decides, so the decisions are testable on recorded
 * pages.
 */
object RosterLocationAudit {
  import RosterFinding.*
  import SourceReading.*

  /** How far from its city page's centre a venue may sit. Picked from the PL
   *  roster's real spread, measured 2026-09-23 over the 174 venues whose source
   *  publishes coordinates (Filmweb, Helios, Cinema City): median 9.5 km, and the
   *  furthest venue filed on purpose is Cinema City Biała Podlaska on /siedlce/
   *  at 59 km, then Grajewo on /lomza/ (58), Międzyzdroje on /szczecin/ (56).
   *  75 km clears that tail with room for a hub's next nearby town. It does not
   *  separate neighbouring hubs (median 53 km apart) — the town check does that;
   *  this catches a source id that is a venue in another region altogether,
   *  which a town spelled like ours (two Środas, two Ostrówów) would slip past. */
  val MaxKmFromHub = 75.0

  /** Is `km` further out than any venue filed on purpose: past [[MaxKmFromHub]], not at it. */
  private[roster] def isFar(km: Double): Boolean = km > MaxKmFromHub

  /** Pages allowed to read no town before the run blames itself. */
  private def coverageTolerance(pages: Int): Int = math.max(2, pages / 10)

  def findings(readings: Seq[(AuditedVenue, SourceReading)]): Seq[RosterFinding] = {
    val located    = readings.collect { case (v, l: Located) => v -> l }
    val gone       = readings.collect { case (v, Gone(detail)) => SourceGone(v, detail) }
    val unlocated  = readings.collect { case (v, Unlocated(_)) => NoTownOnPage(v) }
    val unchecked  = readings.collect { case (v, Unreachable(detail)) => NotChecked(v, detail) }
    val uncovered  = unlocated.size + unchecked.size
    val coverage   = Option.when(uncovered > coverageTolerance(readings.size))(LowCoverage(uncovered, located.size))

    townMismatches(located) ++ farFromHub(located) ++ sharedAddresses(located) ++ staleUrls(located) ++
      gone ++ coverage ++ unlocated ++ unchecked
  }

  private def townMismatches(located: Seq[(AuditedVenue, Located)]): Seq[RosterFinding] =
    located.collect {
      case (v, Located(p, _)) if !v.expectedTowns.exists(TownName.same(_, p.town)) => TownMismatch(v, p)
    }

  private def farFromHub(located: Seq[(AuditedVenue, Located)]): Seq[RosterFinding] =
    located.flatMap { case (v, Located(p, _)) =>
      for  hub <- v.hub; at <- p.location; km = hub.kmTo(at) if isFar(km)  yield FarFromHub(v, p, km)
    }

  private def staleUrls(located: Seq[(AuditedVenue, Located)]): Seq[RosterFinding] =
    located.collect {
      case (v, Located(_, finalUrl)) if VenueSourcePage.forUrl(v.sourceUrl).exists(p =>
                                          finalUrl.stripSuffix("/") != p.pageUrl(v.sourceUrl)) => StaleUrl(v, finalUrl)
    }

  private def sharedAddresses(located: Seq[(AuditedVenue, Located)]): Seq[RosterFinding] =
    located
      .flatMap { case (v, Located(p, _)) => p.street.map(s => (Slugify.stable(p.town), streetKey(s)) -> (v, p.town, s)) }
      .groupMap(_._1)(_._2).toSeq
      .collect { case (_, all @ ((_, town, street) +: _)) if all.map(_._1.cinema).distinct.size > 1 =>
        SharedAddress(all.map(_._1), town, street)
      }

  /** A street as a comparable key: folded, the `ul.`/`al.`/`pl.` prefix
   *  dropped, so bilety24's "ul. Siennieńska 54" is Filmweb's "Siennieńska 54". */
  private[roster] def streetKey(street: String): String =
    Slugify.stable(street).split('-').dropWhile(StreetPrefixes).mkString("-")
  private val StreetPrefixes = Set("ul", "ulica", "al", "aleja", "aleje", "pl", "plac", "os", "osiedle")

  /** The run as a GitHub job summary. */
  def markdown(readings: Seq[(AuditedVenue, SourceReading)], findings: Seq[RosterFinding], throughput: String): String = {
    val (failing, notes) = findings.partition(_.failing)
    val located = readings.count { case (_, _: Located) => true; case _ => false }
    val header =
      s"""## Cinema roster audit
         |
         |${readings.size} venue source pages fetched, $located named a town. $throughput
         |""".stripMargin
    def section(title: String, items: Seq[RosterFinding]): String =
      if items.isEmpty then "" else s"\n### $title (${items.size})\n\n" + items.map(f => s"- ${f.describe}").mkString("\n") + "\n"
    header +
      (if failing.isEmpty then "\n**No roster mismatches.**\n" else section("Mismatches", failing)) +
      section("Not checked", notes)
  }
}

/** Reads one venue's source page into a [[SourceReading]]. */
object RosterSourceReader {
  import RosterFinding.DirectoryNotRead
  import SourceReading.*

  /** Statuses that mean "ask again more slowly" — rethrown so the caller's pool
   *  can back off, never recorded as the venue's answer. */
  def isThrottle(e: Throwable): Boolean = e match {
    case s: tools.HttpStatusException => s.code == 429 || s.code == 503
    case _                            => false
  }

  /** Every venue of these cities whose source page names its town. */
  def venuesOf(cities: Seq[models.City], scrapersOf: models.City => Seq[services.cinemas.common.CinemaScraper]): Seq[AuditedVenue] =
    for
      city    <- cities
      scraper <- scrapersOf(city)
      url     <- scraper.sourceUrl.toSeq if VenueSourcePage.forUrl(url).isDefined
    yield AuditedVenue(city.slug, scraper.cinema.displayName, url, city.townsOf(scraper.cinema), Some(city.centre))

  /** Every venue of these cities a [[ChainDirectory]] lists, with its id there. */
  def chainVenuesOf(cities: Seq[models.City], scrapersOf: models.City => Seq[services.cinemas.common.CinemaScraper], today: LocalDate): Seq[(ChainDirectory, ChainVenueId, AuditedVenue)] =
    for
      city          <- cities
      scraper       <- scrapersOf(city)
      (directory, id) <- ChainDirectory.of(scraper).toSeq
    yield (directory, id, AuditedVenue(city.slug, scraper.cinema.displayName,
                                         scraper.sourceUrl.getOrElse(directory.listUrl(today)), city.townsOf(scraper.cinema),
                                         Some(city.centre)))

  /** Read a chain's venue list once and look each of its venues up in it — or,
   *  when the list cannot be read, why not. */
  def readDirectory(fetch: String => tools.FetchedPage, today: LocalDate)(directory: ChainDirectory, venues: Seq[(ChainVenueId, AuditedVenue)])
      : Either[DirectoryNotRead, Seq[(AuditedVenue, SourceReading)]] =
    try {
      val url    = directory.listUrl(today)
      val listed = directory.parse(fetch(url).body)
      if listed.isEmpty then Left(DirectoryNotRead(directory.name, venues.size, "no venues in the answer", failing = false))
      else Right(venues.map { case (id, venue) =>
        venue -> listed.get(id).fold[SourceReading](Gone(s"id $id not in ${directory.name}'s venue list"))(Located(_, url))
      })
    } catch {
      case scala.util.control.NonFatal(e) => Left(DirectoryNotRead(directory.name, venues.size, s"${e.getClass.getSimpleName}: ${e.getMessage}", failing = false))
    }

  def read(fetch: String => tools.FetchedPage)(venue: AuditedVenue): SourceReading =
    VenueSourcePage.forUrl(venue.sourceUrl) match {
      case None => Unreachable("no reader for this source")
      case Some(page) =>
        try {
          val fetched = fetch(page.pageUrl(venue.sourceUrl))
          if page.dropped(fetched) then Gone(s"answered from ${fetched.finalUrl} with no venue")
          else page.read(fetched.body).fold[SourceReading](Unlocated(fetched.finalUrl))(Located(_, fetched.finalUrl))
        } catch {
          case e: tools.HttpStatusException if tools.HttpStatusException.isDurable(e.code) => Gone(s"HTTP ${e.code}")
          case e if isThrottle(e)                                                           => throw e
          case scala.util.control.NonFatal(e)                                               => Unreachable(s"${e.getClass.getSimpleName}: ${e.getMessage}")
        }
    }
}
