package services.cinemas.pl

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Document
import services.cinemas.common.{ListingLedger, ScrapeClock, ScrapeDates, ScrapeImages, ScraperParse, SingleSiteScraper}
import services.cinemas.common.SynopsisProse
import services.cinemas.common.{DocumentDetails, FilmDetail, ScrapedSlot, SlotsToMovies, VenueCredits}
import services.titles.rules.TitleRuleKey
import services.titles.FormatTags
import services.titles.TitleNormalizer
import tools.{HttpFetch, HttpRead}
import tools.RegexText.rx

/**
 * Client for cinemas on the CURRENT bilety24.pl platform, whose venue pages now
 * live on the main domain at `www.bilety24.pl/kino/organizator/<slug>-<id>`
 * (the per-venue `*.bilety24.pl` subdomains the legacy [[Bilety24Client]] reads
 * are being decommissioned — Kino Kosmos, Kino Światowid and Kino Elektronik
 * had their subdomains go to a dead host, which showed as red `ConnectException`
 * bars on /uptime).
 *
 * The organizer page is server-rendered and lists every screening as an
 * anchor whose `title` attribute carries the whole slot:
 *   `<a href="/kino/<id>-<slug>-<eventid>?id=N"
 *       title="Film: <Title> - YYYY-MM-DD HH:MM - <City>">`
 * One fetch yields the full programme. We read the title attribute (the same
 * `Film: … - date time - city` encoding the legacy client read off its buy
 * buttons), keep each slot's `/kino/<slug>` event-page href both as the booking
 * link and as the film's detail `filmUrl`, and group by title.
 *
 * The page's banner strip (`div.title > a.blur-bg[title="Film: <Title>"] > img.b24-blur-img`)
 * shows each film's poster under the same title its slots carry, so a slot takes its poster
 * from there ([[bannerPosters]]).
 *
 * The listing carries no film identity beyond the title, so we fetch each film's
 * event page ([[fetchFilmDetail]]) via [[DetailEnricher]]. bilety24 has no
 * structured film block: each venue types what it likes into the page's one
 * description box (`div.description`). Some state the film's facts there —
 * "reżyseria: … / występują: …", "Kraj i rok produkcji: USA 2026", one
 * "reż. … | Francja, Włochy 2026 | 145 min" credit line — and most only paste a
 * synopsis; [[VenueCredits]] reads whichever is there. Those are the venue's own
 * statements, so the page is waited for before the listing resolves
 * (`defersTmdbResolution`, the default).
 *
 * One instance per venue, captured by its `organizerUrl` + `cinema`, so adding
 * a bilety24-hosted cinema is a catalog line, not a new client (OCP).
 */
class Bilety24OrganizerClient(protected val http: HttpFetch, organizerUrl: String, override val cinema: Cinema,
                              titles: TitleNormalizer
)
    extends SingleSiteScraper with DocumentDetails {


  protected def siteUrl: String = organizerUrl
  // bilety24 routes an organiser page by its trailing id alone — any slug in
  // front of it serves the same venue — so the id is the listing's identity.
  override def sourceKey: Option[String] =
    Bilety24OrganizerClient.organiserId(organizerUrl).map(id => s"bilety24.pl/kino/organizator/$id")

  // Per VENUE, not per portal: each venue is standalone (its detail lands on its own
  // slot, `detailTarget` = `cinema`), and the handler finds the enricher by this
  // group. One shared "bilety24-organizer" group collapsed every venue onto
  // whichever the handler's map kept, so every bilety24 film's detail was written to
  // that one cinema's slot — a phantom "Janosik" on films Janosik never showed.
  override val detailGroup: String = s"bilety24-organizer-${cinema.slug}"

  /** Deferred per-film detail off the `/kino/<slug>` event page — the venue's
   *  stated film facts, synopsis and poster. None on a fetch failure so the task
   *  stays stale and retries rather than recording an empty result as fresh.
   */
  protected def detailParser: Document => FilmDetail = Bilety24OrganizerClient.parseDetail

  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    Bilety24OrganizerClient.parse(HttpRead.page(http, organizerUrl), cinema, titles)
}

object Bilety24OrganizerClient {

  val BaseUrl = "https://www.bilety24.pl"

  private val OrganiserUrl = """^https://www\.bilety24\.pl/kino/organizator/([a-z0-9]+(?:-[a-z0-9]+)*)-(\d+)$""".r

  /** The numeric organiser id of a well-formed organiser page URL
   *  (`…/kino/organizator/<slug>-<id>`, no query or trailing slash). */
  def organiserId(url: String): Option[String] = url match {
    case OrganiserUrl(_, id) => Some(id.nn) // `.nn`: the bound group is mandatory
    case _                   => None
  }

  /** The slug in front of the id — decoration to bilety24's router, but the
   *  part that goes stale when a venue renames. */
  def organiserSlug(url: String): Option[String] = url match {
    case OrganiserUrl(slug, _) => Some(slug.nn) // `.nn`: the bound group is mandatory
    case _                     => None
  }

  // title="Film: <Title> - 2026-06-19 18:50 - Katowice" — the title may itself
  // contain " - ", so the non-greedy capture stops at the first " - <ISO date>".
  private val SlotPat = rx"""(?s)Film:\s*(.+?)\s*-\s*(\d{4}-\d{2}-\d{2})\s+(${ScrapeClock.IsoClockText})\s*-"""

  // Trailing programme-strand markers Forum Bolesławiec glues with an underscore:
  // "_DKF" (Dyskusyjny Klub Filmowy), "_FKS" (Filmowy Klub Seniora).
  private val ProgrammeTagSuffix = """(?i)_(?:DKF|FKS)\s*$""".r

  /** Strip a trailing `_DKF`/`_FKS` programme tag the bilety24 portal glues to
   *  the title, so the special-strand screening merges onto the regular run. */
  private def stripProgrammeTag(title: String): String =
    ProgrammeTagSuffix.replaceFirstIn(title, "").trim

  // title="Film: <Title>" on a banner — no date, unlike a slot's.
  private val BannerTitle = """(?s)^Film:\s*(.+?)\s*$""".r

  /** Each banner's raw title → its image. An image the banners give SEVERAL titles is a series graphic
    * (Kosmos's one "Wajda" card on every film of the cycle), no film's own poster, so it is left out. */
  private def bannerPosters(document: Document): Map[String, String] = {
    val banners = document.select("div.title > a.blur-bg[title]").asScala.toSeq.flatMap { a =>
      for
        title  <- BannerTitle.findFirstMatchIn(a.attr("title")).map(_.group(1).nn) // `.nn`: the group is mandatory
        poster <- Option(a.selectFirst("img.b24-blur-img")).flatMap(ScrapeImages.largestImageUrl)
      yield title -> poster
    }.distinct
    val shared = banners.groupBy(_._2).filter(_._2.size > 1).keySet
    banners.filterNot { case (_, poster) => shared(poster) }.toMap
  }

  // The screening's own id, shared by both links the page gives it — see `parse`.
  private val EventId = """[?&]id=(\d+)""".r

  def parse(html: String, cinema: Cinema, titles: TitleNormalizer): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html, BaseUrl)
    val posters  = bannerPosters(document)

    val slots = document.select("a[title]").asScala.toSeq.flatMap { a =>
      SlotPat.findFirstMatchIn(a.attr("title")).flatMap { m =>
        ScrapeDates.parseDateTime(s"${m.group(2)} ${m.group(3)}").map { dt =>
          // extractFormatTags (not stripFormatTags): the format/version word a
          // portal buries in the title — "Supergirl_dubbing", "…_3D" on Forum
          // Bolesławiec — is peeled so the variants merge into one film AND
          // surfaced as a `Showtime.format` badge instead of being discarded.
          val (withTag, format) = FormatTags.extractFormatTags(m.group(1).nn) // `.nn`: the group is mandatory
          // Forum Bolesławiec glues a programme-strand marker to the title the
          // same way — "Monterey Pop_DKF", "…_FKS". These aren't format/version
          // words, so extractFormatTags leaves them intact; peel the tag here so
          // a DKF screening merges onto the same clean film as the regular run.
          val clean = stripProgrammeTag(withTag)
          // The `Film:` anchor's href is the `/kino/<slug>` event page — kept
          // both as the slot's booking link and as the film's detail `filmUrl`.
          val eventUrl = Option(a.attr("abs:href")).filter(_.nonEmpty)
          ScrapedSlot(clean, dt, bookingUrl = eventUrl, filmUrl = eventUrl, posterUrl = posters.get(m.group(1).nn), format = format) // `.nn`: the group is mandatory
        }
      }
    }
      // bilety24 links a bookable screening TWICE — its event page `/kino/<…>?id=N`
      // ("Film: X - …") and a buy button `/kup-bilet-na-<…>?id=N` ("Kup bilet - Film:
      // X - …") — and SlotPat matches both titles. Two URLs, so the fold's
      // (dateTime, bookingUrl) dedup kept both and every screening was listed twice
      // (Środa's programme under Braniewo's Baszta, 2026-09-22). One slot per
      // screening id, the event page first; a screening linked ONLY by its buy
      // button still keeps it. Stable sort, so the page's own order otherwise stands.
      .sortBy(s => !s.bookingUrl.exists(_.contains("/kino/")))
      .distinctBy(s => (s.dateTime, s.bookingUrl.flatMap(EventId.findFirstMatchIn(_)).map(_.group(1)).orElse(s.bookingUrl)))

    SlotsToMovies.basic(slots.filter(_.title.nonEmpty).map(s => s.copy(title = titles.cinemaClean(TitleRuleKey(cinema.slug), s.title))), cinema)
  }

  // ── Per-film event page (deferred display enrichment) ───────────────────────

  /** Parse a `/kino/<slug>` event page: `h1.header-b24` followed by
    * `div.description`, the venue's free text, and an `og:image` poster. The
    * description also holds a "czytaj więcej" toggle and a boilerplate
    * "Bezpieczne zakupy…" refund-policy paragraph (wrapped in `<em>`/`<p>`), so the
    * synopsis drops the anchors and those trailing blocks and cleans the prose the
    * same way [[Bilety24Client]] does; the film facts are read off its lines
    * ([[VenueCredits]]). */
  private[cinemas] def parseDetail(document: Document): FilmDetail = {
    val description = Option(document.selectFirst("div.description"))
    val synopsis = description.map(SynopsisProse.cleanSynopsis(_, "a", "p", "em")).filter(_.length > 20)
    val credits  = description.map(d => VenueCredits.parseBlock(d)).getOrElse(FilmDetail())
    // The page embeds the film's trailer as a YouTube iframe in its `section.youtube`.
    val trailer  = Option(document.selectFirst("section.youtube iframe[src]")).map(_.attr("src")).flatMap(ScraperParse.canonicalTrailer)
    credits.copy(synopsis = synopsis, posterUrl = ScrapeImages.ogImage(document), trailerUrl = trailer)
  }
}
