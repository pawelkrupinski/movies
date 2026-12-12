package services.cinemas.pl

import java.time.{LocalDateTime, OffsetDateTime}


import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.ScraperParse
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.common.{ListingLedger, OnlyMovieEventsFilter, SingleSiteScraper, SlotsToMovies, SynopsisProse}
import services.titles.rules.TitleRuleKey
import services.titles.FormatTags
import services.titles.TitleNormalizer
import tools.{HttpFetch, HttpRead, TimeValue, UnexpectedBodyException}

/**
 * Generic client for cinemas ticketed through the VisualSoft ticketing platform
 * — branded `systembiletowy.pl` when a venue takes the vendor's subdomain (e.g.
 * `shd.systembiletowy.pl` for the Suchedniów cultural centre's Kino Kuźnica),
 * but the SAME software is also white-labelled onto venues' own domains
 * (`bilety.kino.bochnia.pl`, `bilety.kinomikro.pl`, …).
 *
 * Every instance serves its whole upcoming programme as JSON at
 * `service.php/repertoire/list.json` — the feed the instance's own front end
 * and the venues' own websites read. It replaced scraping the instance
 * homepage, whose markup came in four skins that drifted independently
 * (Bochnia's titles moved from `h3` to `h2` on ~2026-09-21 and the venue read
 * empty for five days); the feed has one shape everywhere. Each record is one
 * screening: `title`, an ISO `date` with the zone offset, and `id`.
 *
 * `advanced=1` adds a `url` (the `kup-bilet` booking link), an `image`, an
 * `event` (`description`, `category`, and the film's `director`,
 * `oryginal_title`, `year`, `country` and `duration` as fields of their own —
 * the identity TMDB resolution runs on; a blank director falls back to the
 * description's "Reżyseria" line) and a `location` (`institution_name`).
 * Older instances (Farys, Kino Orzeł in 2026-09) don't ship the advanced
 * template and answer `{"error":"The template … does not exist …"}`; for those
 * the plain feed is fetched instead, and the booking link is the
 * `index.php/repertoire.html?id=<id>` page their homepage links, keyed by the same id.
 *
 * Two optional scopes, for instances that sell more than one venue's events:
 *   - `institution` keeps only records whose `location.institution_name`
 *     matches — Kino Mikro and Mikro Bronowice share one instance; Oświęcim's
 *     culture centre sells its concerts next to Nasze Kino's screenings.
 *   - `filmGroups` keeps only records whose `event.category` is one of them —
 *     BCKino (Bytom) tags films "BCKino" beside "Warsztaty"/"BECEK CZYTA"; Kino
 *     Frajda's are "Imprezy SDK" beside Chorzów's own "Imprezy ChCK" — and
 *     peels the "<group> – " prefix those venues glue onto a title.
 * Both need the advanced feed; a scoped venue on an instance without it fails
 * its scrape rather than read empty. Left empty (the default) they change nothing.
 *
 * One instance per venue, captured by its portal + `cinema` (+ scopes), so
 * adding a VisualSoft-hosted cinema is a catalog line, not a new client (OCP).
 */
class SystemBiletowyClient(http: HttpFetch, portal: VisualSoftPortal, override val cinema: Cinema,
                           titles: TitleNormalizer, filmGroups: Set[EventCategory] = Set.empty,
                           institution: Option[Institution] = None)
    extends SingleSiteScraper with OnlyMovieEventsFilter {

  protected def siteUrl: String = portal.url
  // Two venues on one instance share its URL; the institution tells them apart.
  override def sourceKey: Option[String] =
    super.sourceKey.map(key => institution.fold(key)(venue => s"$key#${venue.name}"))

  protected def fetchUnfiltered()(using ListingLedger): Seq[CinemaMovie] =
    SystemBiletowyClient.parse(feed(), cinema, portal, titles, filmGroups, institution)

  /** Whether the venue is scoped to an institution or film groups within its instance's feed. */
  private val scoped = institution.nonEmpty || filmGroups.nonEmpty

  /** The advanced feed, or -- on an instance that ships no advanced template -- the plain one ([[plainFeedWanted]]). */
  private def feed(): String = {
    val advanced = HttpRead.page(http, SystemBiletowyClient.advancedFeedUrl(portal))
    if (SystemBiletowyClient.plainFeedWanted(advanced, scoped, portal, cinema))
      HttpRead.page(http, SystemBiletowyClient.basicFeedUrl(portal))
    else advanced
  }
}

object SystemBiletowyClient {

  // `limit` is honoured and the default page is small; 1000 is ~5× the busiest
  // instance's whole programme (Kino PCKul, 206 in 2026-09).
  def advancedFeedUrl(portal: VisualSoftPortal): String = s"${portal.url}/service.php/repertoire/list.json?limit=1000&advanced=1"
  def basicFeedUrl(portal: VisualSoftPortal): String    = s"${portal.url}/service.php/repertoire/list.json?limit=1000"

  // The instance's answer when it doesn't ship the advanced template — and only
  // that; any other error is a failed read that `parse` throws on. A body that
  // isn't JSON at all throws here — a failed scrape, not an empty one.
  private[pl] def lacksAdvancedTemplate(json: String): Boolean =
    (Json.parse(json) \ "error").asOpt[String].exists(_.contains("listAdvancedSuccess"))

  /** Whether the `advanced` feed's answer sends the read to the plain feed: when the instance ships no advanced
   *  template. A venue `scoped` to an institution or film groups cannot take the plain feed -- it carries no venue or
   *  category to scope by, so every record would be filtered out and the venue would read empty -- and fails. */
  private[pl] def plainFeedWanted(advanced: String, scoped: Boolean, portal: VisualSoftPortal, cinema: Cinema): Boolean = {
    val lacking = lacksAdvancedTemplate(advanced)
    if (lacking && scoped)
      throw new IllegalStateException(s"${portal.url} has no advanced feed, which ${cinema.displayName}'s scope needs")
    lacking
  }

  private case class RawSlot(title: String, dateTime: LocalDateTime, booking: Option[String], format: List[String],
                             poster: Option[String], identity: Identity, room: Option[String] = None)

  /** The film's identity as the advanced feed's `event` states it, field by
   *  field. Instances fill these unevenly (Garwolin all but `duration`, Łowicz
   *  none), so each is optional and a blank or zero reads as unknown. */
  private case class Identity(director: Seq[String], originalTitle: Option[String], year: Option[Int],
                              countries: Seq[String], runtime: Option[Int],
                              genres: Seq[String] = Seq.empty, synopsis: Option[String] = None)

  private def identity(event: JsLookupResult, title: String): Identity = {
    def text(field: String) = jsonText(event \ field)
    val director = text("director").map(names => names.split("[,;]").iterator.map(_.trim).filter(_.nonEmpty).toSeq)
      .getOrElse((event \ "description").asOpt[String].map(parseDirector).getOrElse(Seq.empty))
    Identity(
      director      = director,
      // Kept only when it tells the search something the title doesn't.
      originalTitle = text("oryginal_title").filterNot(_.equalsIgnoreCase(title)),
      year          = text("year").flatMap(_.toIntOption).filter(_ > 1880),
      countries     = text("country").toSeq.flatMap(_.split("[,/]")).map(_.trim).filter(_.nonEmpty),
      runtime       = (event \ "duration").asOpt[Int].filter(_ > 0),
      genres        = ScraperParse.genreNames(text("movieType").toSeq.flatMap(ScraperParse.commaItems)),
      synopsis      = text("description").map(html => SynopsisProse.cleanSynopsis(Jsoup.parse(html).body())).filter(_.nonEmpty)
    )
  }

  // Kino Orzeł's (and Nowa Sarzyna's) boilerplate "-Film"/"- Film" word ahead
  // of the format tag ("…-Film 2D", "… - Film 2D dubbing") — not a real
  // format/version word, so it's peeled before FormatTags sees the title.
  // Restricted (via the lookahead) to where it's immediately followed by a real
  // format/version word, so a title that legitimately contains "Film" is never
  // touched.
  private val FilmBoilerplate =
    """(?i)[-–—]\s*Film\b(?=\s+(?:2D|3D|IMAX|4DX|dolby|atmos|dubbing|dubb|dub|napisy|nap|lektor|lek)\b)""".r

  def parse(json: String, cinema: Cinema, portal: VisualSoftPortal, titles: TitleNormalizer,
            filmGroups: Set[EventCategory] = Set.empty, institution: Option[Institution] = None): Seq[CinemaMovie] = {
    val slots = records(json, portal)
      .filter(r => institution.forall(venue => (r \ "location" \ "institution_name").asOpt[String].contains(venue.name)))
      .flatMap(slotOf(_, cinema, portal, titles, filmGroups))
      .distinctBy(s => (s.title, s.dateTime, s.booking))
    SlotsToMovies.fold(slots, _.title, s => Showtime(s.dateTime, s.booking, s.room, s.format))(movieOf(cinema))
  }

  // `repertoires` is an object keyed by screening id, or `[]` when nothing is
  // on. A body without it is a failed read: the instance's error answer
  // (`{"error":"<message>","code":<n>}`) named with its message, anything else as is.
  private def records(json: String, portal: VisualSoftPortal): Seq[JsValue] = {
    val feed = Json.parse(json)
    (feed \ "repertoires").asOpt[JsValue] match {
      case Some(o: JsObject) => o.values.toSeq
      case Some(a: JsArray)  => a.value.toSeq
      case Some(other)       => throw new IllegalStateException(s"${portal.url}: repertoires is neither an object nor an array: $other")
      case None              =>
        val why = (feed \ "error").asOpt[String].fold("no repertoires") { message =>
          s"the feed answered an error${(feed \ "code").asOpt[Int].fold("")(code => s" (code $code)")}: $message"
        }
        throw new UnexpectedBodyException(s"${portal.url}/service.php/repertoire/list.json", why, json)
    }
  }

  private def slotOf(r: JsValue, cinema: Cinema, portal: VisualSoftPortal, titles: TitleNormalizer,
                     filmGroups: Set[EventCategory]): Option[RawSlot] = {
    val group = (r \ "event" \ "category").asOpt[String].getOrElse("")
    def absolute(path: String) = if (path.startsWith("http")) path else portal.url + path
    for {
      rawTitle <- (r \ "title").asOpt[String]
      if filmGroups.isEmpty || filmGroups.contains(EventCategory(group))
      // The trailing `dubbing`/`napisy`/… tag is peeled into the showtime's
      // format so a film's dubbed and subtitled screenings fold onto one row.
      peeled    = FilmBoilerplate.replaceFirstIn(stripGroupPrefix(rawTitle.trim, group), "")
      title     = titles.cinemaClean(TitleRuleKey(cinema.slug), recase(FormatTags.stripFormatTags(peeled)))
      if title.nonEmpty
      dateTime <- (r \ "date").asOpt[String].flatMap(d => TimeValue.of(OffsetDateTime.parse(d).toLocalDateTime))
    } yield RawSlot(
      title    = title,
      dateTime = dateTime,
      booking  = (r \ "url").asOpt[String].filter(_.nonEmpty).map(absolute)
                   .orElse((r \ "id").toOption.map {
                     case JsString(id) => id
                     case id           => id.toString
                   }.map(id => s"${portal.url}/index.php/repertoire.html?id=$id")),
      format   = FormatTags.extractFormatTags(peeled)._2,
      poster   = (r \ "image").asOpt[String].filter(_.nonEmpty).map(absolute),
      identity = identity(r \ "event", title),
      room     = jsonText(r \ "location" \ "name")
    )
  }

  private def movieOf(cinema: Cinema)(title: String, group: Seq[RawSlot], showtimes: Seq[Showtime]): CinemaMovie = {
    val sorted = group.sortBy(_.dateTime)
    def first[A](field: Identity => Option[A]) = sorted.iterator.flatMap(s => field(s.identity)).nextOption()
    def firstOf[A](field: Identity => Seq[A]) = sorted.iterator.map(s => field(s.identity)).find(_.nonEmpty).getOrElse(Seq.empty)
    CinemaMovie(
      movie     = Movie(title, runtimeMinutes = first(_.runtime), releaseYear = first(_.year),
                    countries = firstOf(_.countries), originalTitle = first(_.originalTitle),
                    genres = firstOf(_.genres)),
      cinema    = cinema,
      posterUrl = sorted.flatMap(_.poster).headOption,
      director  = firstOf(_.director),
      synopsis  = first(_.synopsis),
      showtimes = showtimes
    )
  }

  /** Sentence-case a title that shouts — any word of four or more letters all in
   *  capitals ("LALKA  Premiera!", "MA TO SENS  Tani Poniedziałek") — and keep one
   *  that doesn't as the venue spelled it ("Birthday Party", "DKF Pełna Sala:
   *  Diabły", "… 2D Dubbing PL"): a short initialism isn't a shout. Measured on
   *  the 315 titles the recorded feeds carried on 2026-09-26. */
  private def recase(title: String): String = {
    val shouts = title.split("\\s+").exists { word =>
      val letters = word.filter(_.isLetter)
      letters.length >= 4 && letters.forall(_.isUpper)
    }
    if (shouts) ScraperParse.sentenceCase(title) else title
  }

  /** Peel a "<group> – "/"<group> - " prefix a mixed-category venue's own
   *  listing glues onto its title ("BCKino – Kandydaci śmierci" → "Kandydaci
   *  śmierci"), case-insensitively. A no-op when `group` is empty. */
  private def stripGroupPrefix(title: String, group: String): String =
    if (group.isEmpty) title
    else title.replaceFirst("(?i)^" + java.util.regex.Pattern.quote(group) + """\s*[-–—]\s*""", "")

  // `event.description` is an HTML blob whose director line reads either
  // `<div>Reżyseria George Sluizer</div>` (no colon) or `<br>Reżyseria:
  // Federico Fellini <br>` (colon). Once Jsoup flattens the markup to text the
  // `<div>`/`<br>` boundaries collapse to spaces, so the value is bounded by
  // the next field label rather than by markup. Capture everything after the
  // `Reżyseria` marker up to the next known label, a `|` separator
  // (`Reżyseria: Sam Raimi | Produkcja: USA, 1987`), or the end of text. The
  // label's end is `(?!\p{L})`, not `\b`: Java's `\b` is ASCII-only, so it sees
  // no boundary after the `ą` of "Występują".
  private val FieldLabels = "Obsada|Aktorzy|Występują|Scenariusz|Muzyka|Zdjęcia|Gatunek|Produkcja|Czas|Dystrybutor"
  private val DirectorPat =
    ("""(?i)Reżyseria\s*:?\s*(.+?)\s*(?=(?:""" + FieldLabels + """)(?!\p{L})|\||$)""").r

  /** Pull the director name(s) out of a record's `event.description` HTML.
   *  Splits the captured value on `,`/`;`, trims, and drops empties. Empty when
   *  the blob carries no `Reżyseria` marker. */
  private[cinemas] def parseDirector(descriptionHtml: String): Seq[String] = {
    val text = Jsoup.parse(descriptionHtml).text()
    DirectorPat.findFirstMatchIn(text).map(_.group(1)).toSeq.flatMap { captured =>
      captured.split("[,;]").iterator.map(_.trim).filter(_.nonEmpty).toSeq
    }
  }
}

/** A venue's `location.institution_name` on a VisualSoft instance that sells
 *  more than one venue's events ("Kino Mikro", "Nasze Kino"). */
opaque type Institution = String
object Institution { def apply(name: String): Institution = name; extension (x: Institution) def name: String = x; given CanEqual[Institution, Institution] = CanEqual.derived }

/** An `event.category` on a VisualSoft instance that tags its events by kind
 *  ("BCKino" beside "Warsztaty"). */
opaque type EventCategory = String
object EventCategory { def apply(name: String): EventCategory = name; extension (x: EventCategory) def name: String = x; given CanEqual[EventCategory, EventCategory] = CanEqual.derived }

/** A VisualSoft ticketing instance's base URL (`https://kgl.systembiletowy.pl`,
 *  `https://bilety.kino.bochnia.pl`). */
opaque type VisualSoftPortal = String
object VisualSoftPortal { def apply(url: String): VisualSoftPortal = url; extension (x: VisualSoftPortal) def url: String = x; given CanEqual[VisualSoftPortal, VisualSoftPortal] = CanEqual.derived }
