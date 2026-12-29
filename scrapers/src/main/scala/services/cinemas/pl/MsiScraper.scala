package services.cinemas.pl

import java.time.{LocalDateTime, YearMonth}

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{ScrapeClock, ScrapeDates, SiteEventId}
import services.cinemas.common.{SlotsToMovies, SynopsisProse}
import tools.RegexText.rx

/**
 * Shared parsing logic for the MSI ticketing platform used by several Polish
 * art-house / repertoire cinemas (Cinema1 Gdańsk, Zamek Szczecin, and others).
 *
 * The month URL `<base>/MSI/mvc/pl?sort=Name&date=YYYY-MM` (Cinema1, Zamek, …)
 * renders every screening in the given calendar month on a single server-side
 * HTML page.  No JavaScript
 * execution required; all dates and times are in the document.
 *
 * Page structure per film:
 *   - `div.movies-movie__single` — one block per film variant (one film may
 *     appear in multiple variants if the same title screens in several formats
 *     or under slightly different version titles).
 *   - `.movies-movie__single__title[title]` — raw title attribute (may
 *     include a format suffix like `(2D NAPISY)` or an original-language
 *     subtitle in parens). The heading tag varies by portal theme (`h2` on
 *     most, `h3` on RCK Kołobrzeg), so it's matched by class, not tag.
 *   - `div.movies-movie__single__options.d-none ul.movies-movie__single__options__hours a[href]`
 *     — each anchor's text is `DD mmm HH:MM` (abbreviated Polish months),
 *     and the href is the booking link.
 *
 * The desktop div (class includes `d-none d-md-block`) and the mobile div
 * (class includes `d-block d-lg-flex`) carry the same events.  We read only
 * the desktop div so each event is counted exactly once.
 *
 * A few MSI installs serve an older "list-group" skin instead (e.g. Max Kino
 * Świebodzin at repertuar.maxkino.eu): each film is a
 * `div.list-group-item.event-background` (rendered `visible-md`/`visible-xs`
 * twice), the title lives in the poster anchor's `title` attr, and showtimes
 * are `a.badge-purple` anchors in `ul.repo-event-dates`. The event-time text
 * format (`DD mmm HH:MM`) is identical, so only the block/title/anchor
 * selectors differ. `parseMonthWithYear` tries the standard skin first and
 * falls back to this one when it yields nothing.
 *
 * A THIRD skin (e.g. Kino Wolność Szczecinek at bilety.sapik.pl) uses a plain
 * Bootstrap-3 "media object" layout instead: each film is a
 * `div.media` inside `div.panel-default.eventlist`, the title is the
 * `div.media-heading h4` text (the poster anchor's `title` attr carries the
 * identical text but the block has no `list-group-item`/`movies-movie__single`
 * marker class to key off), and showtimes are `a.btn-badge[href]` anchors
 * whose text interleaves a clock icon and a seat-count badge around the same
 * `DD mmm HH:MM` — `EventTimePat` finds it as a substring regardless.
 *
 * A FOURTH, "timeline" skin is the date-sorted page Kino Kijów served until
 * 2026-11-19 (`?sort=Date`, one `div.cd-timeline-content` per screening, its
 * date in a `span.cd-date` beside the booking link). Kijów's recorded corpus
 * holds that page.
 *
 * Showtimes for the same cleaned title across all fetched months are merged
 * before returning.
 */
private[cinemas] object MsiScraper {

  // `\p{L}`, not `\w`: Java's `\w` is ASCII-only by default, so the one Polish
  // month abbreviation carrying a diacritic — "paź" — never matched, and every
  // OCTOBER screening was silently dropped at every MSI venue.
  private val EventTimePat = rx"""(\d{1,2})\s+(\p{L}+)\s+${ScrapeClock.ClockParts}"""

  // The MSI page also embeds full film metadata in a `var RepertoireEvents = [
  // {…} ]` JS array (one flat object per screening) that Jsoup doesn't surface.
  // Each object carries a `Name` (identical to the rendered block's `title`
  // attribute), a `PosterId` and a free-text `Description`. There is no dedicated
  // year / original-title field — that metadata, like the director, lives inside
  // the Description prose. We mine all of it out of there and join it back to the
  // rendered blocks by name.
  //
  // The array is the only per-film source the portal offers without a session:
  // MSI has no per-film page (the "Więcej" link opens a modal filled by a POST to
  // `ajax.aspx/GetEventDetails`, which answers HTTP 500 to any request from
  // outside the page), so a listing carries no `filmUrl`. What KIND of event each
  // screening is comes from the portal's event-labels feed instead (see MsiClient).
  private val JsObjectPat   = """(?s)\{[^{}]*\}""".r
  private val JsNamePat     = """'Name'\s*:\s*'((?:[^'\\]|\\.)*)'""".r
  private val JsDescPat     = """'Description'\s*:\s*'((?:[^'\\]|\\.)*)'""".r
  private val JsPosterIdPat = """'PosterId'\s*:\s*'?(\d+)""".r

  // The portal's poster route as its own markup spells it: `/MSI/ImageData.ashx`
  // on most installs, but under the month page's own prefix elsewhere (`/Kino/…`
  // at Tarnów, `/Rezerwacja/…` at Brzesko, lower-case `/msi/…`). Every skin
  // carries at least the details modal's Handlebars template
  // (`src="/MSI/ImageData.ashx?id={{PosterId}}…"`), including the two that render
  // no per-film <img> at all — so the route is read off the page, not assumed.
  private val ImageRoutePat = """src="([^"?]*/ImageData\.ashx)\?""".r

  // The month page cuts a long Description at ~300 characters and appends "...".
  private val ParagraphBreakPat = """(?i)(?:\s*<br\s*/?>\s*){2,}""".r
  // Director line of a Description, anchored at the start of a `<br>`-delimited
  // segment so a mid-sentence mention can't match. Accepts the label variants
  // the portals actually emit: `REŻYSERIA:`, `REŻYSERIA ` (no colon) and the
  // `Reżysera` genitive typo. The Polish genitive/instrumental "reżyserii"/
  // "reżyserią" end past `(?:ia|a)` so prose like "w reżyserii X" won't match. The names end at the segment's
  // `<br>` or at a pipe joining the next credit: "Reżyseria: Magdalena Juszczyk | Scenariusz: Piotr Dmitrowicz".
  private val DirectorLinePat = """(?iu)(?:^|<br>)\s*re[żz]yser(?:ia|a)\s*:?\s*([^<|]+)""".r

  // The "production line" parenthetical the art-house portals (Zamek/…) emit in
  // a Description: `( [OriginalTitle, ] Country[, /Country…] YEAR [, runtime'] )`.
  //   foreign:    `(Casablanca, USA 1942, 102’)`            → orig "Casablanca", year 1942
  //   polish:     `(Polska 1976, 153’)`                     → no orig,           year 1976
  //   multi-país: `(Kanada/USA/Wielka Brytania 2001, 117’)` → no orig,           year 2001
  //   two-país:   `(USA, Japonia 1989, 110 min.)`           → no orig,           year 1989
  // The year is required to be preceded by a country WORD (letters) so a bare
  // biographical paren like `(1869-1939)` or a lone `(2017)` can't false-match.
  // Group 1 = the text before the last country (an optional original-title prefix,
  // possibly with leading countries); group 2 = the 4-digit year.
  private val ProductionLinePat =
    """(?u)\(([^()]*?)[\p{L}/. ]+\s((?:19|20)\d{2})(?=\s*[,)])""".r

  // The runtime that trails the year in the same production line — `1942, 102’`
  // or `1989, 110 min.`. Anchored on the year so a stray number elsewhere in the
  // Description prose can't match.
  private val ProductionRuntimePat =
    """(?u)(?:19|20)\d{2}\s*,\s*(\d{1,3})\s*(?:['’]|min)""".r

  // A leading country in the original-title prefix is no title: `(USA, Japonia 1989)` has none — "USA" is the first
  // of two countries — whereas `(Casablanca, USA 1942)` does. Both are "X, Y YEAR", so a country is told by name: a
  // Polish spelling, so that an English title naming one ("Brazil") stays the title.
  private def isCountry(s: String): Boolean = CountryNames.isPolishSpelling(s)

  private[cinemas] case class FilmMeta(director: Seq[String] = Seq.empty,
                                       releaseYear: Option[Int] = None,
                                       originalTitle: Option[String] = None,
                                       runtimeMinutes: Option[Int] = None,
                                       posterUrl: Option[String] = None,
                                       synopsis: Option[String] = None,
                                       synopsisExcerpt: Option[String] = None) {
    def nonEmpty: Boolean =
      director.nonEmpty || releaseYear.isDefined || originalTitle.isDefined || runtimeMinutes.isDefined ||
        posterUrl.isDefined || synopsis.isDefined || synopsisExcerpt.isDefined
  }

  /** One screening: `eventId` is the portal's id for it (the booking link's
   *  `event_id`), the key its event-labels feed is read by. */
  private[cinemas] case class RawSlot(title: String, rawTitle: String, dateTime: LocalDateTime,
                                      booking: Option[String], format: List[String],
                                      meta: FilmMeta = FilmMeta(), eventId: Option[SiteEventId] = None,
                                      ageRating: Option[String] = None, genres: Seq[String] = Nil)

  private val EventIdPat = """[?&]event_id=(\d+)""".r

  // The standard skin's card also states a running time (`<li>czas: 110 min.</li>`),
  // deliberately NOT read: it is the box office's slot length, not the film's —
  // "Zawodowcy" (97 min) is 110 at Połczyn and 85 at Kołobrzeg (2026-06 corpus) —
  // and the identity model's runtime veto then split those screenings off the film.

  /** Map every `RepertoireEvents` entry's name → the metadata it carries: the
   *  poster its `PosterId` names, plus what its `Description` yields (synopsis or, cut short, its excerpt,
   *  director, release year, original title, runtime). Entries that yield nothing
   *  are omitted. The name is matched against the rendered block's
   *  (Jsoup-decoded) title attr; `baseUrl` makes the poster absolute. */
  private[cinemas] def metaByName(html: String, baseUrl: String): Map[String, FilmMeta] = {
    val imageRoute = ImageRoutePat.findFirstMatchIn(html).map(_.group(1))
    JsObjectPat.findAllMatchIn(html).flatMap { obj =>
      val block = obj.matched.nn // `.nn`: a match's whole text is never null
      for
        name <- JsNamePat.findFirstMatchIn(block).map(m => unescapeJs(m.group(1).nn)) // `.nn`: the group is mandatory
        desc  = JsDescPat.findFirstMatchIn(block).map(m => unescapeJs(m.group(1).nn)).getOrElse("") // `.nn`: the group is mandatory
        poster = for {
                   route <- imageRoute
                   id    <- JsPosterIdPat.findFirstMatchIn(block).map(_.group(1).nn.toInt) if id > 0 // `.nn`: the group is mandatory
                 } yield new java.net.URI(baseUrl).resolve(s"$route?id=$id&mode=thumb").toString
        meta  = parseDescriptionMeta(desc).copy(posterUrl = poster, synopsis = descriptionSynopsis(desc),
                                                synopsisExcerpt = descriptionExcerpt(desc))
        if meta.nonEmpty
      yield name -> meta
    }.toMap
  }

  /** The Description as a synopsis: each `<br><br>`-separated block becomes a
   *  paragraph (joined by a blank line, the convention the detail view renders),
   *  markup and entities flattened. None when empty, or when the portal cut it
   *  short with a trailing "..." — a half-sentence blurb, being the cinema's own,
   *  would otherwise outrank a complete TMDB one on display (Kino Łuków's cut
   *  blurbs are dropped for the same reason). */
  private[cinemas] def descriptionSynopsis(description: String): Option[String] =
    descriptionText(description).filterNot(SynopsisProse.isCutShort)

  /** A Description the portal cut short, as the listing's matching-only excerpt (`CinemaMovie.synopsisExcerpt`):
   *  never displayed, but the people its first ~300 characters name are still identity evidence. The cut's
   *  ellipsis is dropped; None for a whole Description, which is the synopsis instead. */
  private[cinemas] def descriptionExcerpt(description: String): Option[String] =
    descriptionText(description).filter(SynopsisProse.isCutShort)
      .map(SynopsisProse.withoutCut).filter(_.nonEmpty)

  /** Each `<br><br>`-separated block as a paragraph (joined by a blank line, the convention the detail view
   *  renders), markup and entities flattened; None when that leaves nothing. */
  private def descriptionText(description: String): Option[String] =
    Some(ParagraphBreakPat.split(description).map(tools.TextNormalization.stripHtml).filter(_.nonEmpty).mkString("\n\n"))
      .filter(_.nonEmpty)

  /** All structured metadata mined from a Description: director, release year,
   *  and original title (when the production line carries one). */
  private[cinemas] def parseDescriptionMeta(description: String): FilmMeta = {
    val (year, originalTitle) = parseDescriptionProduction(description)
    FilmMeta(parseDescriptionDirector(description), year, originalTitle, parseDescriptionRuntime(description))
  }

  /** Runtime (minutes) from the production line's `YEAR, NNN’` / `YEAR, NNN min.`
   *  tail. None when the line carries no runtime. */
  private[cinemas] def parseDescriptionRuntime(description: String): Option[Int] =
    ProductionRuntimePat.findFirstMatchIn(description).map(_.group(1).nn.toInt) // `.nn`: the group is mandatory

  /** Release year + original title from a Description's production-line
   *  parenthetical. The year is the 4-digit number that follows the country
   *  word(s); the original title is the comma-terminated prefix before them.
   *
   *  That prefix is ambiguous: `(Casablanca, USA 1942)` carries a title, but
   *  `(USA, Japonia 1989)` opens on the first of two countries — both look like
   *  "X, Y YEAR". So we strip any trailing country tokens off the prefix (the
   *  ones sitting between a real title and the year-bearing country): what's left
   *  is the original title, or nothing when the prefix was countries all the way
   *  down. `(None, None)` when there's no production line at all. */
  private[cinemas] def parseDescriptionProduction(description: String): (Option[Int], Option[String]) =
    ProductionLinePat.findFirstMatchIn(description).map { m =>
      val year = m.group(2).nn.toIntOption // `.nn`: the group is mandatory
      // The candidate title is everything up to the last comma in the pre-year
      // prefix (`Casablanca, ` → "Casablanca"; no comma → the paren opened on the
      // country, so no title).
      val prefix = m.group(1).nn // `.nn`: the group is mandatory
      val originalTitle = prefix.lastIndexOf(',') match {
        case -1 => None
        case i  =>
          // Drop trailing country tokens so "USA, Japonia" → nothing and
          // "Mystery Train, USA" → "Mystery Train", while "Casablanca" stays.
          val parts = prefix.substring(0, i).split(',').map(_.trim).filter(_.nonEmpty)
          val titleParts = parts.reverse.dropWhile(isCountry).reverse
          Some(titleParts.mkString(", ")).filter(_.nonEmpty)
      }
      (year, originalTitle)
    }.getOrElse((None, None))

  /** Director names from a Description's `REŻYSERIA …` line — comma-split, with
   *  trailing sentence punctuation dropped. Empty when there's no director line
   *  (kids-film synopses and other Descriptions carry none). */
  private[cinemas] def parseDescriptionDirector(description: String): Seq[String] =
    DirectorLinePat.findFirstMatchIn(description).map(_.group(1).nn).toSeq // `.nn`: the group is mandatory
      .flatMap(_.split(","))
      .map(_.trim.stripSuffix(".").trim)
      .filter(_.nonEmpty)

  /** Undo the JS single-quoted-string escapes that matter for our fields. */
  private def unescapeJs(s: String): String =
    s.replace("\\'", "'").replace("\\\"", "\"").replace("\\/", "/").replace("\\\\", "\\")

  /**
   * Parse one MSI month page with full year context.  Returns one `RawSlot`
   * per unique event anchor found in the desktop showtime list.
   *
   * @parameter html       Raw HTML of the month page.
   * @parameter yearMonth  The calendar month this page was fetched for — used to
   *                   supply the year component missing from event-anchor text.
   * @parameter baseUrl    Base URL of the MSI host — resolves the booking links
   *                   (Jsoup's `attr("abs:href")`) and the poster URLs absolute.
   * @parameter cleanTitle Per-cinema title normalisation: returns the cleaned title
   *                   plus the screening-format display tokens (2D/NAP/DUB/…)
   *                   the MSI title buried in its text.
   */
  def parseMonthWithYear(html: String, yearMonth: YearMonth, baseUrl: String,
                         cleanTitle: String => (String, List[String])): Seq[RawSlot] = {
    val document = Jsoup.parse(html, baseUrl)
    val meta     = metaByName(html, baseUrl)
    Skins.iterator.map(parseBlocks(document, _, yearMonth, meta, cleanTitle)).find(_.nonEmpty).getOrElse(Seq.empty)
  }

  /** How one MSI skin lays out its film blocks: the block, the raw title in it, its desktop showtime anchors. The
   *  skins differ only in these, so they share everything else ([[parseBlocks]]). */
  private final case class Skin(blockSelector: String, rawTitleOf: org.jsoup.nodes.Element => String, showtimeAnchorSelector: String,
                                 eventTextOf: (org.jsoup.nodes.Element, org.jsoup.nodes.Element) => String = (_, anchor) => anchor.text)

  /** The skins, tried in order: the first that yields a slot is the page's. */
  private val Skins: Seq[Skin] = Seq(
    // Standard MSI skin: one `div.movies-movie__single` per film variant; the raw
    // title is the `title` attr of `.movies-movie__single__title`; showtimes are in
    // the desktop-only `div.movies-movie__single__options.d-none` list (the mobile
    // duplicate lacks the extra `d-none` class, so each event is counted once).
    Skin(
      "div.movies-movie__single",
      // The `title` attribute where the portal sets one; Kino Kijów's date-sorted page (2026-11) leaves it off and
      // carries the same text as the heading's content.
      m => Option(m.selectFirst(".movies-movie__single__title"))
        .map(heading => Option(heading.attr("title").trim).filter(_.nonEmpty).getOrElse(heading.text.trim)).getOrElse(""),
      "div.movies-movie__single__options.d-none ul.movies-movie__single__options__hours a[href]"),
    // Alternate "list-group" skin (e.g. Max Kino Świebodzin at
    // repertuar.maxkino.eu): each film is a `div.list-group-item.event-background`,
    // rendered twice — `visible-md visible-lg` (desktop) + `visible-xs visible-sm`
    // (mobile). We read only the desktop copy so each event is counted once. The
    // clean raw title lives in the poster anchor's `title` attr (the `.event-title`
    // text is polluted with a `Premiera!` badge span); showtimes are the
    // `a.badge-purple` anchors in `ul.repo-event-dates`, same `DD mmm HH:MM` text.
    Skin(
      "div.list-group-item.event-background.visible-md",
      m => Option(m.selectFirst("a[title]")).map(_.attr("title").trim).filter(_.nonEmpty).getOrElse(""),
      "ul.repo-event-dates a.badge-purple[href]"),
    // Third "media object" skin (Kino Wolność Szczecinek, bilety.sapik.pl):
    // each film is a `div.media` inside `div.panel-default.eventlist`; the
    // title is the `div.media-heading h4` text; showtimes are `a.btn-badge`
    // anchors under `ul.list-unstyled`.
    Skin(
      "div.panel-default.eventlist div.media",
      m => Option(m.selectFirst(".media-heading h4")).map(_.text.trim).filter(_.nonEmpty).getOrElse(""),
      "ul.list-unstyled a.btn-badge[href]"),
    // Fourth "timeline" skin (Kino Kijów's date-sorted page until 2026-11-19, kupbilet.kijow.pl): one
    // `div.cd-timeline-content.eventlist` per SCREENING; the `h2` repeats the date in a hidden lead-in before
    // " - " and the title after it; the date is the block's `span.cd-date`, the booking link its `a.btn-badge2`
    // (whose own text is "Rezerwuj lub kup bilet").
    Skin(
      "div.cd-timeline-content.eventlist",
      m => Option(m.selectFirst("h2")).map(_.text.trim).map(h2 => h2.indexOf(" - ") match {
        case -1    => h2
        case index => h2.substring(index + 3).trim
      }).getOrElse(""),
      "a.btn-badge2[href*=\"Default.aspx\"]",
      (block, _) => Option(block.selectFirst("span.cd-date")).map(_.text).getOrElse(""))
  )

  /** One pass over a skin's film blocks: for each block, read its raw title and
   *  desktop showtime anchors, clean the title, and emit a `RawSlot` per anchor. */
  private def parseBlocks(document: org.jsoup.nodes.Document, skin: Skin, yearMonth: YearMonth,
                          metaByName: Map[String, FilmMeta], cleanTitle: String => (String, List[String])): Seq[RawSlot] =
    document.select(skin.blockSelector).asScala.toSeq.flatMap { movieDiv =>
      val rawTitle        = skin.rawTitleOf(movieDiv)
      val (title, format) = cleanTitle(rawTitle)
      val meta            = metaByName.getOrElse(rawTitle, FilmMeta())
      if title.isEmpty then Seq.empty
      else movieDiv.select(skin.showtimeAnchorSelector).asScala.toSeq.flatMap { a =>
        val href    = a.attr("abs:href")
        val booking = if href.nonEmpty then Some(href) else None
        parseEventTime(skin.eventTextOf(movieDiv, a).trim, yearMonth).map { dt =>
          RawSlot(title, rawTitle, dt, booking, format, meta,
            EventIdPat.findFirstMatchIn(href).map(id => SiteEventId(id.group(1).nn.toLong.toString))) // `.nn`: the group is mandatory
        }
      }
    }

  private def parseEventTime(text: String, ym: YearMonth): Option[LocalDateTime] =
    EventTimePat.findFirstMatchIn(text).flatMap { m =>
      // "07 cze 17:00": the event text supplies day + month but not the year.  Use the year
      // from the YearMonth the page was fetched for.
      for
        month <- ScrapeDates.polishMonthAbbrev(m.group(2).nn) // `.nn`: the group is mandatory
        date  <- ScrapeDates.date(ym.getYear, month, m.group(1).nn.toInt) // `.nn`: the group is mandatory
        time  <- ScrapeClock.clock(m.group(3).nn, m.group(4).nn) // `.nn`: the groups read here are mandatory
      yield date.atTime(time)
    }

  /**
   * Group raw slots by title into [[CinemaMovie]] entries, deduplicating
   * showtimes by `(dateTime, bookingUrl)`.
   */
  def toMovies(slots: Seq[RawSlot], cinema: Cinema): Seq[CinemaMovie] =
    SlotsToMovies.fold(slots, _.title, s => Showtime(s.dateTime, s.booking, format = s.format)) {
      (title, group, showtimes) =>
        val metas = group.map(_.meta)
        CinemaMovie(
          movie     = Movie(
            title,
            runtimeMinutes = metas.flatMap(_.runtimeMinutes).headOption,
            releaseYear   = metas.flatMap(_.releaseYear).headOption,
            originalTitle = metas.flatMap(_.originalTitle).headOption,
            genres        = group.flatMap(_.genres).distinct,
            rawTitle      = group.map(_.rawTitle).headOption
          ),
          cinema    = cinema,
          posterUrl = metas.flatMap(_.posterUrl).headOption,
          synopsis  = metas.flatMap(_.synopsis).headOption,
          ageRating = group.flatMap(_.ageRating).headOption,
          synopsisExcerpt = metas.flatMap(_.synopsisExcerpt).headOption,
          director  = metas.map(_.director).find(_.nonEmpty).getOrElse(Seq.empty),
          showtimes = showtimes
        )
    }
}
