package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}

import models.*
import org.jsoup.parser.Parser
import play.api.libs.json.*
import services.cinemas.common.ScraperParse.jsonText
import services.cinemas.common.{AgeRating, ScraperParse, SlotsToMovies, VenueCategory}
import tools.Whitespace.collapsedSpaces
import tools.TimeValue

/** The hand-lookup reading of the Savoy What's On page, frozen for the equivalence proof. Delete with its spec once landed. */
object SavoyClientFrozen {
  /** The script literal holding the programme. */
  private val EventsAssignment = "var Events ="

  /** "BBFC Rating: (12A)" inside the rating image's alt text. */
  private val BbfcAlt = """BBFC Rating:\s*\(([^)]+)\)""".r

  private case class Slot(event: JsObject, title: String, showtime: Showtime)

  /** The `WhatsOn` page → one [[CinemaMovie]] per titled event with a screening from
   *  `today` on. A page without the literal throws: that is a template change, not an
   *  empty programme. */
  def parse(html: String, dllBase: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val events = (eventsLiteral(html) \ "Events").as[Seq[JsObject]]
    val slots = for {
      event <- events
      title <- titleOf(event).toSeq
      perf  <- (event \ "Performances").asOpt[Seq[JsObject]].getOrElse(Nil)
      when  <- startOf(perf).toSeq if !when.toLocalDate.isBefore(today)
    } yield Slot(event, title, Showtime(
      dateTime   = when,
      bookingUrl = (perf \ "URL").asOpt[String].filter(_.nonEmpty).map(u => if (u.startsWith("http")) u else s"$dllBase$u"),
      room       = jsonText(perf \ "AuditoriumName"),
      format     = if ((perf \ "SU").asOpt[String].contains("Y")) List("SUB") else Nil
    ))

    // the venue's own filing of each event: "Live Music", "Theatre" mark the live shows a mixed venue sells beside its films
    val filed = events.flatMap(event => titleOf(event).map(_ -> jsonText(event \ "TypeDescription").getOrElse(""))).groupMap(_._1)(_._2)
    SlotsToMovies.fold(slots, _.title, _.showtime) { (title, group, showtimes) =>
      val event = group.first.event
      def text(field: String): Option[String] =
        (event \ field).asOpt[String].map(unescape).filter(_.nonEmpty)
      def names(field: String): Seq[String] =
        text(field).toSeq.flatMap(ScraperParse.commaItems)
      val credits = SavoyClient.Credits.read(names("Director"), names("Year"), names("Cast"), names("Country"))
      CinemaMovie(
        movie = Movie(
          title          = title,
          runtimeMinutes = (event \ "RunningTime").asOpt[Int].filter(_ > 0),
          releaseYear    = text("Year").flatMap(ScraperParse.yearIn).orElse(credits.year),
          countries      = credits.countries,
          genres         = text("Genre").toSeq.flatMap(ScraperParse.listItems)   // "Action / Adventure", "Animation, Comedy": a venue that fills it in (Forum Hexham)
        ),
        cinema      = cinema,
        posterUrl   = text("ImageURL"),
        filmUrl     = text("URL"),
        synopsis    = text("Synopsis").flatMap(synopsisPastCredits),
        cast        = credits.cast,
        director    = credits.director,
        showtimes   = showtimes,
        externalIds = (event \ "ID").asOpt[Long].map(id => "savoy" -> id.toString).toMap,
        ageRating   = text("Rating").flatMap(BbfcAlt.findFirstMatchIn(_)).flatMap(m => AgeRating.normalize(m.group(1)))
      )
    }.filterNot(movie => VenueCategory.filedAsLiveShow(filed.getOrElse(movie.movie.title, Nil), movie))
  }

  /** A credits line heading a synopsis, as one venue types it:
   *  "Director : Chris Columbus    Writer: John Hughes    Stars: Macaulay Culkin, …    An eight-year-old…"
   *  (2026-11-16). The event's own Director and Cast fields carry the same credits. */
  private val CreditsHeading =
    """(?iu)^\s*(?:(?:directors?|directed\s+by|writers?|stars|starring|cast)\s*:[^\n]*?(?:\s{3,}|\n))+""".r

  /** The synopsis without the credits line heading it; none when nothing else is left. */
  private def synopsisPastCredits(synopsis: String): Option[String] =
    Some(CreditsHeading.replaceFirstIn(synopsis, "").trim).filter(_.nonEmpty)


  /** The JSON object assigned to `var Events`, cut at its own closing brace: Play's parser
   *  rejects the `</script>` that follows it rather than stopping after one value. */
  private def eventsLiteral(html: String): JsValue = {
    val at = html.indexOf(EventsAssignment)
    require(at >= 0, s"no '$EventsAssignment' literal in the page — the Savoy template changed")
    val start = html.indexOf('{', at)
    Json.parse(html.substring(start, endOfObject(html, start)))
  }

  /** The index just past the `}` closing the object opened at `start`, skipping braces
   *  inside string literals (titles and synopses carry them). */
  private def endOfObject(s: String, start: Int): Int = {
    @annotation.tailrec
    def scan(i: Int, depth: Int, inString: Boolean): Int =
      if (i >= s.length) throw new IllegalArgumentException("the 'var Events' literal never closes")
      else (s.charAt(i), inString) match {
        case ('\\', true)               => scan(i + 2, depth, inString)
        case ('"', _)                   => scan(i + 1, depth, !inString)
        case (_, true)                  => scan(i + 1, depth, inString)
        case ('{', _)                   => scan(i + 1, depth + 1, inString)
        case ('}', _) if depth == 1     => i + 1
        case ('}', _)                   => scan(i + 1, depth - 1, inString)
        case _                          => scan(i + 1, depth, inString)
      }
    scan(start, 0, inString = false)
  }

  private def titleOf(event: JsObject): Option[String] =
    (event \ "Title").asOpt[String].map(unescape).map(_.collapsedSpaces).filter(_.nonEmpty)

  /** "2026-10-15" + "1830" → 2026-10-15T18:30. */
  private def startOf(perf: JsObject): Option[LocalDateTime] =
    for {
      day  <- (perf \ "StartDate").asOpt[String]
      hhmm <- (perf \ "StartTime").asOpt[String].filter(_.matches("\\d{4}"))
      at   <- TimeValue.of(LocalDateTime.parse(s"${day}T${hhmm.take(2)}:${hhmm.drop(2)}"))
    } yield at

  /** Savoy HTML-escapes its text fields inside the JSON ("Royal Ballet &amp; Opera"). */
  private def unescape(s: String): String = Parser.unescapeEntities(s, false).trim
}