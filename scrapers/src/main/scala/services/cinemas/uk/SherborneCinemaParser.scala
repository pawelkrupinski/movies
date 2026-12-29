package services.cinemas.uk

import java.time.{LocalDate, LocalDateTime}
import java.util.Locale

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, BookedScreening, ScrapeClock, ScrapeHorizon, ScraperParse, SlotsToMovies}
import services.cinemas.uk.UkText.plain

/**
 * Pure reading of the Sherborne Cinema's own site (`sherbornecinema.co.uk`, captured 2026-12-04):
 *
 *  - `/programme`: a panel for each day ("Sat 5th December") holding a slot for each screening, split by rules: the poster,
 *    "TITLE (12A) 116 mins", the time ("1.00pm") and a BOOK NOW link. A slot with no certificate ("FILM TBC") is no film yet;
 *  - `/film-info`: a block for each film with a trailer embed, "TITLE (cert) mins", the synopsis and the Director, Writers and
 *    Actors lines. It offers no year, country or genre.
 */
object SherborneCinemaParser {

  private final case class Slot(title: String, rawTitle: String, rating: String, runtime: Option[Int], poster: Option[String], dateTime: LocalDateTime, booking: Option[String])
    extends BookedScreening { def format: List[String] = Nil }

  /** What the film-info page says of one film. */
  private final case class Info(synopsis: Option[String], director: Seq[String], cast: Seq[String], trailer: Option[String])

  private val Billing = """^(.+?)\s*\((U|PG|12A?|15|18)\)\s*(\d+|Tbc)\s*[Mm]ins?\s+(.*)$""".r
  private val Heading = """^(.+?)\s*\((?:U|PG|12A?|15|18)\).*$""".r
  private val Trailer = """https://www\.youtube\.com/embed/[\w-]+""".r

  /** The programme's films with every showing from `today` on, each with what the film-info page offers. */
  def films(programme: String, filmInfo: String, cinema: Cinema, today: LocalDate): Seq[CinemaMovie] = {
    val doc = Jsoup.parse(programme, "https://www.sherbornecinema.co.uk/programme")
    require(Option(doc.selectFirst("div.alphapanel")).isDefined, "the Sherborne's programme has no panels — the site changed")
    val infos = infoByTitle(Jsoup.parse(filmInfo))
    val slots = doc.select("div.alphapanel").asScala.toSeq.flatMap(panel => dayOf(panel, today).toSeq.flatMap(slotsOf(panel, _)))
      .filter(slot => ScrapeHorizon.includes(today)(slot.dateTime.toLocalDate))
    SlotsToMovies.fold(slots, _.title, _.showtime)((title, group, showtimes) => movie(title, group, infos.get(key(title)), showtimes, cinema))
  }

  private def dayOf(panel: Element, today: LocalDate): Option[LocalDate] =
    Option(panel.selectFirst("h3")).flatMap(h => UkPrintedDay.Pattern.findFirstMatchIn(h.text.plain)).flatMap(UkPrintedDay.date(_, today))

  private def slotsOf(panel: Element, day: LocalDate): Seq[Slot] =
    Option(panel.selectFirst("div.bold-class")).toSeq.flatMap(_.html.split("""<hr\s*/?>""").toSeq).flatMap(slot(_, day))

  private def slot(chunk: String, day: LocalDate): Option[Slot] = {
    val part = Jsoup.parse(chunk, "https://www.sherbornecinema.co.uk/programme")
    val text = part.text.plain
    Billing.findFirstMatchIn(text).flatMap { m =>
      ScrapeClock.meridiemClockIn(m.group(4).nn).map { time => // `.nn`: the group is mandatory
        val raw = m.group(1).nn.trim // `.nn`: the group is mandatory
        Slot(ScraperParse.sentenceCase(raw), raw, AgeRating.normalize(m.group(2).nn).getOrElse(m.group(2).nn), Option(m.group(3)).filter(_.forall(_.isDigit)).map(_.toInt).filter(_ > 0), // `.nn`: the groups read here are mandatory
          Option(part.selectFirst("img")).map(_.attr("abs:src")).filter(_.nonEmpty), day.atTime(time),
          part.select("a").asScala.find(_.text.contains("BOOK NOW")).map(_.attr("abs:href")).filter(_.nonEmpty))
      }
    }
  }

  private def movie(title: String, group: SlotsToMovies.SlotGroup[Slot], info: Option[Info], showtimes: Seq[Showtime], cinema: Cinema): CinemaMovie = {
    val first = group.first
    CinemaMovie(
      movie      = Movie(title = title, runtimeMinutes = group.flatMap(_.runtime).headOption, rawTitle = Some(first.rawTitle).filter(_ != title)),
      cinema     = cinema,
      posterUrl  = group.flatMap(_.poster).headOption,
      filmUrl    = Some("https://www.sherbornecinema.co.uk/film-info"),
      synopsis   = info.flatMap(_.synopsis),
      cast       = info.toSeq.flatMap(_.cast),
      director   = info.toSeq.flatMap(_.director),
      showtimes  = showtimes,
      trailerUrl = info.flatMap(_.trailer),
      ageRating  = Some(first.rating))
  }

  private def key(title: String): String = title.toLowerCase(Locale.ROOT).replaceAll("""[^\p{L}\p{N}]+""", " ").trim

  private def infoByTitle(doc: org.jsoup.nodes.Document): Map[String, Info] =
    doc.select("div.film-info").asScala.toSeq.flatMap { block =>
      Option(block.selectFirst("h2")).flatMap(h => Heading.findFirstMatchIn(h.text.plain)).map(_.group(1).nn).map(title => key(title) -> blockInfo(block)) // `.nn`: the group is mandatory
    }.reverse.toMap

  private def blockInfo(block: Element): Info = {
    val lines = Option(block.selectFirst("p")).toSeq.flatMap(ScraperParse.linesOf).map(_.plain).filter(_.nonEmpty)
    def credit(label: String) = lines.find(_.startsWith(label)).toSeq.flatMap(_.stripPrefix(label).split(",").toSeq).map(_.trim).filter(_.nonEmpty)
    Info(
      synopsis = lines.find(line => !line.matches("""(?i)\d+\s*mins?""") && !line.matches("""^(Director|Writers|Actors):.*""")).map(_.replaceFirst("""\s*BOOK NOW\s*$""", "")).filter(_.nonEmpty),
      director = credit("Director:").flatMap(_.split("""\s+&\s+""").toSeq),
      cast     = credit("Actors:"),
      trailer  = Trailer.findFirstIn(Option(block.parent).map(_.html).getOrElse("")))
  }
}
