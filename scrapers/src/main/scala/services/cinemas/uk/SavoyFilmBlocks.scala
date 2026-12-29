package services.cinemas.uk

import java.time.LocalDate

import scala.jdk.CollectionConverters.*
import models.*
import org.jsoup.Jsoup
import org.jsoup.nodes.Element
import services.cinemas.common.{AgeRating, ScrapeClock, SlotsToMovies}
import tools.Whitespace.collapsedSpaces

/**
 * The Savoy Systems `WhatsOn` page of a venue whose template carries no `var Events` literal (Kinema in the Woods,
 * Cannock's Electric Palace, Movie Starr Canvey Island, 2026-12-05): the page is server-rendered, one block per film.
 *
 * {{{
 * <div class="twelvecol film ProgType549">
 *   <h2 class="film-title"><a href="WhatsOn?Film=10414343">The Cat in the Hat<img class="rating" alt="U"/></a></h2>
 *    *   <img src="https://images.savoysystems.co.uk/EPC/10414341.jpg"/>
 *   <p class="synopsis">Assigned his toughest mission yet, …</p>      cut at ~200 characters when long
 *   <li><span class="icon icon-stopwatch"></span> 108 minutes</li>
 *   <ul class="film-times"><li><span class="date">Sat 5 Dec</span> <a href="Booking?…TcsPerformance_10414364">14:00</a>…
 * }}}
 *
 * One request is the programme, every date the box office sells (its ComingSoon page lists the same performances). The
 * rows' dates carry no year: [[UkPrintedDay]] places them (the next occurrence of that weekday and date). A long synopsis is cut
 * with an ellipsis; the film's own page (`WhatsOn?Film=<id>`) holds it whole, so it is read for those films only.
 * The template offers no director, cast, year, genres, trailer or screen.
 */
private[uk] object SavoyFilmBlocks {

  private val FilmId  = """Film=(\d+)""".r
  private val Minutes = """(\d{1,3})\s*min""".r
  private val Cut     = """(?:\.\.\.|…)\s*$""".r

  /** Whether the page is this template's: its film blocks and no `var Events` literal. */
  def hasBlocks(html: String): Boolean = html.contains("""id="whats-on"""") && !html.contains("var Events =")

  /** The URL of each film's own page whose listed synopsis is cut short. */
  def cutShort(html: String, dllBase: String): Seq[String] =
    films(Jsoup.parse(html, dllBase)).flatMap(film => synopsisOf(film).filter(Cut.findFirstIn(_).isDefined).flatMap(_ => pageOf(film)))

  /** The film page's synopsis: the paragraphs under its "Synopsis" heading. */
  def fullSynopsis(filmPage: String): Option[String] =
    Jsoup.parse(filmPage).select("h2.subtitle").asScala.find(_.text.trim.equalsIgnoreCase("synopsis")).flatMap { heading =>
      val paragraphs = heading.nextElementSiblings().asScala.iterator.takeWhile(_.tagName == "p")
      Some(paragraphs.map(_.text.collapsedSpaces).filter(_.nonEmpty).mkString("\n")).filter(_.nonEmpty)
    }

  /** The page → one [[CinemaMovie]] per film with a performance from `today` on; `fullSynopses` holds the film pages
   *  read for [[cutShort]], by URL. */
  def parse(html: String, dllBase: String, cinema: Cinema, today: LocalDate, fullSynopses: Map[String, String]): Seq[CinemaMovie] = {
    val page = Jsoup.parse(html, dllBase)
    require(Option(page.selectFirst("#whats-on")).isDefined, "no '#whats-on' block on the page — the Savoy template changed")
    val slots = for
      film  <- films(page)
      title <- titleOf(film).toSeq
      row   <- film.select("ul.film-times > li").asScala.toSeq
      day   <- UkPrintedDay.Pattern.findFirstMatchIn(row.select("span.date").text).flatMap(UkPrintedDay.date(_, today)).toSeq if !day.isBefore(today)
      link  <- row.select("a.button").asScala.toSeq
      time  <- ScrapeClock.meridiemClockIn(link.text).toSeq
    yield (film, title, Showtime(dateTime = day.atTime(time), bookingUrl = Some(link.attr("abs:href")).filter(_.nonEmpty)))

    SlotsToMovies.fold(slots, _._2, _._3) { (title, group, showtimes) =>
      val film = group.first._1
      CinemaMovie(
        movie = Movie(
          title          = title,
          runtimeMinutes = Minutes.findFirstMatchIn(film.select("ul.info li:has(.icon-stopwatch)").text).map(_.group(1).nn.toInt).filter(_ > 0)), // `.nn`: the group is mandatory
        cinema      = cinema,
        posterUrl   = Option(film.selectFirst(".fourcol img[src]")).map(_.attr("abs:src")).filter(_.nonEmpty),
        filmUrl     = pageOf(film),
        synopsis    = pageOf(film).flatMap(fullSynopses.get).orElse(synopsisOf(film)),
        showtimes   = showtimes,
        externalIds = pageOf(film).flatMap(url => FilmId.findFirstMatchIn(url)).map(m => "savoy" -> m.group(1).nn).toMap, // `.nn`: the group is mandatory
        ageRating   = Option(film.selectFirst("h2.film-title img.rating")).flatMap(img => AgeRating.normalize(img.attr("alt")))
      )
    }
  }

  private def films(page: org.jsoup.nodes.Document): Seq[Element] = page.select("#whats-on div.film").asScala.toSeq

  private def titleOf(film: Element): Option[String] =
    Option(film.selectFirst("h2.film-title a")).map(_.ownText.collapsedSpaces).filter(_.nonEmpty)

  private def pageOf(film: Element): Option[String] =
    Option(film.selectFirst("h2.film-title a")).map(_.attr("abs:href")).filter(_.nonEmpty)

  private def synopsisOf(film: Element): Option[String] =
    Option(film.selectFirst("p.synopsis")).map(_.text.trim).filter(s => s.nonEmpty && !s.equalsIgnoreCase("tbc"))
}
