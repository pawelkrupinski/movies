package services.cinemas.pl

import java.time.{LocalDateTime, ZonedDateTime}
import java.util.Locale

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Success

import models.*
import org.jsoup.Jsoup
import play.api.libs.json.*
import services.cinemas.common.SlotsToMovies
import services.cinemas.common.{CinemaScraper, ListingLedger, ListingPages, ScrapeRuntime}
import tools.JsonLdNodes
import tools.{HttpFetch, HttpRead, TimeValue}

class CharlieMonroeClient(http: HttpFetch) extends CinemaScraper {

  val cinema: Cinema = CharlieMonroe
  private val PageUrl = "https://kinomalta.pl/seanse"

  // Per-film detail page carries production countries and the director in
  //   `<span class="wpmoly … meta label">Kraj:&nbsp;</span><span … meta value">
  //    <a …>Country</a><a …>Other</a></span>`
  // blocks (one `<a>` per country/director for co-productions and
  // co-directors). The listing exposes neither, so we fetch each film page
  // once in parallel and gracefully fall back to empty on any failure.
  private val CountryAnchorPat =
    """(?s)class="wpmoly[^"]*meta label[^"]*">Kraj:.*?class="wpmoly[^"]*meta value[^"]*">(.*?)</span>""".r
  private val DirectorAnchorPat =
    """(?s)class="wpmoly[^"]*meta label[^"]*">Reżyseria:.*?class="wpmoly[^"]*meta value[^"]*">(.*?)</span>""".r
  private val AnchorTextPat    = """<a[^>]*>([^<]+)</a>""".r

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(PageUrl)
  override def sourceUrl: Option[String] = Some(PageUrl)

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val movies = parseHtml(HttpRead.page(http, PageUrl))
    val urls   = movies.flatMap(_.filmUrl).distinct
    if (urls.isEmpty) movies
    else {
      val details = fetchDetails(urls)
      movies.map(m => withFacts(m, m.filmUrl.flatMap(details.get).getOrElse(DetailFacts.empty)))
    }
  }

  /** The film page's countries over the listing's, its directors where the listing names none. */
  private def withFacts(movie: CinemaMovie, facts: DetailFacts): CinemaMovie =
    movie.copy(
      movie    = if (facts.countries.isEmpty) movie.movie else movie.movie.copy(countries = facts.countries),
      director = if (movie.director.isEmpty) facts.director else movie.director)

  private def fetchDetails(urls: Seq[String]): Map[String, DetailFacts] =
    ListingPages.readEnrichment("charlie-monroe-detail", urls, identity, timeout = 1.minute)(fetchDetailFactsFor)
      .collect { case (url, Success(facts)) => url -> facts }.toMap

  private def fetchDetailFactsFor(detailUrl: String): DetailFacts =
    val html = HttpRead.page(http, detailUrl)
    DetailFacts(parseCountries(html), parseDirector(html))

  private def parseAnchorBlock(html: String, blockPat: scala.util.matching.Regex): Seq[String] =
    blockPat.findFirstMatchIn(html).toSeq.flatMap { m =>
      AnchorTextPat.findAllMatchIn(m.group(1)).map(_.group(1).trim).filter(_.nonEmpty).toSeq
    }

  def parseCountries(html: String): Seq[String] = parseAnchorBlock(html, CountryAnchorPat)

  def parseDirector(html: String): Seq[String] = parseAnchorBlock(html, DirectorAnchorPat)

  /** Genres from a listing card's `div.meta` line, which reads
   *  "Czarna komedia, Thriller / 139 min" — the comma-separated genre list
   *  precedes the ` / ` runtime. The runtime segment is filtered out so a
   *  card carrying only "NN min" yields no spurious genre. */
  def parseMetaGenres(metaText: String): Seq[String] =
    metaText.split("/").headOption.toSeq.flatMap(
      _.split(",").map(_.trim)
        .filter(_.nonEmpty)
        .filterNot(_.matches("(?i).*\\d+\\s*min.*"))
        .map(tools.TextNormalization.titleCaseIfAllLower)
    )

  private def parseHtml(html: String): Seq[CinemaMovie] = {
    val document = Jsoup.parse(html)

    val screenings = JsonLdNodes.of(document).ofType("ScreeningEvent").flatMap(parseScreeningEvent)

    val roomMap = collection.mutable.Map[(String, String, String), String]()
    val detailsByTitle = document.select("article.movie-card").asScala.flatMap { article =>
      Option(article.selectFirst("h2.title")).map(_.text().trim).map { title =>
        article.select(".showtimes-row").asScala.foreach { row =>
          val hall = Option(row.selectFirst(".hall-label")).map(_.text().trim).filter(_.nonEmpty)
          hall.foreach { hallName =>
            row.select("button.btn-showtime").asScala.foreach { btn =>
              val time = Option(btn.selectFirst("span.time")).map(_.text().trim)
              val date = Option(btn.selectFirst("span.price")).flatMap(element => normalizeDateKey(element.text()))
              for (t <- time; d <- date)
                roomMap((title.toLowerCase(Locale.ROOT), d, t)) = hallName
            }
          }
        }
        val filmUrl   = Option(article.selectFirst("a[href*=/movies/]")).map(_.attr("href"))
        val synopsis  = Option(article.selectFirst("p.desc")).map(_.text().replaceAll("\\.{3,}$", "").trim).filter(_.nonEmpty)
        val posterUrl = Option(article.selectFirst("img[data-src]")).map(_.attr("data-src"))
        val genres    = Option(article.selectFirst("div.meta")).map(_.text()).map(parseMetaGenres).getOrElse(Seq.empty)
        title -> ArticleDetails(filmUrl, synopsis, posterUrl, genres)
      }
    }.toMap

    def showtimeOf(event: ScreeningEntry) = {
      val dKey    = dateKey(event.dateTime.getYear, event.dateTime.getMonthValue, event.dateTime.getDayOfMonth)
      val timeKey = "%02d:%02d".format(event.dateTime.getHour, event.dateTime.getMinute)
      Showtime(event.dateTime, event.bookingUrl, roomMap.get((event.movie.title.toLowerCase(Locale.ROOT), dKey, timeKey)))
    }
    SlotsToMovies.fold(screenings, _.movie.title, showtimeOf, distinctBy = SlotsToMovies.keepEvery,
      order = SlotsToMovies.MovieOrder.asGrouped) { (title, events, showtimes) =>
        val sorted  = events.sortBy(_.dateTime)
        val details = detailsByTitle.getOrElse(title, ArticleDetails(None, None, None, Seq.empty))
        CinemaMovie(
          movie     = events.minBy(_.dateTime).movie.copy(genres = details.genres),
          cinema    = CharlieMonroe,
          posterUrl = details.posterUrl.orElse(sorted.flatMap(_.posterUrl).headOption),
          filmUrl   = details.filmUrl,
          synopsis  = details.synopsis,
          showtimes = showtimes
        )
    }
  }

  /** The listing renders the showtime date in `span.price` without
   *  zero-padding the day ("2.06.2026"), so normalise it to the same
   *  zero-padded "DD.MM.YYYY" the JSON-LD-derived lookup key uses — else
   *  any day (or month) < 10 fails to match and the room is dropped. */
  private def normalizeDateKey(raw: String): Option[String] =
    raw.trim.split('.') match {
      case Array(d, m, y) => for { year <- y.toIntOption; month <- m.toIntOption; day <- d.toIntOption } yield dateKey(year, month, day)
      case _              => None
    }

  private def dateKey(year: Int, month: Int, day: Int): String =
    "%02d.%02d.%d".format(day, month, year)

  private case class ArticleDetails(filmUrl: Option[String], synopsis: Option[String], posterUrl: Option[String], genres: Seq[String])

  /** Facts the per-film detail page yields in one fetch. */
  private case class DetailFacts(countries: Seq[String], director: Seq[String])
  private object DetailFacts {
    val empty: DetailFacts = DetailFacts(Seq.empty, Seq.empty)
  }

  private case class ScreeningEntry(
    movie:      Movie,
    dateTime:   LocalDateTime,
    posterUrl:  Option[String],
    bookingUrl: Option[String]
  )

  /** One `ScreeningEvent` node (the caller picks them by type) as a screening; None when it lacks a title or start. */
  private def parseScreeningEvent(json: JsValue): Option[ScreeningEntry] =
    for {
      title     <- (json \ "workPresented" \ "name").asOpt[String]
      startDate <- (json \ "startDate").asOpt[String]
      dateTime  <- TimeValue.of(ZonedDateTime.parse(startDate).toLocalDateTime)
    } yield {
      val runtimeMinutes = (json \ "workPresented" \ "duration").asOpt[String].flatMap(ScrapeRuntime.isoDurationMinutes(_))
      val releaseYear    = (json \ "workPresented" \ "dateCreated").asOpt[Int]
                             .orElse((json \ "workPresented" \ "copyrightYear").asOpt[Int])
      ScreeningEntry(
        movie      = Movie(title, runtimeMinutes, releaseYear),
        dateTime   = dateTime,
        posterUrl  = (json \ "workPresented" \ "image").asOpt[String].filter(_.nonEmpty),
        bookingUrl = (json \ "offers" \ "url").asOpt[String].filter(_.nonEmpty)
      )
    }
}
