package services.cinemas.pl

import java.time.LocalDateTime

import scala.jdk.CollectionConverters.*

import models.*
import org.jsoup.Jsoup
import services.cinemas.common.{CinemaScraper, ListingLedger, ListingPages, SiteFilmId}
import services.cinemas.common.{ScraperParse, SlotsToMovies}
import tools.{HttpFetch, HttpRead}

/**
 * Kino Kultura (Warszawa, SFP). The page loads its schedule via AJAX: the main
 * page embeds a per-load nonce (`u_time`) and a `rep_posters(nonce, date)` call
 * per day; each day's `rep_posters.php` response lists screenings as
 * `rep_movie(...)` onclicks plus a poster image per film. We read the nonce +
 * date list off the main page (so the fixture replay is deterministic) and pull
 * showtimes from each day's response. Film metadata is left to TMDB enrichment.
 */
class KinoKulturaClient(http: HttpFetch) extends CinemaScraper {

  val cinema: Cinema = KinoKultura

  private val BaseUrl    = "https://www.kinokultura.pl"
  private val PostersUrl = s"$BaseUrl/_core/_include/_rep/rep_posters.php"
  private val BookingFmt = (date: String) => s"https://rezerwacja.kinokultura.pl/MSI/mvc/pl?sort=Flow&date=$date&datestart=0"

  private val NoncePat = """rep_posters\('(\d+)'""".r
  private val DatePat  = """rep_posters\('\d+',\s*'(\d{4}-\d{2}-\d{2})'""".r
  // rep_movie('nonce','filmId','hour','min','date','room',...)
  private val MoviePat = """rep_movie\('\d+',\s*'(\d+)','(\d+)','(\d+)','(\d{4}-\d{2}-\d{2})','(\d)'""".r
  private val PosterPat = """foto,(\d+),""".r

  private case class RawSlot(filmId: SiteFilmId, title: String, dateTime: LocalDateTime, room: Option[String],
                             booking: String, poster: Option[String])

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(BaseUrl, "https://rezerwacja.kinokultura.pl")
  override def sourceUrl: Option[String] = Some(BaseUrl)

  def fetch()(using ListingLedger): Seq[CinemaMovie] = {
    val days  = dayUrls(HttpRead.page(http, s"$BaseUrl/"))
    val slots = ListingPages.readMore("kino-kultura-days", days, identity[String])(HttpRead.page(http, _)).map(_._2).flatMap(parseDay)

    SlotsToMovies.fold(slots, _.filmId, s => Showtime(s.dateTime, Some(s.booking), s.room, Nil),
      distinctBy = SlotsToMovies.byTimeAndRoom, order = SlotsToMovies.MovieOrder.asGrouped) { (_, group, showtimes) =>
      val primary = group.first
      CinemaMovie(
        movie     = Movie(title = primary.title, runtimeMinutes = None, releaseYear = None),
        cinema    = cinema,
        posterUrl = primary.poster,
        showtimes = showtimes
      )
    }
  }

  /** Each programme day's poster-page URL, as the main page's posters script names them under its nonce: none when it
   *  names no nonce or no day. */
  private def dayUrls(main: String): Seq[String] =
    NoncePat.findFirstMatchIn(main).map(_.group(1).nn).filter(_.nonEmpty).toSeq.flatMap { nonce => // `.nn`: the group is mandatory
      DatePat.findAllMatchIn(main).map(_.group(1)).toSeq.distinct.map(date => s"$PostersUrl?ajax=1&u_time=$nonce&rep_date=$date")
    }

  private def parseDay(html: String): Seq[RawSlot] = {
    val document = Jsoup.parse(html)
    // film id → (title, poster) from the poster images.
    val byId = document.select("img.poster_photo").asScala.toSeq.flatMap { img =>
      val src = img.attr("src")
      PosterPat.findFirstMatchIn(src).map(_.group(1)).map { id =>
        val poster = Some(ScraperParse.onSite(BaseUrl)(src))
        id -> (img.attr("title").trim, poster)
      }
    }.toMap

    MoviePat.findAllMatchIn(html).toSeq.flatMap { m =>
      val filmId = m.group(1).nn // `.nn`: the group is mandatory
      val date   = m.group(4).nn // `.nn`: the group is mandatory
      byId.get(filmId).filter(_._1.nonEmpty).flatMap { case (title, poster) =>
        ScraperParse.isoDateTime(s"${date}T${pad(m.group(2).nn)}:${pad(m.group(3).nn)}:00").map { dt => // `.nn`: the groups read here are mandatory
          val room = m.group(5).nn match { case "0" => Some("Kultura"); case "1" => Some("Rejs"); case _ => None } // `.nn`: the group is mandatory
          RawSlot(SiteFilmId(filmId), title, dt, room, BookingFmt(date), poster)
        }
      }
    }
  }

  private def pad(s: String): String = if s.length == 1 then s"0$s" else s
}
