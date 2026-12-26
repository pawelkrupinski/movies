package services.cinemas

import models.{CinemaMovie, Movie, Showtime}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.pl.HeliosClient
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDateTime

/** Mutation-targeted edges of [[HeliosClient]]'s merging of one film listed twice (which listing is the base, which fields
 *  fill from the other) and of its dropping of a title that a more specific one shows at the same time. */
class HeliosMergeEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val client = new HeliosClient(tools.StoredOnlyFetch, titles = titleNormalizer, today = _root_.tools.SpecClock.PinnedDay)

  private val filmPage  = Some("https://helios.pl/poznan/kino-helios/filmy/drzewo-magii-4413")
  private val eventPage = Some("https://helios.pl/poznan/kino-helios/wydarzenie/drzewo-magii-knt-2582")

  private def listing(title: String, filmUrl: Option[String], year: Option[Int] = None, synopsis: Option[String] = None, times: Seq[String] = Seq("2026-06-07T16:00"),
                      countries: Seq[String] = Nil, genres: Seq[String] = Nil, cast: Seq[String] = Nil, director: Seq[String] = Nil): CinemaMovie =
    CinemaMovie(movie = Movie(title = title, releaseYear = year, countries = countries, genres = genres), cinema = client.cinema, posterUrl = None, filmUrl = filmUrl,
      synopsis = synopsis, cast = cast, director = director, showtimes = times.map(t => Showtime(LocalDateTime.parse(t), bookingUrl = None)))

  private def mergedSynopsis(a: CinemaMovie, b: CinemaMovie): Option[String] = client.mergeDuplicateFilms(Seq(a, b)).loneElement.synopsis

  private implicit class Lone[A](xs: Seq[A]) { def loneElement: A = { xs should have size 1; xs.head } }

  "mergeDuplicateFilms" should "base a merge on the first listing when both rank alike" in {
    mergedSynopsis(listing("Drzewo magii", filmPage, synopsis = Some("first")), listing("Drzewo magii ", filmPage, synopsis = Some("second"))) shouldBe Some("first")
  }

  it should "base a merge on the higher ranked listing, the canonical film page above any other page" in {
    mergedSynopsis(listing("Drzewo magii", filmPage, synopsis = Some("film")), listing("Drzewo magii ", eventPage, synopsis = Some("event"))) shouldBe Some("film")
    mergedSynopsis(listing("Drzewo magii", eventPage, synopsis = Some("event")), listing("Drzewo magii ", filmPage, synopsis = Some("film"))) shouldBe Some("film")
  }

  it should "rank a listing with a page of any kind above one with a year only" in {
    mergedSynopsis(listing("Drzewo magii", None, year = Some(2026), synopsis = Some("year")), listing("Drzewo magii ", eventPage, synopsis = Some("page"))) shouldBe Some("page")
    mergedSynopsis(listing("Drzewo magii", None, synopsis = Some("none")), listing("Drzewo magii ", None, year = Some(2026), synopsis = Some("year"))) shouldBe Some("year")
  }

  it should "keep the base's countries, genres, cast and director, and fill each from the other only where the base has none" in {
    val full  = listing("Drzewo magii", filmPage, countries = Seq("PL"), genres = Seq("Dramat"), cast = Seq("A"), director = Seq("B"))
    val other = listing("Drzewo magii ", eventPage, countries = Seq("US"), genres = Seq("Komedia"), cast = Seq("C"), director = Seq("D"))
    val kept = client.mergeDuplicateFilms(Seq(full, other)).loneElement
    (kept.movie.countries, kept.movie.genres, kept.cast, kept.director) shouldBe ((Seq("PL"), Seq("Dramat"), Seq("A"), Seq("B")))
    val filled = client.mergeDuplicateFilms(Seq(listing("Drzewo magii", filmPage), other)).loneElement
    (filled.movie.countries, filled.movie.genres, filled.cast, filled.director) shouldBe ((Seq("US"), Seq("Komedia"), Seq("C"), Seq("D")))
  }

  "screeningIdOf" should "read the screening of a box office link, and none from any other link" in {
    HeliosClient.screeningIdOf("https://bilety.helios.pl/screen/7e0c1a3e-5b4a?cinemaId=815face9") shouldBe Some("7e0c1a3e-5b4a")
    HeliosClient.screeningIdOf("https://bilety.helios.pl/screen/7e0c1a3e-5b4a") shouldBe Some("7e0c1a3e-5b4a")
    HeliosClient.screeningIdOf("https://example.com/screen/7e0c1a3e-5b4a?cinemaId=815face9") shouldBe None
  }

  "removeLessSpecificOverlaps" should "drop a title that a more specific one, shown at the same time, extends" in {
    val plain    = listing("Tom i Jerry", None, times = Seq("2026-06-07T16:00", "2026-06-07T18:00"))
    val specific = listing("Tom i Jerry - seanse z konkursami HDD", None, times = Seq("2026-06-07T16:00"))
    val unrelated = listing("Drzewo magii", None, times = Seq("2026-06-07T16:00"))
    client.removeLessSpecificOverlaps(Seq(plain, specific, unrelated)).map(_.movie.title) shouldBe Seq("Tom i Jerry - seanse z konkursami HDD", "Drzewo magii")
  }

  it should "keep a title the longer one extends only within a word, or at another time" in {
    val short     = listing("Tom", None, times = Seq("2026-06-07T16:00"))
    val sameWord  = listing("Tomorrow", None, times = Seq("2026-06-07T16:00"))
    val later     = listing("Tom i Jerry", None, times = Seq("2026-06-07T20:00"))
    client.removeLessSpecificOverlaps(Seq(short, sameWord, later)).map(_.movie.title) shouldBe Seq("Tom", "Tomorrow", "Tom i Jerry")
  }
}
