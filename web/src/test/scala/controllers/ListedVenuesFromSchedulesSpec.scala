package controllers

import java.time.{LocalDate, LocalDateTime}

import models.{City, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `MovieControllerService.listedVenues`: the venues the schedules (already cut at now) still show a showtime at feed
 *  `ListedVenues`, so an unscraped venue whose last showtime has passed is off the web's lists as well as the API's. */
class ListedVenuesFromSchedulesSpec extends AnyFlatSpec with Matchers {

  private val city                   = City.all.find(c => c.cinemas.size > 3 && c.cinemas.exists(v => models.UnscrapedVenues.names(v.displayName))).get
  private val unscrapedAll           = city.cinemas.filter(v => models.UnscrapedVenues.names(v.displayName))
  private val Seq(dark, lit)         = unscrapedAll.take(2)
  private val scraped                = city.cinemas.find(v => !models.UnscrapedVenues.names(v.displayName)).get
  private val day                    = LocalDate.of(2026, 12, 8)

  private def showing(cinemas: models.Cinema*) = FilmSchedules.of(Movie("Film"), day,
    showings = Seq(day -> cinemas.map(c => CinemaShowtimes(c, Seq(Showtime(LocalDateTime.of(day, java.time.LocalTime.of(18, 0)), None, None, Nil))))))

  "listedVenues" should "list an unscraped venue only while a schedule shows a showtime there" in {
    val listed = MovieControllerService.listedVenues(city, Seq(showing(lit))).cinemas
    listed should contain (lit)
    listed should not contain dark
  }

  it should "keep a scraped venue no schedule shows" in {
    MovieControllerService.listedVenues(city, Nil).cinemas should contain (scraped)
  }

  it should "drop an unscraped venue left with no showtime in a schedule" in {
    val empty = FilmSchedules.of(Movie("Film"), day, showings = Seq(day -> Seq(CinemaShowtimes(dark, Nil))))
    MovieControllerService.listedVenues(city, Seq(empty)).cinemas should not contain dark
  }
}
