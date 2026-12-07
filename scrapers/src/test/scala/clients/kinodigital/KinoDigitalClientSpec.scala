package clients.kinodigital

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.KinoDigitalClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of Kino Digital's API (2026-12-04: `/api/kino/rye|hawkhurst/films` cut to the films the
 * sessions name (Rye had 1,080 in all), `/sessions` whole, and `/api/cms/config` cut to its `veeziSiteTokens` entry: the
 * rest holds the site's other keys). NEVER hits the network.
 */
class KinoDigitalClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at = Instant.parse("2026-12-04T10:00:00Z")

  private def read(town: String, cinema: String): (Seq[CinemaMovie], Seq[String]) = {
    val asked = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("kino-digital") {
      override def get(url: String): String = { asked.add(url); super.get(url) }
    }
    (new KinoDigitalClient(http, s"https://www.kinodigital.co.uk/$town", UkRoster(cinema), () => at).fetch(), asked.asScala.toSeq)
  }

  private val (rye, ryeAsked)   = read("rye", "KinoRye")
  private val (hawkhurst, _)    = read("hawkhurst", "KinoHawkhurst")

  private def days(films: Seq[CinemaMovie]): Seq[LocalDate] = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted

  "a Kino Digital venue" should "be three requests whatever the horizon: its films, its sessions and the CMS config for the checkout token" in {
    ryeAsked.map(_.stripPrefix("https://www.kinodigital.co.uk/api/")) shouldBe Seq("kino/rye/films", "kino/rye/sessions", "cms/config")
  }

  it should "cover every day of the published programme, to the last open session" in {
    days(rye).head shouldBe LocalDate.of(2026, 12, 4)
    days(rye).last shouldBe LocalDate.of(2027, 1, 14)    // NT Live: Hay Fever; the sessions after it are still 'Planned', off sale
    days(hawkhurst).last shouldBe LocalDate.of(2027, 1, 14)
    rye.flatMap(_.showtimes) should have size 122
    hawkhurst.flatMap(_.showtimes) should have size 57
  }

  it should "leave out what the site's own page leaves out: planned sessions, private hires and sessions not sold online" in {
    rye.map(_.movie.title) should not contain "Private Event"
    rye.map(_.movie.title) should not contain "Kino Member Screening"
    rye.flatMap(_.showtimes).map(_.dateTime) should not contain LocalDateTime.of(2026, 12, 26, 13, 40)   // a 'Planned' Dune
  }

  it should "link each screening to its Veezi checkout with the venue's site token" in {
    val dune = rye.find(_.movie.title == "Dune: Part Three").value
    dune.showtimes.map(_.bookingUrl.value).foreach(_ should (startWith ("https://ticketing.eu.veezi.com/purchase/") and endWith ("?siteToken=nrn0dm26e79wsmj1rj9yaesk6g")))
    hawkhurst.flatMap(_.showtimes).map(_.bookingUrl.value).foreach(_ should endWith ("?siteToken=gzmjf0nvv2sgpkk17tzpzc3kmm"))
    val bookings = rye.flatMap(_.showtimes).map(_.bookingUrl.value)
    bookings.distinct.size shouldBe bookings.size
  }

  it should "carry the film's runtime, certificate, genre, people, synopsis, poster and trailer, and the opening date only as the year's upper bound" in {
    val ebenezer = rye.find(_.movie.title == "Ebenezer").value
    ebenezer.movie.runtimeMinutes shouldBe Some(116)
    ebenezer.movie.releaseYear shouldBe None
    ebenezer.movie.releaseYearUpperBound shouldBe Some(2026)   // OpeningDate: the booking date, never the film's year
    ebenezer.movie.genres shouldBe Seq("Fantasy")
    ebenezer.ageRating shouldBe Some("12A")
    ebenezer.cast should contain ("Arthur Conti")
    ebenezer.synopsis.value should startWith ("Johnny Depp is Ebenezer Scrooge")
    ebenezer.posterUrl.value should startWith ("https://cdn.eu.veezi.com/")
    ebenezer.trailerUrl.value should startWith ("https://www.youtube.com/")
  }

  it should "carry each session's screen and an audio language other than English" in {
    rye.flatMap(_.showtimes).flatMap(_.room).toSet shouldBe Set("Screen 2", "Screen 3", "Screen 4")
    (rye ++ hawkhurst).flatMap(_.showtimes).flatMap(_.format).toSet should contain ("Finnish")
  }

  it should "fail the scrape on a config without the site's token" in {
    val bare = new FakeHttpFetch("kino-digital") {
      override def get(url: String): String = if (url.endsWith("/cms/config")) """{"resources":[]}""" else super.get(url)
    }
    an[IllegalArgumentException] should be thrownBy new KinoDigitalClient(bare, "https://www.kinodigital.co.uk/rye", UkRoster("KinoRye"), () => at).fetch()
  }
}
