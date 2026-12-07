package clients.wixcinema

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.WixEventsCinemaClient
import services.cinemas.uk.WixEventsCinemaParser.Programme

import scala.jdk.CollectionConverters.*

/**
 * Replays the REAL events list of the New Vic, Tisbury's Wix site (https://www.newvictisbury.com/events, 2026-12-06): its six events,
 * films beside a jazz trio and a membership fee, each without its registration and calendar settings. NEVER hits the network.
 */
class NewVicTisburyClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.newvictisbury.com"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("wixcinema") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] =
    new WixEventsCinemaClient(http, origin, UkRoster("TheNewVicTisburyVillageHall"), () => Instant.parse("2026-12-06T10:00:00Z"), Programme.Mixed).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The New Vic, Tisbury" should "read the whole programme off the events page, one request" in {
    asked.asScala.toSeq shouldBe Seq(s"$origin/events")
  }

  it should "keep the events that say they are films and leave out the jazz trio and the membership fee" in {
    films.map(_.movie.title) should contain theSameElementsAs Seq("RBO - Nutcracker", "The Seed of the Sacred Fig", "NTLive- Hayfever")
  }

  it should "read the title up to the day the hall typed into it, keeping the raw title" in {
    film("The Seed of the Sacred Fig").movie.rawTitle.value shouldBe "The Seed of the Sacred Fig Magic Lantern Film Club Sunday December 13th 7pm (13)"
    film("RBO - Nutcracker").movie.rawTitle.value shouldBe "RBO - Nutcracker Sunday 13th December 2.00pm"
    film("NTLive- Hayfever").ageRating shouldBe Some("15")
  }

  it should "list each screening in the venue's time, sold on the event's own page" in {
    film("The Seed of the Sacred Fig").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 13, 19, 0))
    film("NTLive- Hayfever").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 16, 19, 30))
    film("NTLive- Hayfever").showtimes.map(_.bookingUrl) shouldBe Seq(Some(s"$origin/events-1/ntlive-hayfever-15-saturday-16th-january-7-30-pm"))
    film("NTLive- Hayfever").filmUrl shouldBe Some(s"$origin/events-1/ntlive-hayfever-15-saturday-16th-january-7-30-pm")
  }

  it should "read the running time from hours and minutes, or from a Runtime line, and keep the synopsis without it" in {
    film("RBO - Nutcracker").movie.runtimeMinutes shouldBe Some(140)
    film("NTLive- Hayfever").movie.runtimeMinutes shouldBe Some(160)
    film("The Seed of the Sacred Fig").movie.runtimeMinutes shouldBe Some(165)
    film("The Seed of the Sacred Fig").synopsis.value shouldBe "An investigating judge struggles with paranoia amid political unrest in Tehran caused by the death of a young woman."
    film("The Seed of the Sacred Fig").posterUrl.value should startWith ("https://static.wixstatic.com/media/")
  }
}
