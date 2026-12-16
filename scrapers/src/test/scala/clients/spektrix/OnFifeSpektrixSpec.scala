package clients.spektrix

import java.time.{LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{SpektrixClient, SpektrixPlanId, SpektrixWire}

import scala.jdk.CollectionConverters.*

/**
 * The Adam Smith Theatre, Kirkcaldy, moved off the retired flicks.co.uk onto On Fife's Spektrix (`onfife`), replayed from REAL captures
 * (2026-12-06) of its events, instances, venues and the plans of the film performances, cut to the three events the box office files
 * under `attribute_Films` (Miracle on 34th Street and NT Live: Golden Boy at the Adam Smith, The Snowman at the Lochgelly Centre) and
 * three gigs; the plans are cut to their name and venue (their seat maps are 100 KB each). On Fife files no building on a performance:
 * the building is its plan's. NEVER hits the network.
 */
class OnFifeSpektrixSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today  = LocalDate.of(2026, 12, 6)
  private val client = "onfife"
  private val api    = s"${SpektrixClient.BaseUrl}/$client/api/v3"

  private def read(venue: String): (Seq[models.CinemaMovie], Seq[String]) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("spektrix") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new SpektrixClient(http, client, UkRoster("AdamSmithTheatreKirkcaldy"), today, Some(venue)).fetch(), log.asScala.toSeq)
  }

  private val (adamSmith, asked) = read("Adam Smith Theatre")

  "On Fife's Spektrix" should "keep the films of the building the performance's plan is in, not the other buildings' or the gigs" in {
    adamSmith.map(_.movie.title) should contain theSameElementsAs Seq("MIRACLE ON 34TH STREET (U)", "NATIONAL THEATRE LIVE: GOLDEN BOY (15)")
    read("Lochgelly Centre")._1.map(_.movie.title) shouldBe Seq("THE SNOWMAN - LIVE!")
  }

  it should "ask for the venues once and each film performance's plan once, never the client's 56 MB plan list" in {
    asked.filter(_.startsWith(s"$api/plans")).sorted shouldBe Seq(
      s"$api/plans/1639ARJMJSPVMSPJHSHMVJNKVTMGLTBMK", s"$api/plans/1643ADKPJLNGHKVLQRVVBMVMVQBNBNSVM", s"$api/plans/2012AQKBBHVVRMSKLTBNNBPRDLMHSKVHL")
    asked.count(_ == s"$api/venues") shouldBe 1
    asked.filter(_.contains("/instances")) should have size 1
  }

  it should "carry the facts the box office states: runtime, poster, synopsis, the certificate billed in the name and the event id" in {
    val miracle = adamSmith.find(_.movie.title.startsWith("MIRACLE")).value
    miracle.movie.runtimeMinutes shouldBe Some(114)
    miracle.ageRating.value shouldBe "U"
    miracle.posterUrl.value shouldBe "https://system.spektrix.com/onfife/files/5290caf8-4ca7-4595-b04c-3741210a3e9e.jpg"
    miracle.synopsis.value should startWith("Can you feel the Christmas spirit?")
    miracle.externalIds shouldBe Map("spektrix" -> "101201AKQDJBPLLQCKLJCTLCMQDHDTGBQ")
    miracle.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 9, 14, 0))
    val golden = adamSmith.find(_.movie.title.contains("GOLDEN BOY")).value
    golden.ageRating.value shouldBe "15"
    golden.movie.runtimeMinutes shouldBe Some(180)
    golden.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 22, 19, 0))
  }

  it should "not offer director, cast, year, genres, trailer or a booking link, which the box office does not state" in {
    adamSmith.foreach { film =>
      film.director shouldBe empty
      film.cast shouldBe empty
      film.movie.releaseYear shouldBe None
      film.movie.genres shouldBe empty
      film.trailerUrl shouldBe None
      film.showtimes.flatMap(_.bookingUrl) shouldBe empty
    }
  }

  "planIdsToPlace" should "name only the plans of film performances that carry no building attribute, and none for a client that names its buildings" in {
    val events    = Json.parse("""[{"id":"e1","name":"A (12A)","attribute_Film":true},{"id":"e2","name":"B","attribute_Gig":true}]""").as[Seq[SpektrixWire.Event]]
    val instances = Json.parse("""[{"event":{"id":"e1"},"planId":"p1"},{"event":{"id":"e1"},"planId":"p1"},{"event":{"id":"e2"},"planId":"p2"},
      {"event":{"id":"e1"},"planId":"p3","attribute_Venue":"Hall"}]""").as[Seq[SpektrixWire.Instance]]
    SpektrixClient.planIdsToPlace(events, instances, SpektrixClient.Programme.FilmsAmongOthers) shouldBe Seq(SpektrixPlanId("p1"))
  }
}
