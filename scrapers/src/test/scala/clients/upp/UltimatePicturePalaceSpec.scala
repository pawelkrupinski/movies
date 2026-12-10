package clients.upp

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.UltimatePicturePalaceClient

import scala.jdk.CollectionConverters.*

/**
 * The Ultimate Picture Palace, Oxford, moved off the retired flicks.co.uk onto its own site, replayed from REAL captures (2026-12-06):
 * the what's-on page's "By date" tab (every day the cinema has on sale, 36 of them; cut to five) and the show page of each film of
 * those days, which gives the whole title, the credits line and the synopsis. NEVER hits the network.
 */
class UltimatePicturePalaceSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T09:00:00Z")
  private val base = "https://uppcinema.com"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("upp-oxford") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new UltimatePicturePalaceClient(http, base, UkRoster("UltimatePicturePalaceOxford"), () => at).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "the UPP's what's-on page" should "be one request for every day and one page for each film, never one for a day" in {
    asked.head shouldBe s"$base/whats-on/"
    asked.tail.toSet shouldBe Set("carol", "you-can-see-everything", "wild-horse-nine", "cinema-under-the-stairs-secret-santa", "the-holiday", "buddy", "your-mother-your-mother-your-mother",
      "fjord", "100-sunset").map(slug => s"$base/show/$slug/")
    asked should have size 10
  }

  it should "give each film once under the whole title its page states, the list's being cut short" in {
    byTitle.keySet shouldBe Set("Carol", "You Can See Everything", "Wild Horse Nine", "Cinema Under the Stairs: Secret Santa", "Together We Make presents: The Holiday (Craft-along screening)", "Buddy",
      "Your Mother Your Mother Your Mother", "Fjord", "100 Sunset")
  }

  it should "give every screening of a day with its booking page, to the last day the tab lists" in {
    byTitle("You Can See Everything").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 6, 16, 15), LocalDateTime.of(2026, 12, 11, 13, 45))
    byTitle("Your Mother Your Mother Your Mother").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 11, 17, 30), LocalDateTime.of(2026, 12, 15, 20, 30))
    byTitle("Carol").showtimes.map(_.bookingUrl.value) shouldBe Seq(
      "https://uppoxford.savoysystems.co.uk/UPPOxford.dll/TSelectItems.waSelectItemsPrompt.TcsWebMenuItem_0.TcsWebTab_0.TcsPerformance_3855034.TcsSection_1564963")
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe java.time.LocalDate.of(2026, 12, 15)
  }

  it should "mark a screening with subtitles for the hard of hearing" in {
    byTitle("You Can See Everything").showtimes.map(_.format) shouldBe Seq(Nil, List("Subtitled"))
    byTitle("Wild Horse Nine").showtimes.map(_.format) shouldBe Seq(Nil, List("Subtitled"))
    byTitle("Your Mother Your Mother Your Mother").showtimes.map(_.format) shouldBe Seq(Nil, List("Subtitled"))
    byTitle("Fjord").showtimes.flatMap(_.format) shouldBe empty
  }

  it should "carry the certificate of the list, a film with none yet as none" in {
    byTitle("Carol").ageRating.value shouldBe "15"
    byTitle("Together We Make presents: The Holiday (Craft-along screening)").ageRating.value shouldBe "12A"
    byTitle("100 Sunset").ageRating.value shouldBe "12A"
  }

  it should "read from the page's credits line the director, countries, year, running time and cast" in {
    val carol = byTitle("Carol")
    carol.director shouldBe Seq("Todd Haynes")
    carol.movie.countries shouldBe Seq("USA")
    carol.movie.releaseYear shouldBe Some(2015)
    carol.movie.runtimeMinutes shouldBe Some(119)
    carol.cast shouldBe Seq("Cate Blanchett", "Rooney Mara", "Sarah Paulson", "Kyle Chandler", "Jake Lacy")
    byTitle("Wild Horse Nine").movie.countries shouldBe Seq("UK", "USA")
    byTitle("Fjord").director shouldBe Seq("Cristian Mungiu")
    byTitle("Fjord").movie.runtimeMinutes shouldBe Some(146)
    byTitle("You Can See Everything").director shouldBe Seq("Nathan Fielder", "Lance Oppenheim")
    byTitle("You Can See Everything").cast shouldBe empty
  }

  it should "read the whole synopsis, the trailer, the poster and the page" in {
    val carol = byTitle("Carol")
    carol.synopsis.value should startWith("New York, 1950s. Therese, a young shop assistant")
    carol.synopsis.value should endWith("two women who refuse to live by the rules of mid-century America.")
    carol.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=EH3zcuRQXNo"
    carol.filmUrl.value shouldBe s"$base/show/carol/"
    carol.posterUrl.value should startWith("https://uppcinema.com/wp-content/uploads/")
    byTitle("Fjord").synopsis.value should not include "Telegraph"
  }

  it should "offer nothing but the title, the screenings and the synopsis for a surprise screening whose page has no credits line" in {
    val surprise = byTitle("Cinema Under the Stairs: Secret Santa")
    surprise.director shouldBe empty
    surprise.movie.runtimeMinutes shouldBe None
    surprise.movie.releaseYear shouldBe None
    surprise.trailerUrl shouldBe None
    surprise.ageRating.value shouldBe "18"
    surprise.synopsis.value should startWith("Ho Ho Ho! CUTS Secret Santa is back!")
  }
}
