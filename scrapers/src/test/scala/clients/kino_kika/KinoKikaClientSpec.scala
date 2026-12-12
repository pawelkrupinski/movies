package clients.kino_kika

import clients.tools.ListedFilms.*
import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import models.KinoKika
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoKikaClient

import java.time.LocalDateTime

/** Replays the recorded `bilety.kinokika.pl/` page (07-06-2026 capture) through
 *  the client. The portal renders a week of screenings server-side in a single
 *  HTML response; rows carry the date as a CSS class and the time in a clock-icon
 *  span inside `div.date`. */
class KinoKikaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val http   = new FakeHttpFetch("kino-kika")
  private val client = new KinoKikaClient(http, KinoKika)
  // Every case only reads the parsed result, so the fixture is replayed once per suite.
  private lazy val fetched = client.fetch()

  "KinoKikaClient" should "return a non-empty film list" in {
    fetched should not be empty
  }

  it should "tag every film with KinoKika" in {
    fetched.map(_.cinema).toSet shouldBe Set(KinoKika)
  }

  it should "give every film at least one showtime" in {
    all(fetched.map(_.showtimes)) should not be empty
  }

  it should "pin a concrete screening: Drzewo Magii on 2026-06-07 at 12:00" in {
    val movies = fetched
    val drzewo = movies.titledLike("drzewo magii")
    drzewo.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 7, 12, 0))
    drzewo.showtimes.flatMap(_.bookingUrl).head should include("bilety.kinokika.pl")
  }

  it should "carry the listing's poster and synopsis" in {
    val drzewo = fetched.titledLike("drzewo magii")
    drzewo.posterUrl shouldBe Some("https://bilety.kinokika.pl/uploads/event//1779796146.jpg")
    drzewo.synopsis.value should startWith("„Drzewo magii” to spektakularna")
  }
}
