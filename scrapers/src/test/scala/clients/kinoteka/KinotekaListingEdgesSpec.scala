package clients.kinoteka

import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinotekaClient
import services.movies.SingleCountryNormalizer.titleNormalizer

/** What a showtime anchor of the recorded Kinoteka day pages gives a film — its poster and its booking link — with one
 *  attribute of every anchor changed at a time. */
class KinotekaListingEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val recorded = new FakeHttpFetch("kinoteka")
  private val date     = new KinotekaClient(recorded, titles = titleNormalizer).planChunks().head

  private def films(edit: String => String) =
    new KinotekaClient(new ScriptedByUrlHttpFetch(url => if url.contains("?date=") then edit(recorded.get(url)) else recorded.get(url)),
      titles = titleNormalizer).fetchChunk(date)

  private def bookings(edit: String => String) = films(edit).flatMap(_.showtimes).map(_.bookingUrl)

  "KinotekaClient.fetchChunk" should "take a film's poster from its anchors' data-poster-link, and none when they state none" in {
    films(identity).flatMap(_.posterUrl) should not be empty
    all(films(identity).flatMap(_.posterUrl)) should startWith ("https://")
    films(_.replaceAll("""data-poster-link="[^"]*"""", """data-poster-link=""""")).flatMap(_.posterUrl) shouldBe empty
  }

  it should "book a showtime by its buy link before its href, and by the href when the buy link is blank or '#'" in {
    all(bookings(_.replaceAll("""(?s)(data-buy-link="[^"]*")(.*?)href="[^"]*"""", "$1$2href=\"https://other.example/x\"")).flatten) should
      startWith ("https://bilety.kinoteka.pl/")
    all(bookings(_.replaceAll("""data-buy-link="[^"]*"""", """data-buy-link=""""")).flatten) should startWith ("https://bilety.kinoteka.pl/")
    all(bookings(_.replaceAll("""data-buy-link="[^"]*"""", """data-buy-link="#"""")).flatten) should startWith ("https://bilety.kinoteka.pl/")
    bookings(_.replaceAll("""data-buy-link="[^"]*"""", """data-buy-link=""""")).flatten should not be empty
  }

  it should "give a showtime no booking when neither its buy link nor its href is an address" in {
    val unbookable = bookings(_.replaceAll("""data-buy-link="[^"]*"""", """data-buy-link="#"""").replaceAll("""(<a\s[^>]*data-hour[^>]*?)href="[^"]*"""", "$1href=\"#\""))
    unbookable should not be empty
    all(unbookable) shouldBe None
  }
}
