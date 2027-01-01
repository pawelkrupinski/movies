package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime

/** A showtime is a four-field product whose URL may be held split or awaiting its row's prefix; it reads, compares and prints as one value. */
class ShowtimeProductSpec extends AnyFlatSpec with Matchers {

  private val start = LocalDateTime.of(2026, 6, 8, 18, 0)

  "A showtime" should "expose its four fields as a product, and nothing beyond them" in {
    val showtime = Showtime(start, Some("https://tickets.example/a"), Some("Sala 1"), List("2D"))
    showtime.productArity shouldBe 4
    showtime.productPrefix shouldBe "Showtime"
    (0 to 3).map(showtime.productElementName) shouldBe Seq("dateTime", "bookingUrl", "room", "format")
    (0 to 3).map(showtime.productElement(_)).toList shouldBe List[Any](start, Some("https://tickets.example/a"), Some("Sala 1"), List("2D"))
    an[IndexOutOfBoundsException] should be thrownBy showtime.productElement(4)
    an[IndexOutOfBoundsException] should be thrownBy showtime.productElementName(4)
    showtime.canEqual(showtime) shouldBe true
    showtime.canEqual("not a showtime") shouldBe false
    showtime.toString should include ("Sala 1")
  }

  it should "equal the same showtime whichever way its URL is held" in {
    val whole = Showtime(start, Some("https://tickets.example/a/1"))
    val splitOnePrefix = "https://tickets.example/a/"
    val split = whole.withUrlPrefix(splitOnePrefix)
    val splitAgain = Showtime(start, Some("https://tickets.example/a/1")).withUrlPrefix(splitOnePrefix)
    val splitOtherPrefix = whole.withUrlPrefix("https://tickets.example/")

    split shouldBe whole
    whole shouldBe split
    split shouldBe splitAgain
    split shouldBe splitOtherPrefix
    split.hashCode shouldBe whole.hashCode
    split should not be Showtime(start, Some("https://tickets.example/a/2")).withUrlPrefix(splitOnePrefix)
    split should not be Showtime(start, None)
    split should not be ("https://tickets.example/a/1")
  }

  it should "equal a showtime awaiting its row's prefix only to one awaiting the same remainder" in {
    val awaiting = Showtime.stored(start, None, "1", None, Nil)
    awaiting.awaitsRowPrefix shouldBe true
    awaiting shouldBe Showtime.stored(start, None, "1", None, Nil)
    awaiting should not be Showtime.stored(start, None, "2", None, Nil)
    awaiting should not be Showtime(start, Some("1"))
    Showtime(start, Some("1")) should not be awaiting
  }

  it should "complete a remainder with its row's prefix, or hold no URL when the row stored none" in {
    val awaiting = Showtime.stored(start, None, "1", None, Nil)
    awaiting.withRowPrefix(Some("https://t.example/")).bookingUrl shouldBe Some("https://t.example/1")
    awaiting.withRowPrefix(None).bookingUrl shouldBe None
    awaiting.bookingUrl shouldBe None
  }
}
