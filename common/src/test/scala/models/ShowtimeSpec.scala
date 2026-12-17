package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime
import tools.ThePoint.thePoint

/**
 * Locks the grace-window rule both the web's `toSchedules` list filter and the
 * worker's `kinowo_worker_movies_served` gauge count by, so the two can't drift on
 * the "just-started screening still counts" edge — and that a showtime behaves as the
 * same value whether its booking URL is held whole, as built, or split at a prefix its
 * row shares (`withUrlPrefix`).
 */
class ShowtimeSpec extends AnyFlatSpec with Matchers {

  private val now = LocalDateTime.of(2026, 6, 8, 18, 0)
  private def at(t: LocalDateTime) = Showtime(t, bookingUrl = None)

  "isUpcoming" should "include a showtime in the future" in {
    thePoint {
      at(now.plusHours(1)).isUpcoming(now) shouldBe true
    }
  }

  it should "include a showtime that started within the 30-minute grace" in {
    thePoint {
      at(now.minusMinutes(29)).isUpcoming(now) shouldBe true
    }
  }

  it should "exclude a showtime past the grace window" in {
    thePoint {
      at(now.minusMinutes(31)).isUpcoming(now) shouldBe false
    }
  }

  it should "exclude a showtime exactly at the grace boundary (strictly after)" in {
    // dateTime.isAfter(now - 30min): the boundary itself is not after, so it drops.
    thePoint {
      at(now.minus(Showtime.Grace)).isUpcoming(now) shouldBe false
    }
  }

  private val start = LocalDateTime.of(2026, 6, 10, 18, 30)
  private val url   = "https://kino.example/buy?show=101"
  private val whole = Showtime(start, Some(url), Some("Sala 1"), List("2D"))
  private val split = whole.withUrlPrefix(new String("https://kino.example/"))

  "a showtime split at a prefix" should "spell the same URL, and equal and hash as the whole one" in {
    thePoint {
      split.urlSplitPrefix shouldBe Some("https://kino.example/")
      split.bookingUrl shouldBe Some(url)
      split shouldBe whole
      whole shouldBe split
      split.hashCode shouldBe whole.hashCode
      split.toString shouldBe whole.toString
      split.toString shouldBe s"Showtime($start,Some($url),Some(Sala 1),List(2D))"
    }
  }

  it should "differ from a showtime with another URL however each is held" in {
    thePoint {
      split should not be Showtime(start, Some(url + "1"), Some("Sala 1"), List("2D"))
      split should not be whole.copy(bookingUrl = None)
      split should not be Showtime(start, Some("https://kino.example/buy?show=102"), Some("Sala 1"), List("2D")).withUrlPrefix("https://kino.example/")
    }
  }

  it should "keep its split through a copy of another field, and drop it for a new URL" in {
    thePoint {
      split.copy(room = None).urlSplitPrefix shouldBe Some("https://kino.example/")
      split.copy(room = None).bookingUrl shouldBe Some(url)
      split.copy(bookingUrl = Some("https://other.example/")).urlSplitPrefix shouldBe None
    }
  }

  it should "round-trip and hash a URL outside ASCII" in {
    val accented = Showtime(start, Some("https://kino.example/bilety/łódź?s=1"))
    val held     = accented.withUrlPrefix("https://kino.example/")
    thePoint {
      held.bookingUrl shouldBe accented.bookingUrl
      held.hashCode shouldBe accented.hashCode
    }
  }

  "a URL that does not start with the prefix" should "stay whole" in {
    thePoint {
      whole.withUrlPrefix("https://elsewhere.example/").urlSplitPrefix shouldBe None
      Showtime(start, None).withUrlPrefix("https://kino.example/").bookingUrl shouldBe None
    }
  }

  "the prefix a group's URLs share" should "be empty for fewer than two URLs" in {
    thePoint {
      Showtime.commonUrlPrefix(Seq(whole, Showtime(start, None))) shouldBe ""
      Showtime.commonUrlPrefix(Seq(whole, split, Showtime(start, Some("https://kino.example/buy?show=2")))) shouldBe "https://kino.example/buy?show="
      Showtime.commonUrlPrefix(Nil) shouldBe ""
      Showtime.commonUrlPrefix(Seq(Showtime(start, None), Showtime(start, None))) shouldBe ""
    }
  }

  it should "be the whole URL when every URL is the same, and stop at the shortest one" in {
    val same = Showtime(start, Some("https://kino.example/buy"))
    thePoint {
      Showtime.commonUrlPrefix(Seq(same, Showtime(start, None), same)) shouldBe "https://kino.example/buy"
      Showtime.commonUrlPrefix(Seq(Showtime(start, Some("https://kino.example/buy/12")), same, Showtime(start, Some("https://kino.example/buy/13")))) shouldBe "https://kino.example/buy"
      Showtime.commonUrlPrefix(Seq(same, Showtime(start, Some("ftp://elsewhere")))) shouldBe ""
    }
  }

  it should "never end between the two halves of a surrogate pair" in {
    val urls = Seq("https://kino.example/\uD83D\uDE00a", "https://kino.example/\uD83D\uDE01b").map(u => Showtime(start, Some(u)))
    thePoint {
      Showtime.commonUrlPrefix(urls) shouldBe "https://kino.example/"
      urls.map(_.withUrlPrefix(Showtime.commonUrlPrefix(urls))).flatMap(_.bookingUrl) shouldBe urls.flatMap(_.bookingUrl)
    }
  }

  "a showtime of parts" should "need both the day and the time, and keep the booking link" in {
    val day  = java.time.LocalDate.of(2026, 12, 5)
    val time = java.time.LocalTime.of(19, 30)
    thePoint {
      Showtime.at(Some(day), Some(time), Some("https://kino.example/b")) shouldBe Some(Showtime(day.atTime(time), Some("https://kino.example/b")))
      Showtime.at(Some(day), Some(time), None) shouldBe Some(Showtime(day.atTime(time), None))
      Showtime.at(None, Some(time), None) shouldBe None
      Showtime.at(Some(day), None, None) shouldBe None
    }
  }
}
