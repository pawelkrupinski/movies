package services.sharecards

import java.time.Instant

import scala.concurrent.duration.*

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.tasks.DueWindow

/** Which city cards a reaper tick asks for and how covered the catalog is, from the cards' mtimes alone. */
class CityCardPicksSpec extends AnyFlatSpec with Matchers {
  private val now                  = Instant.parse("2026-12-01T10:00:00Z")
  private val Seq(c1, c2, c3, c4) = Country.Poland.cities.take(4).map(CardPlace.of)
  private val everyoneDue          = new DueWindow(1.day)

  "Coverage" should "be the share of cards written within the stale window" in {
    val fresh = Some(now.minusSeconds(60))
    val stale = Some(now.minusMillis(CityCardService.Period.toMillis * 2 + 1))
    CityCardService.coverage(Seq(c1 -> fresh, c2 -> stale, c3 -> None, c4 -> fresh), now) shouldBe Some(0.5)
  }

  it should "hold the home card, redrawn every two weeks, current for two of its own periods" in {
    val home = CardPlace.home(Country.Poland)
    def at(days: Long) = CityCardService.coverage(Seq(home -> Some(now.minusSeconds(days * 24 * 3600))), now)
    (at(20), at(29)) shouldBe (Some(1.0), Some(0.0))
  }

  it should "be unreported without cities" in {
    CityCardService.coverage(Nil, now) shouldBe None
  }

  "A tick's cities" should "put the ones with no card first, then the due ones, up to the cap" in {
    val written = Seq[(CardPlace, Option[Instant])](c1 -> Some(now.minusSeconds(3600 * 24 * 30)), c2 -> None, c3 -> Some(now.minusSeconds(3600 * 24 * 30)), c4 -> None)
    CityCardService.chosen(written, everyoneDue, now, cap = 3) shouldBe Seq(c2, c4, c1)
  }

  it should "leave out a city whose card is not due" in {
    val schedule = new DueWindow(7.days)
    CityCardService.chosen(Seq(c1 -> Some(now.minusSeconds(60))), schedule, now, cap = 10) shouldBe Nil
  }
}
