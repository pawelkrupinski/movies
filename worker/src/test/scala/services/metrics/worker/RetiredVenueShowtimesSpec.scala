package services.metrics.worker

import models.{CinemaShowing, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime

/** The count of upcoming showtimes on retired rows, over values, each judged on its venue's own now. */
class RetiredVenueShowtimesSpec extends AnyFlatSpec with Matchers {
  private val sep = CinemaShowing.Separator
  private def at(local: String) = Showtime(LocalDateTime.parse(local), None)

  "RetiredVenueShowtimes.upcoming" should "count a showtime ahead of its own venue's clock, not one behind it" in {
    val showtimes = Map(models.FilmId("f1") -> Map(s"east${sep}x" -> Seq(at("2026-12-08T21:30:00"), at("2026-12-07T10:00:00")),
                                    s"west${sep}x" -> Seq(at("2026-12-08T21:30:00"))))
    val venueNow  = Map("east" -> LocalDateTime.parse("2026-12-09T00:30:00"), "west" -> LocalDateTime.parse("2026-12-08T21:00:00"))
    RetiredVenueShowtimes.upcoming(Map(models.FilmId("f1") -> Set(s"east${sep}x", s"west${sep}x")), showtimes, venueNow) shouldBe 1
  }

  it should "count nothing for a row with no showtimes" in {
    RetiredVenueShowtimes.upcoming(Map(models.FilmId("f2") -> Set(s"east${sep}x")), Map.empty, _ => LocalDateTime.parse("2026-12-08T00:00:00")) shouldBe 0
  }
}
