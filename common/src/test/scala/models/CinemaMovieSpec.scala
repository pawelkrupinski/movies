package models

import java.time.LocalDateTime

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

class CinemaMovieSpec extends AnyFlatSpec with Matchers {

  "upcomingShowtimes" should "count only the showtimes strictly after now" in {
    val now  = LocalDateTime.of(2026, 9, 26, 12, 0)
    val film = CinemaMovie(Movie("Film"), KinoApollo, showtimes = Seq(now.minusDays(1), now, now.plusMinutes(1), now.plusDays(2)).map(Showtime(_, None)))
    thePoint { film.upcomingShowtimes(now) shouldBe 2 }
  }
}
