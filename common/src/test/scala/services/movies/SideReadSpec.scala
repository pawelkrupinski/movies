package services.movies

import models.FilmId

import models.{Showtime, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The pure verdict on the two side reads of [[MovieSideStitch.decode]]. */
class SideReadSpec extends AnyFlatSpec with Matchers {
  private val slots     = Map.empty[String, SourceData]
  private val showtimes = Map.empty[String, Seq[Showtime]]

  "a decode's side reads" should "make the row whole when both answered, with nothing to say" in {
    val read = MovieSideStitch.SideRead(Some(slots), Some(showtimes))
    read.both shouldBe Some((slots, showtimes))
    read.skipReason(FilmId("f")) shouldBe None
  }

  it should "skip a row whose slot read failed, naming the slots" in {
    val read = MovieSideStitch.SideRead(None, None)
    read.both shouldBe None
    read.skipReason(FilmId("f")).get should include("movie_slots read failed")
  }

  it should "skip a row whose screenings read failed, naming the screenings" in {
    val read = MovieSideStitch.SideRead(Some(slots), None)
    read.both shouldBe None
    read.skipReason(FilmId("f")).get should include("screenings read failed")
  }
}
