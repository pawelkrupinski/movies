package services.movies

import ch.qos.logback.classic.Level
import models.FilmId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.LogCapture

/** The batch lines of the removal audit: what was removed, why, and a bounded sample of which. */
class RemovalAuditSpec extends AnyFlatSpec with Matchers {

  private def lines(body: => Unit): Seq[String] =
    LogCapture.thisThread(RemovalAudit.LoggerName, Some(Level.INFO))(body).map(_.getFormattedMessage)

  "filmsRemoved" should "name the reason and every id of a small batch, and nothing for an empty one" in {
    lines(RemovalAudit.filmsRemoved("sweep", Seq("a", "b"), "orphan")) shouldBe Seq("[sweep] 2 film(s) removed: reason=orphan ids=[a, b]")
    lines(RemovalAudit.filmsRemoved("sweep", Nil, "orphan")) shouldBe empty
  }

  it should "cut a long batch to twenty ids and say how many more there were" in {
    val ids = (1 to 23).map(_.toString)
    lines(RemovalAudit.filmsRemoved("sweep", ids, "orphan")) shouldBe
      Seq(s"[sweep] 23 film(s) removed: reason=orphan ids=[${ids.take(20).mkString(", ")}, (+3 more)]")
  }

  "twinlessScreeningsRemoved" should "say under how many films the rows went, and nothing when no film lost any" in {
    lines(RemovalAudit.twinlessScreeningsRemoved("cleanup", 5L, Seq(FilmId("a|2020")))) shouldBe
      Seq("[cleanup] 5 screenings row(s) removed whose movie_slots twin is gone, under 1 film id(s): reason=twinless ids=[a|2020]")
    lines(RemovalAudit.twinlessScreeningsRemoved("cleanup", 0L, Nil)) shouldBe empty
  }

  "strandedSideRowsRemoved" should "count both collections' rows under the films with no movies document" in {
    lines(RemovalAudit.strandedSideRowsRemoved("cleanup", 3L, 4L, Seq(FilmId("a|2020"), FilmId("b|2021")))) shouldBe
      Seq("[cleanup] 3 screenings row(s) + 4 slot row(s) removed under 2 film id(s) with no movies document: reason=stranded ids=[a|2020, b|2021]")
    lines(RemovalAudit.strandedSideRowsRemoved("cleanup", 0L, 0L, Nil)) shouldBe empty
  }

  "retiredVenueRowsRemoved" should "name every venue with its row count, in venue order" in {
    lines(RemovalAudit.retiredVenueRowsRemoved("retire", 7L, 8L, Map("Zeta" -> 1L, "Alfa" -> 2L))) shouldBe
      Seq("[retire] 7 screenings row(s) + 8 slot row(s) removed under 2 venue(s) no longer on the roster: reason=retired-venue venues=[Alfa=2, Zeta=1]")
    lines(RemovalAudit.retiredVenueRowsRemoved("retire", 0L, 0L, Map.empty)) shouldBe empty
  }
}
