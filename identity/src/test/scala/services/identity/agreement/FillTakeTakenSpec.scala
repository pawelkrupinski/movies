package services.identity.agreement

import models.{ImdbId, KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.measures.ResolverDecision
import tools.ThePoint.thePoint

/** [[FillTake.taken]]: the decision a fill takes, from TMDB's film or the fill's IMDb id. */
class FillTakeTakenSpec extends AnyFlatSpec with Matchers {
  private val decision = ResolverDecision(Seq(FilmTable.listing(KinoMuza, "Klondike").key), None, 0.5, ResolverDecision.Basis.OwnMatch, Nil)()

  "A fill whose find named a TMDB film" should "take that film, filled by its rule" in {
    val taken = FillTake.taken(decision, StoredFill("r1", Some(TmdbId(7)), Some(ImdbId("tt1")), "line"), Some(TmdbId(9))).get
    thePoint {
      (taken.film, taken.basis, taken.fallback) shouldBe ((Some(9), ResolverDecision.Basis.Filled, None))
      taken.trace.stage shouldBe Some("fill:r1")
    }
  }

  "A fill whose find named no film" should "stand on its IMDb id as a fallback, and take nothing without one" in {
    val taken = FillTake.taken(decision, StoredFill("r1", None, Some(ImdbId("tt1")), "line"), None).get
    thePoint {
      (taken.film, taken.fallback.map(_.id)) shouldBe ((None, Some("tt1")))
      FillTake.taken(decision, StoredFill("r1", None, None, "line"), None) shouldBe None
    }
  }
}
