package services.identity.agreement

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, NoFilmLookups}
import services.identity.vocabulary.VoterFamily
import ratchets.testsupport.ThePoint.thePoint

/** What a family's resolve holds of its keys ([[FamilyResolveKeys.Held]]): the keys it knows it reads together, held in one round. */
class FamilyResolveKeysSpec extends AnyFlatSpec with Matchers {
  "a family's resolve" should "read the keys it holds together in one round, not one round a key" in {
    val (first, second) = (FilmTable.listing(KinoMuza, "Klondike"), FilmTable.listing(KinoMuza, "Lalka"))
    val source          = FamilyResolveKeys.Source(new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty), NoFilmLookups)
    def attempts(together: Boolean): Int = {
      var run = 0
      FamilyResolveKeys.resolved(source) { held =>
        run += 1
        if together then held.hold(Seq(FamilyResolveKeys.HasPage(first), FamilyResolveKeys.HasPage(second)))
        (held.hasPage(first), held.hasPage(second))
      }
      run
    }
    thePoint {
      (attempts(together = true), attempts(together = false)) shouldBe ((2, 3))
    }
  }

  "a family's answer" should "be named by the question a receipt keeps it under" in {
    val family = VoterFamily.Imdb
    thePoint {
      Seq(FamilyKeys.Titled(family, "Lalka"), FamilyKeys.Directed(family, "Wajda"), FamilyKeys.Programme(family, "muza"), FamilyKeys.Record(family, "tt1")).map(_.question) shouldBe
        Seq("title|Lalka", "director|Wajda", "showing|muza", "record|tt1")
    }
  }
}
