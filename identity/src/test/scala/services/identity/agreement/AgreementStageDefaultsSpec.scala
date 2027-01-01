package services.identity.agreement

import models.{ImdbId, KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, ModelResolution, NoFilmLookups}
import services.identity.measures.ResolverDecision
import services.identity.vocabulary.{CatalogueId, CatalogueQuestion, PosterQuestion, Question, VoterFamily}

/** The stage as its pipeline alone makes it (every other role left to its default), and the counts an apply reports of what it
 *  left wanted. */
class AgreementStageDefaultsSpec extends AnyFlatSpec with Matchers {
  private val listing = FilmTable.listing(KinoMuza, "Some Unknown Title")
  private val unmatched = ResolverDecision(Seq(listing.key), None, 0.2, ResolverDecision.Basis.BelowThreshold, Nil)()
  private val families = HeldFamilyAnswers.silentIn(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes)

  private def defaulted: AgreementStage = {
    val pipeline = PinnedStage(families, NoFilmLookups, new InMemoryAgreementVerdicts, tmdb = Some(NoFilmLookups)).pipeline
    new AgreementStage(pipeline, ask = _ => (), clusterKeys = new ClusterKeys(new InMemoryAgreementKeys))
  }

  "a stage left to its defaults" should "ask nothing, give up on every attempt, and settle a cluster whose every question it gave up on" in {
    val stage    = defaulted
    val model    = ModelResolution.of(unmatched)
    stage.unsettledSinceBoot(unmatched) shouldBe false // no apply served it: no wait
    val served   = stage.apply(model, Map(listing.key -> listing).get, version = 1).decisions.head
    stage.givenUp(Question.FilmRecord(TmdbId(1))) shouldBe true
    stage.pressed() shouldBe false
    stage.attemptsMarked shouldBe None
    stage.unsettledSinceBoot(served) shouldBe false // every question given up on: the take stands settled
  }

  "an apply's report" should "count the finds, posters, catalogue ids and undated records it left wanted, by kind" in {
    val wanted = Set[Question](Question.Find(ImdbId("tt1")), Question.Find(ImdbId("tt2")), Question.Poster(PosterQuestion.Venue("https://x/p.jpg")),
      Question.Catalogue(CatalogueQuestion.Id(CatalogueId("filmweb", "1"))), Question.Record(TmdbId(5)), Question.Family(VoterFamily.Imdb, "title|x"))
    val applied = AgreementStage.Applied.of(Seq(unmatched), wanted, waiting = 3, held = () => Iterator.empty, decidedUnder = "r", pass = new AgreementPass(1L, 0), seconds = 0.5)
    (applied.finds, applied.posters, applied.catalogue, applied.undated, applied.open, applied.waiting) shouldBe
      (2, 1, 1, 1, Map(VoterFamily.Imdb -> 1), 3)
  }
}
