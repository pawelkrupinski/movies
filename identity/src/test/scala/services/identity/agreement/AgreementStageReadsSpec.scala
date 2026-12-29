package services.identity.agreement

import models.{Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.{FilmTable, ModelResolution}
import services.identity.agreement.HeldFamilyAnswers.silent
import services.identity.measures.ResolverDecision
import services.identity.measures.ResolverDecision.Basis
import services.identity.vocabulary.{CandidateQuery, Dependency, Memo, Question, VoterFamily}

/** What the stage says of the filings it keeps verdicts on, the clusters it served and what an apply found drifted. */
class AgreementStageReadsSpec extends AnyFlatSpec with Matchers with LalkaPoster {
  private val listing   = FilmTable.listing(Multikino, "Lalka")
  private val listingOf = Map(listing.key -> listing).get
  private val decision  = ResolverDecision(Seq(listing.key), None, 0.1, Basis.BelowThreshold, Seq("no match"))()

  "the stage" should "say a filing is read when a kept verdict read it, and when no kept verdict nor apply read it, say not" in {
    val query    = CandidateQuery.Title("Lalka")
    val stage    = PinnedStage(silent, lalkas, new InMemoryAgreementVerdicts)
    val searched = Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(query))
    stage.pipeline.verdicts.file(StoredVerdict("k", 1L, Map(searched -> 7L), None))
    val other = Dependency.searchId(CandidateQuery.Title("Another"))
    (stage.reads(Dependency.searchId(query)), stage.pipeline.reads(Dependency.searchId(query)), stage.reads(other), stage.pipeline.reads(other)) shouldBe ((true, true, false, false))
  }

  it should "hold a served cluster unsettled while a family's answer is open, settled once none is, and no decision it never served" in {
    def served(families: Map[VoterFamily, FamilyAnswers]) = {
      val stage    = PinnedStage(families, lalkas, new InMemoryAgreementVerdicts, tmdb = Some(lalkas))
      val resolved = stage.apply(ModelResolution.of(decision), listingOf, version = 1)
      stage -> resolved.decisions.head
    }
    val (waiting, waited) = served(Map(VoterFamily.Imdb -> new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty, unanswered = true)))
    val (settled, taken)  = served(silent)
    val stranger = ResolverDecision(Seq(listing.key), Some(TmdbId(1001)), 0.9, Basis.OwnMatch, Seq("own match"))()
    (waiting.unsettledSinceBoot(waited), settled.unsettledSinceBoot(taken), waiting.unsettledSinceBoot(stranger)) shouldBe ((true, false, false))
  }

  "an apply's drifted verdicts" should "count one per verdict, however many of its reads moved" in {
    val dependency = Dependency.Year
    val moved      = Seq(Memo.Moved("a", dependency, 1L, None), Memo.Moved("a", dependency, 2L, None), Memo.Moved("b", dependency, 1L, Some(2L)))
    AgreementStage.Applied(0, 0, 0, 0, 0, Map.empty, 0, 0, 0.0, driftedReads = moved).drifted shouldBe 2
  }
}
