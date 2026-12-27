package services.identity.agreement

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.IdentityResolver.{CandidateEvidence, NodeEvidence}
import services.identity.measures.Film

/** The films a cluster's evidence reaches ([[ClusterCandidates.filmsOf]]) and the one a family's evidence leans to
 *  ([[FamilyIdentification.leaningFilm]]), over hand-built evidence. */
class CandidateLeaningSpec extends AnyFlatSpec with Matchers {
  private def candidate(id: Int, probability: Double, denied: Boolean = false) =
    CandidateEvidence(TmdbId(id), Film("film"), probability, None, denied, titleNamesIt = false, seasonProduction = false, houseProduction = false)
  private def node(candidates: CandidateEvidence*) = NodeEvidence(Nil, candidates)

  "A cluster's candidate films" should "be every undenied TMDB film, once, in id order, fallback ids left out" in {
    val nodes = Seq(node(candidate(30, 0.5), candidate(10, 0.2, denied = true), candidate(-5, 0.1)), node(candidate(30, 0.4), candidate(20, 0.3)))
    ClusterCandidates.filmsOf(nodes) shouldBe Seq(TmdbId(20), TmdbId(30))
  }

  "A family's lean" should "be the best undenied candidate when it leads the runner-up by the margin exactly" in {
    FamilyIdentification.leaningFilm(Seq(node(candidate(1, 0.5), candidate(2, 0.4)))) shouldBe Some(TmdbId(1))
  }

  it should "be none when the runner-up is closer than the margin" in {
    FamilyIdentification.leaningFilm(Seq(node(candidate(1, 0.5), candidate(2, 0.41)))) shouldBe None
  }

  it should "skip a denied best and lean to the best undenied" in {
    FamilyIdentification.leaningFilm(Seq(node(candidate(9, 0.9, denied = true), candidate(1, 0.5), candidate(2, 0.1)))) shouldBe Some(TmdbId(1))
  }

  it should "be the lone candidate when nothing runs up, and none with no candidate" in {
    FamilyIdentification.leaningFilm(Seq(node(candidate(1, 0.01)))) shouldBe Some(TmdbId(1))
    FamilyIdentification.leaningFilm(Seq(node(candidate(1, 0.5, denied = true)))) shouldBe None
  }

  it should "be none where the nodes lean to different films, the one film where they all agree" in {
    FamilyIdentification.leaningFilm(Seq(node(candidate(1, 0.9)), node(candidate(2, 0.9)))) shouldBe None
    FamilyIdentification.leaningFilm(Seq(node(candidate(1, 0.9)), node(candidate(1, 0.8)))) shouldBe Some(TmdbId(1))
  }
}
