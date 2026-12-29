package services.identity.agreement

import models.{KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, ForwardingIdentityLookups}
import services.identity.agreement.ClusterCandidates.CandidateFilms
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, VoterFamily}
import ratchets.testsupport.ThePoint.thePoint

/** A cluster's TMDB candidates ([[ClusterCandidates.read]]): read through TMDB's lookups, kept while its listings' digest and
 *  the answers it read stand, and kept only until something is filed when a search had no answer. */
class ClusterCandidatesReadSpec extends AnyFlatSpec with Matchers with LalkaPoster {
  private val listings = Seq(FilmTable.listing(KinoMuza, "Lalka"))

  /** TMDB's two "Lalka"s, answered unless `blind`. */
  private final class Searched(var blind: Boolean = false) extends ForwardingIdentityLookups(lalkas) {
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = if blind then Answer.Unknown else super.candidates(query)
  }

  private def stage(tmdb: Option[services.identity.IdentityLookups]) =
    PinnedStage(HeldFamilyAnswers.silentIn(VoterFamily.Imdb), lalkas, new InMemoryAgreementVerdicts, tmdb = tmdb)

  private def candidatesOf(stage: AgreementStage, version: Long) = {
    stage.pipeline.evidence.version = version
    stage.pipeline.evidence.answersAfresh()
    stage.pipeline.candidates.clusters
  }

  "A cluster's candidates" should "be none, read of no TMDB, where the stage reads none" in {
    candidatesOf(stage(None), 1L).read("c", 7L, listings) shouldBe CandidateFilms(7L, Nil, None, Map.empty)
  }

  it should "be the films TMDB's searches find, none of them read blind" in {
    val tmdb = new Searched
    val read = candidatesOf(stage(Some(tmdb)), 1L).read("c", 7L, listings)
    thePoint {
      (read.films, read.blindAt, read.digest) shouldBe ((Seq(TmdbId(1002), TmdbId(1001)).sorted, None, 7L))
      read.reads should not be empty
    }
  }

  it should "be kept while its listings' digest stands, read again at another" in {
    val tmdb     = new Searched
    val clusters = candidatesOf(stage(Some(tmdb)), 1L)
    val first    = clusters.read("c", 7L, listings)
    clusters.read("c", 7L, listings) should be theSameInstanceAs first
    thePoint {
      clusters.read("c", 8L, listings) should not be theSameInstanceAs (first)
    }
  }

  it should "be read blind while a search has no answer, kept only at the version it was read at" in {
    val tmdb     = new Searched(blind = true)
    val stage1   = stage(Some(tmdb))
    val clusters = candidatesOf(stage1, 1L)
    val blind    = clusters.read("c", 7L, listings)
    (blind.films, blind.blindAt) shouldBe ((Nil, Some(1L)))
    clusters.read("c", 7L, listings) should be theSameInstanceAs blind
    tmdb.blind = false
    candidatesOf(stage1, 2L).read("c", 7L, listings).films should not be empty
  }

  it should "note no filing index of its own: what it read is compared by value, never indexed" in {
    val tmdb     = new Searched
    val clusters = candidatesOf(stage(Some(tmdb)), 1L)
    val read     = clusters.read("c", 7L, listings)
    read.reads.keys.map(_.filing).filter(clusters.candidateFilms.reads) shouldBe empty
  }
}
