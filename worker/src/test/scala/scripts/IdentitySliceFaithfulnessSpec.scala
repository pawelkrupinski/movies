package scripts

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity._
import services.identity.measures.DecisionTrace
import services.identity.vocabulary.{Answer, CandidateQuery, Question}
import services.lookupfill.{LiveAsks, StoredFirstLookups}
import services.tmdb.{InMemoryTmdbDocuments, QuestionMemory, QuestionPolicies}

/** identity-slice --faithfulness: why this code's model decides a captured listing otherwise — the questions it left
 *  unanswered, and whether the capture could have held them ([[IdentitySlice.modelMovedWhy]], [[IdentitySlice.Asking]]). */
class IdentitySliceFaithfulnessSpec extends AnyFlatSpec with Matchers {

  private val de = models.Country.all.find(_.code == "de").get
  private val noLive   = tools.FiledAnswers.of(de)
  private val withLive = tools.FiledAnswers(noLive.capture, "de.json.gz", Map("GET https://v3.sg.media-imdb.com/suggestion/w/when.json" -> "{}"))

  /** Answers one search, gaps every other question. */
  private val recording = new KnownSearchesLookups(Map(CandidateQuery.Title("Heat") -> Nil))

  "The questions a slice's decision asks" should "be noted when unanswered, as a trace renders them, and only then" in {
    val asking = new IdentitySlice.Asking(recording)
    asking.candidates(CandidateQuery.Title("Heat")) shouldBe Answer.Known(Nil)
    asking.candidates(CandidateQuery.Imdb("When Pigs Fly")) shouldBe Answer.Unknown
    asking.film(TmdbId(149933)) shouldBe Answer.Unknown
    asking.unanswered.toArray.toSeq.map(_.toString).sorted shouldBe
      Seq(DecisionTrace.renderQuery(CandidateQuery.Imdb("When Pigs Fly")), "tmdb 149933").sorted
  }

  "A slice's decisions" should "read a question their recording does not answer as the worker reads one given up on" in {
    // the recording is all the world a replay has: its first try is its last, as the worker's memory past its give-up count
    val pigs   = CandidateQuery.Imdb("When Pigs Fly")
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "de-DE")
    val at     = java.time.Instant.parse("2026-12-04T12:00:00Z")
    (1 to QuestionPolicies.giveUpFailures(Question.Candidate(pigs).kind)).foreach(_ => memory.failed(Seq(Question.Candidate(pigs)), at))
    val worker = new StoredFirstLookups(recording, _ => recording, java.time.Clock.fixed(at, java.time.ZoneOffset.UTC), LiveAsks.remembered(memory))
    val slice  = new IdentitySlice.Asking(recording, tools.RecordedCorpus.givenUp)
    slice.candidates(pigs) shouldBe Answer.Failed
    slice.candidates(pigs) shouldBe worker.candidates(pigs)
    slice.candidates(CandidateQuery.Title("Heat")) shouldBe Answer.Known(Nil)
    slice.unanswered.toArray.toSeq shouldBe Seq(DecisionTrace.renderQuery(pigs))
  }

  "A model that moved" should "be the CODE's move when every question was answered" in {
    IdentitySlice.modelMovedWhy(Nil, withLive) should startWith("[code]")
  }

  it should "be a NEW question when the capture keeps every live answer its model read and still lacks it" in {
    IdentitySlice.modelMovedWhy(Seq("""imdb "When Pigs Fly""""), withLive) should startWith("[a: new question]")
  }

  it should "say it cannot tell a new question from an unkept live answer when the capture keeps none" in {
    val why = IdentitySlice.modelMovedWhy(Seq("""imdb "When Pigs Fly"""", "tmdb 149933"), noLive)
    why should startWith("[a or b")
    why should include("""imdb "When Pigs Fly"; tmdb 149933""")
  }
}
