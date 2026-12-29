package services.identity.agreement

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.vocabulary.{CandidateQuery, Dependency, ObservationReads, Question}

/** What the verdict index answers of the verdicts it keeps: the filings they read, the version they were checked at. */
class VerdictIndexSpec extends AnyFlatSpec with Matchers {
  private val klondike = CandidateQuery.Title("Klondike")
  private def searched(query: CandidateQuery): Dependency = Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(query))

  private def indexOf(verdicts: StoredVerdict*)(outer: AnswerChanges = AnswerChanges.Unknown): VerdictIndex = {
    val held = new InMemoryAgreementVerdicts
    held.replace(Set.empty, verdicts)
    val index = new VerdictIndex(new AgreementSources.VerdictSource { val stored = held; val changes = outer })
    index.load()
    index
  }

  "the verdict index" should "say which filings a kept verdict reads, and none it does not" in {
    val index = indexOf(StoredVerdict("k", 42L, Map(searched(klondike) -> 7L), None))()
    (index.reads(Dependency.searchId(klondike)), index.reads(Dependency.searchId(CandidateQuery.Title("Other")))) shouldBe ((true, false))
  }

  it should "say a verdict was checked at the version it was checked at, and at no other" in {
    val index = indexOf(StoredVerdict("k", 42L, Map.empty, None))()
    index.check("k", 42L, 5L)
    (index.checkedAt("k", 5L), index.checkedAt("k", 6L), index.checkedAt("other", 5L)) shouldBe ((true, false, false))
  }

  it should "forget a verdict's check when it is unchecked" in {
    val index = indexOf(StoredVerdict("k", 42L, Map.empty, None))()
    index.check("k", 42L, 5L)
    index.uncheck("k")
    index.checkedAt("k", 5L) shouldBe false
  }

  it should "drop the searches no receipt reads from its search index, and keep one a receipt still reads" in {
    val (unread, read) = (CandidateQuery.Title("Unread"), CandidateQuery.Title("Read"))
    val reads   = new ObservationReads
    Seq(unread, read).foreach(query => reads.reading(Question.Candidate(query))("doc"))
    val index = indexOf()(new SearchFilings(reads, _ => (), _ => ()).over(AnswerChanges.Unknown))
    index.searchesPruned(Seq(unread, read), query => query == Dependency.searchId(read))
    (reads.tracks(Question.Candidate(unread)), reads.tracks(Question.Candidate(read))) shouldBe ((false, true))
  }
}
