package integration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.{Showing, SourceRecord}
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, ScreeningDays, VoterFamily}
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments}

import scala.jdk.CollectionConverters._

/** What a fill round asks: every question a family's answers leave open, a venue's programme as much as a search. */
class ModelTakeAnswersFillSpec extends AnyFlatSpec with Matchers {

  private def noting(store: FamilyAnswerStore) = {
    val open = java.util.concurrent.ConcurrentHashMap.newKeySet[(VoterFamily, String)]()
    (new ModelTakeAnswersFill.OpenNoting(store.answers(VoterFamily.Filmweb), open), open)
  }

  "A fill round" should "note a venue's programme not answered yet as open, as it notes a search or a record" in {
    val (answers, open) = noting(new FamilyAnswerStore(new InMemoryTmdbDocuments, tools.SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed))
    answers.showing("Kino Muza") shouldBe Answer.Unknown
    answers.titled("Klondike") shouldBe Answer.Unknown
    answers.record("10085635") shouldBe Answer.Unknown
    open.asScala.toSet shouldBe Set(VoterFamily.Filmweb -> "showing|Kino Muza", VoterFamily.Filmweb -> "title|Klondike",
      VoterFamily.Filmweb -> "record|10085635")
  }

  it should "read a filed programme and record as the family's store holds them, and note neither" in {
    val store    = new FamilyAnswerStore(new InMemoryTmdbDocuments, tools.SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed)
    val showings = Seq(Showing("10085635", ScreeningDays.of(Seq(java.time.LocalDate.parse("2026-10-07")))))
    store.fileShowing(VoterFamily.Filmweb, "Kino Muza", showings)
    store.fileRecord(VoterFamily.Filmweb, "10085635", Some(SourceRecord(Film("Dyrygent"))))
    val (answers, open) = noting(store)
    answers.showing("Kino Muza") shouldBe Answer.Known(showings)
    answers.record("10085635").isAnswered shouldBe true
    open shouldBe empty
  }
}
