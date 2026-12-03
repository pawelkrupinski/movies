package services.identity.agreement

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.vocabulary.{Dependency, Question, VoterFamily}

/** A decision's round of keys as TMDB's lookups read it ([[HeldLookups.Round.of]]): the records, searches and finds of
 *  IMDb ids it notes among the apply's TMDB reads, and none for a round of other keys. */
class HeldLookupsRoundSpec extends AnyFlatSpec with Matchers {
  private val gap = Question.Family(VoterFamily.Filmweb, "title|dyrygent")

  "A round of keys" should "carry its finds of IMDb ids, though no lookup is among them" in {
    // the quiet tick's empty round (no lookup) must not drop a round of finds alone: each is noted as a TMDB read
    HeldLookups.Round.of(Seq(HeldAnswers.Found("tt0111161"), HeldAnswers.Tried(gap))).finds shouldBe Seq("tt0111161")
  }

  it should "carry its records beside its finds" in {
    val round = HeldLookups.Round.of(Seq(HeldLookups.Record(Dependency.Via.Tmdb, 550), HeldAnswers.Found("tt0137523")))
    (round.records, round.finds) shouldBe (Seq(550), Seq("tt0137523"))
  }

  it should "read nothing when none of its keys is a lookup or a find" in {
    val round = HeldLookups.Round.of(Seq(HeldAnswers.Tried(gap)))
    (round.tmdb.isEmpty, round.searches, round.records, round.finds) shouldBe (true, Nil, Nil, Nil)
  }
}
