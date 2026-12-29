package services.identity.vocabulary

import models.{ImdbId, ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.ProjectionScope

/** Which part of the identity system asks a question, and which questions a change of answers reopens. */
class QuestionKindsSpec extends AnyFlatSpec with Matchers {
  "the model's own kinds of question" should "be the searches, the records and the venue pages, none of the agreement's" in {
    QuestionKind.values.filter(_.asksTheModel).toSet shouldBe
      Set(QuestionKind.Title, QuestionKind.Director, QuestionKind.Imdb, QuestionKind.ImdbTitled, QuestionKind.TitleCredit, QuestionKind.FilmRecord,
        QuestionKind.Person, QuestionKind.VenuePage)
  }

  "a change of answers" should "name the model's gaps it reopens, a search, a film's record and a venue page" in {
    val query = CandidateQuery.Title("lalka")
    val page  = ListingKey.Published("Kino Muza", "Lalka", None, Nil)
    Question.ofAnswersChanged(AnswersChanged(Set(query), Set(TmdbId(7)), Set(page))) shouldBe
      Set(Question.Candidate(query), Question.FilmRecord(TmdbId(7)), Question.VenuePage(page))
  }

  "the questions among others" should "be the families' own, by family and text" in {
    Question.families(Seq(Question.Family(VoterFamily.Imdb, "title|Lalka"), Question.Find(ImdbId("tt0111161")), Question.Record(TmdbId(7)))) shouldBe
      Set((VoterFamily.Imdb, "title|Lalka"))
  }

  "a scope's changes" should "join, and a stored key lose its counter to name its plain key" in {
    val (one, two) = (ListingKey.Published("Kino Muza", "Lalka", None, Nil), ListingKey.Published("Helios", "Lalka", None, Nil))
    (ProjectionScope.Changes(Set(one), Set(models.FilmId("f1")), Set("a")) ++ ProjectionScope.Changes(Set(two), Set(models.FilmId("f2")), Set("b"))) shouldBe
      ProjectionScope.Changes(Set(one, two), Set(models.FilmId("f1"), models.FilmId("f2")), Set("a", "b"))
    ProjectionScope.plainKey("lalka~2|2026") shouldBe "lalka|2026"
    ProjectionScope.plainKey("lalka|2026") shouldBe "lalka|2026"
  }
}
