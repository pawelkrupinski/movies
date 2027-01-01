package services.identity.vocabulary

import models.{ImdbId, TmdbId, TmdbPersonId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** What kind a question is, and the id an agreement question is asked under on the queue, read back as the question. */
class QuestionIdsSpec extends AnyFlatSpec with Matchers {
  "a question's kind" should "be the search's, the record's, the person's, the page's and each agreement question's own" in {
    val query = CandidateQuery.Title("lalka")
    Seq[Question](Question.Candidate(CandidateQuery.Director("Has")), Question.Candidate(CandidateQuery.TitleCredit("lalka|Has")),
      Question.Person(TmdbPersonId(7)), Question.Catalogue(CatalogueQuestion.Page("https://example.org/film")),
      Question.Catalogue(CatalogueQuestion.Id(CatalogueId("letterboxd", "lalka")))).map(_.kind) shouldBe
      Seq(QuestionKind.Director, QuestionKind.TitleCredit, QuestionKind.Person, QuestionKind.CataloguePage, QuestionKind.CatalogueId)
    Question.Candidate(query).kind shouldBe QuestionKind.Title
  }

  it should "tell a family's record and showing questions from its searches, by the id they are asked under" in {
    Seq(Question.Family(VoterFamily.Imdb, "record|7"), Question.Family(VoterFamily.Imdb, "showing|Kino Muza"),
      Question.Family(VoterFamily.Imdb, "title|Lalka")).map(_.kind) shouldBe
      Seq(QuestionKind.FamilyRecord, QuestionKind.FamilyShowing, QuestionKind.FamilySearch)
  }

  "an agreement question's id" should "read back as the question, a catalogue's source and id and a venue poster's url among them" in {
    val questions = Seq[Question](Question.Find(ImdbId("tt0111161")), Question.Record(TmdbId(7)),
      Question.Poster(PosterQuestion.Venue("https://example.org/p.jpg")), Question.Poster(PosterQuestion.Film(TmdbId(7))),
      Question.Catalogue(CatalogueQuestion.Id(CatalogueId("letterboxd", "lalka"))),
      Question.Catalogue(CatalogueQuestion.Page("https://example.org/film")), Question.Family(VoterFamily.Imdb, "title|Lalka"))
    questions.flatMap(_.id).map(Question.parse) shouldBe questions.map(Some(_))
  }

  it should "read back as none where no agreement question has it: a poster of no known kind, a catalogue id without its source" in {
    thePoint {
      (Question.parse("poster|wall|x"), Question.parse("poster|film|x"), Question.parse("catalogue|letterboxd"), Question.parse("find")) shouldBe
        ((None, None, None, None))
    }
  }
}
