package services.identitystaging

import java.time.Instant

import models.{ImdbId, ListingKey, TmdbId, TmdbPersonId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.staging.StagedQuestion
import services.identity.vocabulary.{CandidateQuery, CatalogueQuestion, PosterQuestion, Question, VoterFamily}
import services.tmdb.QuestionMemory

/** A question as the staging screen lists it: its kind, who is asked, its text, and its last ask's outcome. */
class StagedQuestionsSpec extends AnyFlatSpec with Matchers {
  private val listing = ListingKey.Published("Kino Muza", "Diuna", None, Nil)

  private def asked(question: Question) = StagedQuestions.of(question, Map.empty)

  "A question's asker" should "be its family, or the part of the identity system that asks it" in {
    asked(Question.Family(VoterFamily.Imdb, "title|Diuna")).asker shouldBe VoterFamily.Imdb.label
    asked(Question.VenuePage(listing)).asker shouldBe "venue"
    asked(Question.Poster(PosterQuestion.Venue("http://poster"))).asker shouldBe "poster"
    asked(Question.Catalogue(CatalogueQuestion.Page("http://catalogue"))).asker shouldBe "catalogue"
    asked(Question.Find(ImdbId("tt1160419"))).asker shouldBe "tmdb"
    asked(Question.Candidate(CandidateQuery.Title("Diuna"))).asker shouldBe "tmdb"
    asked(Question.FilmRecord(TmdbId(5))).asker shouldBe "tmdb"
  }

  "A question's text" should "be the id an agreement question is asked under, or what a model question asks" in {
    asked(Question.Find(ImdbId("tt1160419"))).text shouldBe "find|tt1160419"
    asked(Question.Candidate(CandidateQuery.Title("Diuna"))).text shouldBe "title|Diuna"
    asked(Question.Candidate(CandidateQuery.Director("Lynch"))).text shouldBe "director|Lynch"
    asked(Question.FilmRecord(TmdbId(5))).text shouldBe "film|5"
    asked(Question.Person(TmdbPersonId(7))).text shouldBe "person|7"
    asked(Question.VenuePage(listing)).text shouldBe "page|Kino Muza|Diuna"
    asked(Question.Poster(PosterQuestion.Film(TmdbId(5)))).text shouldBe "poster|film|5"
  }

  "A question's kind and outcome" should "come as the memory last tells them, the failure's ask with it" in {
    val question = Question.Find(ImdbId("tt1160419"))
    val failed   = QuestionMemory.Outcome.Failed(3, Instant.parse("2026-10-24T12:10:00Z"), Some("api.example"))
    asked(question) shouldBe StagedQuestion("Find", "tmdb", "find|tt1160419", StagedQuestion.NotAttempted)
    StagedQuestions.of(question, Map(question -> QuestionMemory.Outcome.Answered)).outcome shouldBe StagedQuestion.Answered
    StagedQuestions.of(question, Map(question -> QuestionMemory.Outcome.Absent)).outcome shouldBe StagedQuestion.Absent
    StagedQuestions.of(question, Map(question -> failed)) shouldBe StagedQuestion("Find", "tmdb", "find|tt1160419", StagedQuestion.Failed,
      attempts = 3, nextRetryAt = Some(Instant.parse("2026-10-24T12:10:00Z").toEpochMilli), host = Some("api.example"))
  }
}
