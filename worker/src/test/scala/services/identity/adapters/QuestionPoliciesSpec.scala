package services.identity
package adapters

import services.tasks.WorkerId

import services.identity.vocabulary.{PosterQuestion, VoterFamily}

import services.agreementasks.{AgreementQuestions, CatalogueAnswerStore}
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, QuestionMemory, QuestionPolicies, TmdbKind, TmdbStore, TmdbStoreSweep}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.tmdb.QuestionPolicies.{NonAnswer, Renewal, Sweep}
import models.{ImdbId, ListingKey, TmdbId, TmdbPersonId}
import models.TaskType

import scala.concurrent.duration._
import services.identity.vocabulary.{Question, QuestionKind}
import services.identity.vocabulary.{AnswersChanged, CandidateQuery, CatalogueQuestion, PosterAnswers}
import services.identity.vocabulary.{CatalogueId, QuestionSystem}
import tools.ThePoint.thePoint

/** Every identity question, the model's and the agreement's, is one [[Question]] of a [[QuestionKind]] with a policy, and
 *  the table holds today's values: a change to one of them is a change to docs/design/identity-questions.md too. */
class QuestionPoliciesSpec extends AnyFlatSpec with Matchers {

  "QuestionPolicies" should "hold a policy for every kind of question" in {
    thePoint {
      QuestionPolicies.table.keySet shouldBe QuestionKind.values.toSet
    }
  }

  it should "hold today's stores, renewals, non-answer memory and sweeps" in {
    val search = QuestionPolicies.Policy(
      "tmdb_queries",
      Seq(Renewal.After(1.day, "its cluster below 0.9 confidence"), Renewal.After(7.days, "settled")),
      NonAnswer.Remembered(1.day, 5.minutes, 6.hours),
      Sweep.Unread(30.days)
    )
    val failure = NonAnswer.EmptyFiled(5.minutes, 6.hours)
    def family(age: FiniteDuration) =
      QuestionPolicies.Policy("identity_family_answers", Seq(Renewal.After(age, "any")), failure, Sweep.Fetched(400.days))
    def record(store: String, nonAnswer: NonAnswer) =
      QuestionPolicies.Policy(store, Seq(Renewal.ChangesFeed, Renewal.After(30.days, "read by the model")), nonAnswer, Sweep.Unread(30.days))
    val expected = Map(
      QuestionKind.Title       -> search,
      QuestionKind.Director    -> search,
      QuestionKind.Imdb        -> search,
      QuestionKind.ImdbTitled  -> search,
      QuestionKind.TitleCredit -> search,
      QuestionKind.FilmRecord  -> record("tmdb_films", NonAnswer.Remembered(1.day, 5.minutes, 6.hours)),
      QuestionKind.Person      -> record("tmdb_people", NonAnswer.WithItsSearch),
      QuestionKind.VenuePage     -> QuestionPolicies.Policy("venue_pages", Seq(Renewal.After(6.hours, "any")), NonAnswer.GoneFiled, Sweep.Kept),
      QuestionKind.FamilySearch  -> family(90.days),
      QuestionKind.FamilyRecord  -> family(365.days),
      QuestionKind.FamilyShowing -> family(20.hours),
      QuestionKind.Find          -> QuestionPolicies.Policy("tmdb_queries", Nil, failure, Sweep.Unread(30.days)),
      QuestionKind.Record        -> QuestionPolicies.Policy("tmdb_films", Nil, failure, Sweep.Unread(30.days)),
      QuestionKind.Poster -> QuestionPolicies.Policy("identity_family_answers", Seq(Renewal.After(365.days, "hashed")),
        NonAnswer.GivenUp(5.minutes, 6.hours, 8, 7.days), Sweep.Fetched(400.days)),
      QuestionKind.CataloguePage -> family(90.days),
      QuestionKind.CatalogueId -> QuestionPolicies.Policy("identity_family_answers",
        Seq(Renewal.After(365.days, "mapped to a film"), Renewal.After(30.days, "mapped to none")), failure, Sweep.Fetched(400.days))
    )
    thePoint {
      QuestionKind.values.foreach(kind => (kind -> QuestionPolicies.of(kind)) shouldBe (kind -> expected(kind)))
    }
  }

  // C3: the table decides. Before it only described constants the stores, refreshers, memory and sweep kept for
  // themselves; each now reads its age or wait from the table, so the two cannot drift apart.
  it should "be what the stores, the memory and the sweep act on" in {
    val clock = new tools.MutableClock(java.time.Instant.parse("2026-10-24T00:00:00Z"))
    def renewedAfter(kind: QuestionKind) = QuestionPolicies.of(kind).renewal.collect { case Renewal.After(age, _) => age }
    // a family's answer is kept for its kind's renewal age
    Seq(QuestionKind.FamilySearch -> "title|Lalka", QuestionKind.FamilyRecord -> "record|1", QuestionKind.FamilyShowing -> "showing|muranow")
      .foreach { case (kind, question) =>
        FamilyAnswerStore.ageOf(FamilyAnswerStore.questionId(VoterFamily.Imdb, question)) shouldBe renewedAfter(kind).head
      }
    // a failed agreement question held back the table's first failure wait; a poster given up on its retry
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val (find, poster) = (Question.Find(ImdbId("tt1")), Question.Poster(PosterQuestion.Film(TmdbId(7))))
    memory.failed(Seq(find), clock.instant()); memory.unanswered(Seq(poster), clock.instant())
    val NonAnswer.EmptyFiled(firstFailure, _) = QuestionPolicies.of(QuestionKind.Find).nonAnswer: @unchecked
    val NonAnswer.GivenUp(_, _, _, retry)     = QuestionPolicies.of(QuestionKind.Poster).nonAnswer: @unchecked
    clock.advanceMillis(firstFailure.toMillis - 1)
    memory.due(Set[Question](find), clock.instant()) shouldBe empty
    clock.advanceMillis(2)
    memory.due(Set[Question](find), clock.instant()) shouldBe Set(find)
    clock.advanceMillis(retry.toMillis - firstFailure.toMillis - 2)
    memory.due(Set[Question](poster), clock.instant()) shouldBe empty
    clock.advanceMillis(2)
    memory.due(Set[Question](poster), clock.instant()) shouldBe Set(poster)
    // the sweep keeps an unread answer as long as the table says
    val Sweep.Unread(keepUnread) = QuestionPolicies.of(QuestionKind.Title).swept: @unchecked
    val docs = new InMemoryTmdbDocuments
    docs.put(TmdbKind.Query, Seq("movie|pl-PL|Lalka" -> new org.bson.BsonDocument(TmdbStore.FetchedAt, org.bson.BsonInt64(clock.millis()))))
    clock.advanceMillis(keepUnread.toMillis - 1)
    new TmdbStoreSweep(docs, _ => Some(Set.empty), clock).sweep().deleted shouldBe 0
    clock.advanceMillis(2)
    thePoint {
      new TmdbStoreSweep(docs, _ => Some(Set.empty), clock).sweep().deleted shouldBe 1
    }
  }

  "Question" should "name each kind the way its store ages it" in {
    thePoint {
      Question.Candidate(CandidateQuery.Title("Lalka")).kind shouldBe QuestionKind.Title
      Question.Candidate(CandidateQuery.TitleCredit("Es (Ulrich Schamoni)")).kind shouldBe QuestionKind.TitleCredit
      Question.Family(VoterFamily.Imdb, "title|Lalka").kind shouldBe QuestionKind.FamilySearch
      Question.Family(VoterFamily.Wiki, "director|Wojciech Has").kind shouldBe QuestionKind.FamilySearch
      Question.Family(VoterFamily.Filmweb, "record|123").kind shouldBe QuestionKind.FamilyRecord
      Question.Family(VoterFamily.Filmweb, "showing|kino-muranow").kind shouldBe QuestionKind.FamilyShowing
      Question.Poster(PosterQuestion.Venue("https://example.org/p.jpg")).kind shouldBe QuestionKind.Poster
      Question.Catalogue(CatalogueQuestion.Page("https://example.org/film")).kind shouldBe QuestionKind.CataloguePage
      Question.Catalogue(CatalogueQuestion.Id(CatalogueId("letterboxd", "lalka"))).kind shouldBe QuestionKind.CatalogueId
    }
  }

  it should "hand the agreement's open questions to the queue as the tasks a deployed worker reads: their types, keys and payloads" in {
    val open = Set[Question](Question.Family(VoterFamily.Imdb, "title|Lalka"), Question.Family(VoterFamily.Filmweb, "showing|kino-muranow"),
      Question.Find(ImdbId("tt0063208")), Question.Record(TmdbId(7)), Question.Poster(PosterQuestion.Film(TmdbId(7))),
      Question.Poster(PosterQuestion.Venue("https://example.org/p.jpg")), Question.Catalogue(CatalogueQuestion.Page("https://example.org/film")),
      Question.Catalogue(CatalogueQuestion.Id(CatalogueId("letterboxd", "lalka"))), Question.FilmRecord(TmdbId(7)))
    open.filter(_.kind.system == QuestionSystem.Agreement).size shouldBe 8
    val queue = new services.tasks.InMemoryTaskQueue
    val clock = tools.SpecClock.Pinned
    AgreementQuestions.enqueue(queue, open, new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL"), clock.instant())
    val tasks = Iterator.continually(queue.claim(WorkerId("w"), 1.minute, clock.instant())).takeWhile(_.isDefined).flatten.toSeq
    def asking(id: String) = (TaskType.AskQuestion, s"agreement|$id", Map("questions" -> id))
    thePoint {
      tasks.map(task => (task.taskType, task.dedupKey, task.payload)).toSet shouldBe Set(
        asking("imdb|title|Lalka"), asking("filmweb|showing|kino-muranow"), asking("find|tt0063208"), asking("tmdb|record|7"),
        asking("poster|film|7"), asking("poster|venue|https://example.org/p.jpg"), asking("catalogue-page|https://example.org/film"),
        asking("catalogue|letterboxd|lalka"))
      tasks.flatMap(AgreementQuestions.questionsOf).toSet shouldBe open.filter(_.kind.system == QuestionSystem.Agreement)
    }
  }

  it should "name each agreement question by the id its store files or names it by, read back as the same question" in {
    val film = Question.Family(VoterFamily.RottenTomatoes, "record|m/klondike_2022")
    val ids = Seq[(Question, String)](
      Question.Family(VoterFamily.Imdb, "title|Lalka | Doll") -> FamilyAnswerStore.questionId(VoterFamily.Imdb, "title|Lalka | Doll"),
      film -> FamilyAnswerStore.recordId(VoterFamily.RottenTomatoes, "m/klondike_2022"),
      Question.Find(ImdbId("tt0063208")) -> TmdbStore.findId(ImdbId("tt0063208")),
      Question.Record(TmdbId(7)) -> services.identity.agreement.AgreementStage.recordReadId(TmdbId(7)),
      Question.Poster(PosterQuestion.Film(TmdbId(7))) -> PosterAnswers.idOf(PosterQuestion.Film(TmdbId(7))),
      Question.Poster(PosterQuestion.Venue("https://example.org/p|1.jpg")) -> PosterAnswers.idOf(PosterQuestion.Venue("https://example.org/p|1.jpg")),
      Question.Catalogue(CatalogueQuestion.Id(CatalogueId("letterboxd", "lalka"))) -> CatalogueAnswerStore.idOf(CatalogueId("letterboxd", "lalka")),
      Question.Catalogue(CatalogueQuestion.Page("https://example.org/film")) -> CatalogueAnswerStore.pageId("https://example.org/film"))
    ids.map { case (question, _) => question.id } shouldBe ids.map { case (_, id) => Some(id) }
    ids.map { case (question, id) => Question.parse(id) shouldBe Some(question) }
    thePoint {
      (Question.FilmRecord(TmdbId(7)).id, Question.Person(TmdbPersonId(7)).id, Question.parse("nobody|title|Lalka"), Question.parse("tmdb|record|x")) shouldBe
        ((None, None, None, None))
    }
  }

  it should "name the model's gaps a change of answers names" in {
    val listing = ListingKey.Native("kino-muranow", "42", "Lalka")
    val gaps    = Question.ofAnswersChanged(AnswersChanged(Set(CandidateQuery.Title("Lalka")), Set(TmdbId(7)), Set(listing)))
    thePoint {
      gaps shouldBe Set(Question.Candidate(CandidateQuery.Title("Lalka")), Question.FilmRecord(TmdbId(7)), Question.VenuePage(listing))
      gaps.map(_.kind.system) shouldBe Set(QuestionSystem.Model)
    }
  }
}
