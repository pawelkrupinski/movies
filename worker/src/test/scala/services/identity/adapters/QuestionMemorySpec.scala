package services.identity
package adapters

import models.{ImdbId, TmdbId, TmdbPersonId}
import services.identity.vocabulary.{PosterQuestion, VoterFamily}

import services.tmdb.{InMemoryTmdbDocuments, QuestionMemory, QuestionPolicies, TmdbKind, TmdbStore}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.MutableClock

import java.time.{Duration, Instant}
import scala.jdk.DurationConverters._
import services.identity.vocabulary.{AnswersChanged, CandidateQuery, Question}
import tools.ThePoint.thePoint

/** A question its source left unanswered is asked again after its kind's wait, not every round — whoever asks it, the
 *  model's fill and live asks or the agreement's asker — and only the asking backs off. */
class QuestionMemorySpec extends AnyFlatSpec with Matchers {
  private def memory(docs: InMemoryTmdbDocuments = new InMemoryTmdbDocuments) = new QuestionMemory(docs, "pl-PL")
  private def at = new MutableClock(Instant.parse("2026-09-28T12:00:00Z"))
  private val (lalka, rosa) = (CandidateQuery.Title("Lalka"), CandidateQuery.Title("Róża"))
  private val imdbLalka     = Question.Family(VoterFamily.Imdb, "title|Lalka")

  /** Lalka's search fails in a round that answered `answered` other reads; a minute on a clean round ends: Lalka is still in its own backoff, not due. */
  private def lalkaKeepsItsOwnBackoffAfterRoundAnswering(answered: Int): Unit = {
    val clock  = at
    val memory = this.memory()
    val gaps   = AnswersChanged(Set(lalka), Set.empty)
    memory.failed(Seq(Question.Candidate(lalka)), clock.instant()); memory.roundEnded(answered = answered, failed = 1, deferred = 0, clock.instant())
    clock.advance(Duration.ofMinutes(1))
    memory.roundEnded(answered = 5, failed = 0, deferred = 0, clock.instant())
    memory.due(gaps, clock.instant()) shouldBe AnswersChanged.Empty
  }

  "the memory" should "hold back a model question left unanswered for a day, then offer it again" in {
    val clock  = at
    val memory = this.memory()
    val gaps   = AnswersChanged(Set(lalka, rosa), Set(TmdbId(1018), TmdbId(9)))
    memory.unanswered(Seq(Question.Candidate(lalka), Question.FilmRecord(TmdbId(1018))), clock.instant())
    memory.due(gaps, clock.instant()) shouldBe AnswersChanged(Set(rosa), Set(TmdbId(9)))
    clock.advance(Duration.ofHours(23))
    memory.due(gaps, clock.instant()) shouldBe AnswersChanged(Set(rosa), Set(TmdbId(9)))
    clock.advance(Duration.ofHours(2))
    thePoint {
      memory.due(gaps, clock.instant()) shouldBe gaps
    }
  }

  // The owner, 2026-12-05: "new facts should always update identity". A question is keyed by what it asks with (a search's
  // text, a director's name, an IMDb id, a family's question): a new fact is a new question, never held back by an old
  // one's non-answer or give-up -- each with its own bounded budget.
  it should "ask a question formed from a new fact at once, however the question it replaces was left" in {
    val clock    = at
    val memory   = this.memory()
    val (almodovar, original) = (CandidateQuery.Director("Pedro Almodóvar"), CandidateQuery.Title("Amarga Navidad"))
    val (gorzkie, find)       = (CandidateQuery.Title("Gorzkie święta"), Question.Find(ImdbId("tt28088049")))
    memory.unanswered(Seq(Question.Candidate(gorzkie)), clock.instant())                          // not found
    (1 to QuestionPolicies.SettleGiveUpFailures).foreach(_ => memory.failed(Seq(imdbLalka, Question.Find(ImdbId("tt0000001"))), clock.instant()))
    memory.givenUp(imdbLalka) shouldBe true                                                         // given up on
    val fresh = Set(Question.Candidate(almodovar), Question.Candidate(original), find, Question.Family(VoterFamily.Imdb, "director|Pedro Almodóvar"))
    thePoint {
      memory.due(fresh + Question.Candidate(gorzkie) + imdbLalka, clock.instant()) shouldBe fresh
    }
  }

  // Markers live in their own collection since 2026-10-24; one left in tmdb_queries from before still holds its question
  // back until the sweep's grace deletes it, so the move asks nothing again early.
  it should "keep its markers apart from the answers, under the ids they had, and still honour one kept with them before the move" in {
    val clock  = at
    val docs   = new InMemoryTmdbDocuments
    val memory = this.memory(docs)
    memory.unanswered(Seq(Question.Candidate(lalka), Question.FilmRecord(TmdbId(1018))), clock.instant())
    docs.fetchedBefore(TmdbKind.Marker, Long.MaxValue).map(_._1).toSet shouldBe
      Set(s"unanswered|${TmdbStore.questionId("pl-PL", lalka)}", "unanswered|film|1018")
    docs.size(TmdbKind.Query) shouldBe 0
    val old = docs.get(TmdbKind.Marker, Seq("unanswered|film|1018")).head._2
    docs.put(TmdbKind.Query, Seq(s"${QuestionMemory.Prefix}${TmdbStore.questionId("pl-PL", rosa)}" -> old))
    thePoint {
      memory.due(AnswersChanged(Set(lalka, rosa), Set.empty), clock.instant()) shouldBe AnswersChanged.Empty
    }
  }

  // A question that FAILED (5xx, timeout, 429) learned nothing about the film: it waited the same
  // day as one TMDB answered "nothing here", so a ten-minute TMDB outage held a round's worth of
  // the model's questions back for 24 hours. A failure is asked again in minutes, doubling, capped.
  it should "ask a question that failed again within minutes, doubling the wait while it keeps failing" in {
    val clock  = at
    val memory = this.memory()
    val gaps   = AnswersChanged(Set(lalka), Set(TmdbId(1018)))
    val asked  = Seq(Question.Candidate(lalka), Question.FilmRecord(TmdbId(1018)))
    memory.failed(asked, clock.instant())
    memory.due(gaps, clock.instant()) shouldBe AnswersChanged.Empty
    clock.advance(QuestionPolicies.FirstFailureWait.toJava.plusSeconds(1))
    memory.due(gaps, clock.instant()) shouldBe gaps                                   // minutes, not a day

    memory.failed(asked, clock.instant())                                             // failed again: twice the wait
    clock.advance(QuestionPolicies.FirstFailureWait.toJava.plusSeconds(1))
    memory.due(gaps, clock.instant()) shouldBe AnswersChanged.Empty
    clock.advance(QuestionPolicies.FirstFailureWait.toJava)
    memory.due(gaps, clock.instant()) shouldBe gaps

    (1 to 30).foreach(_ => memory.failed(asked, clock.instant()))                     // capped, however long it fails
    clock.advance(QuestionPolicies.MaxFailureWait.toJava.plusSeconds(1))
    thePoint {
      memory.due(gaps, clock.instant()) shouldBe gaps
    }
  }

  it should "give a durable answer the day's wait even after a run of failures, and count failures afresh after it" in {
    val clock  = at
    val memory = this.memory()
    val gaps   = AnswersChanged(Set(lalka), Set.empty)
    memory.failed(Seq(Question.Candidate(lalka)), clock.instant()) shouldBe Map(Question.Candidate(lalka) -> 1)
    memory.failed(Seq(Question.Candidate(lalka)), clock.instant()) shouldBe Map(Question.Candidate(lalka) -> 2)
    memory.unanswered(Seq(Question.Candidate(lalka)), clock.instant())
    clock.advance(Duration.ofHours(23))
    thePoint {
      memory.due(gaps, clock.instant()) shouldBe AnswersChanged.Empty
      memory.failed(Seq(Question.Candidate(lalka)), clock.instant()) shouldBe Map(Question.Candidate(lalka) -> 1)
    }
  }

  // Per-question backoff alone left every question of a long TMDB outage up to six hours behind a
  // TMDB answering again. The first clean round after an all-failed one makes them due at once.
  it should "offer every model question failed during an outage again as soon as a round finds TMDB answering" in {
    val clock  = at
    val memory = this.memory()
    val gaps   = AnswersChanged(Set(lalka), Set(TmdbId(1018)))
    (1 to 10).foreach { _ =>
      memory.failed(Seq(Question.Candidate(lalka), Question.FilmRecord(TmdbId(1018)), imdbLalka), clock.instant())
      memory.roundEnded(answered = 0, failed = 1, deferred = 4, clock.instant())
    }
    clock.advance(Duration.ofMinutes(1))
    memory.due(gaps, clock.instant()) shouldBe AnswersChanged.Empty                   // six hours of backoff
    memory.roundEnded(answered = 3, failed = 0, deferred = 0, clock.instant())        // TMDB answers again
    thePoint {
      memory.due(gaps, clock.instant()) shouldBe gaps
      memory.due(Set[Question](imdbLalka), clock.instant()) shouldBe empty              // TMDB's recovery says nothing of IMDb
    }
  }

  it should "keep a question's own backoff when it fails while other reads answer" in {
    thePoint {
      lalkaKeepsItsOwnBackoffAfterRoundAnswering(5)
    }
  }

  // A round asking ONE question that fails is that question's failure, not TMDB down: marked an
  // outage, the next clean round released it, and a persistently failing question was retried every
  // other round instead of backing off to six hours.
  it should "keep a lone failed read's own backoff: too few reads to call an outage" in {
    thePoint {
      lalkaKeepsItsOwnBackoffAfterRoundAnswering(0)
    }
  }

  // Until C3 an agreement question that failed was asked again on the task queue's backoff, its own memory apart.
  it should "remember an agreement question's failure under its id, on the same backoff, and nothing of an empty answer" in {
    val clock  = at
    val docs   = new InMemoryTmdbDocuments
    val memory = this.memory(docs)
    val find   = Question.Find(ImdbId("tt0063208"))
    memory.failed(Seq(imdbLalka, find), clock.instant())
    docs.fetchedBefore(TmdbKind.Marker, Long.MaxValue).map(_._1).toSet shouldBe Set("unanswered|imdb|title|Lalka", "unanswered|find|tt0063208")
    memory.due(Set[Question](imdbLalka, find), clock.instant()) shouldBe empty
    clock.advance(QuestionPolicies.FirstFailureWait.toJava.plusSeconds(1))
    memory.due(Set[Question](imdbLalka, find), clock.instant()) shouldBe Set(imdbLalka, find)
    memory.unanswered(Seq(imdbLalka), clock.instant())                                 // an empty answer is the store's to file
    thePoint {
      memory.due(Set[Question](imdbLalka), clock.instant()) shouldBe Set(imdbLalka)
    }
  }

  it should "hold a poster given up on back for the unread wait, and pass what it never remembers" in {
    val clock  = at
    val memory = this.memory()
    val poster = Question.Poster(PosterQuestion.Venue("https://example.org/p.jpg"))
    memory.unanswered(Seq(poster), clock.instant())
    clock.advance(QuestionPolicies.PosterUnreadAge.toJava.minusMinutes(1))
    memory.due(Set[Question](poster), clock.instant()) shouldBe empty
    clock.advance(Duration.ofMinutes(2))
    memory.due(Set[Question](poster), clock.instant()) shouldBe Set(poster)
    val unremembered = Set[Question](Question.Person(TmdbPersonId(7)), Question.VenuePage(models.ListingKey.Native("kino-muranow", "42", "Lalka")))
    thePoint {
      memory.failed(unremembered, clock.instant()) shouldBe empty
      memory.due(unremembered, clock.instant()) shouldBe unremembered
    }
  }

  private val (find, record, poster) = (Question.Find(ImdbId("tt1")), Question.Record(TmdbId(7)), Question.Poster(PosterQuestion.Film(TmdbId(7))))

  // What the next step's settle rule reads: a question is waited on until it was attempted — answered, durably not, or
  // failed — and merely queued is not attempted.
  it should "say of each question whether it was attempted, and how it came out, with the failing host" in {
    val clock  = at
    val memory = this.memory()
    memory.attempted(imdbLalka) shouldBe false
    memory.answered(Seq(imdbLalka), clock.instant()); memory.unanswered(Seq(find), clock.instant())
    memory.failed(Seq(record), clock.instant(), Some("api.themoviedb.org")); memory.failed(Seq(record), clock.instant(), Some("api.themoviedb.org"))
    memory.failed(Seq(poster), clock.instant())
    (memory.outcome(imdbLalka), memory.outcome(find)) shouldBe ((Some(QuestionMemory.Outcome.Answered), Some(QuestionMemory.Outcome.Absent)))
    memory.outcome(record) shouldBe
      Some(QuestionMemory.Outcome.Failed(2, clock.instant().plus(QuestionPolicies.FirstFailureWait.toJava.multipliedBy(2)), Some("api.themoviedb.org")))
    memory.outcome(poster) shouldBe Some(QuestionMemory.Outcome.Failed(1, clock.instant().plus(QuestionPolicies.FirstFailureWait.toJava), None))
    Seq(imdbLalka, find, record, poster).forall(memory.attempted) shouldBe true
    memory.due(Set[Question](imdbLalka, find), clock.instant()) shouldBe Set(imdbLalka, find)       // an answer holds nothing back
    memory.answered(Seq(record), clock.instant())
    thePoint {
      memory.failed(Seq(record), clock.instant()) shouldBe Map(record -> 1)                          // counted afresh after an answer
    }
  }

  // The settle rule (the owner, 2026-10-31): a take settles past a question only once it is answered or given up on -- a
  // failure still in its retry backoff (a TMDB 5xx, a 429) leaves it Pending, as its retry may yet answer and move it.
  it should "call a question given up on once answered, durably unanswered or failed its kind's give-up count in a row, never in its backoff" in {
    val clock  = at
    val memory = this.memory()
    memory.answered(Seq(imdbLalka), clock.instant()); memory.unanswered(Seq(find), clock.instant())
    Seq(imdbLalka, find).forall(memory.givenUp) shouldBe true
    (1 until QuestionPolicies.SettleGiveUpFailures).foreach(_ => memory.failed(Seq(record), clock.instant()))
    memory.givenUp(record) shouldBe false                                        // in its backoff: still pending
    memory.failed(Seq(record), clock.instant())
    memory.givenUp(record) shouldBe true                                         // its retries exhausted
    memory.failed(Seq(poster), clock.instant())
    memory.givenUp(poster) shouldBe false
    QuestionPolicies.giveUpFailures(poster.kind) shouldBe QuestionPolicies.PosterGiveUpAttempts
    QuestionPolicies.giveUpFailures(Question.FilmRecord(TmdbId(7)).kind) shouldBe QuestionPolicies.RecordGiveUpFailures
    memory.answered(Seq(record), clock.instant()); memory.failed(Seq(record), clock.instant())
    thePoint {
      memory.givenUp(record) shouldBe false                                        // counted afresh after an answer
    }
  }

  // R1, every wait ends (the owner, 2026-12-04: "make sure all waits end - by retrying etc and failing if actually
  // unavailable (after several tries)"): a question is retried on its backoff, then SETTLED unavailable, told by reason
  it should "settle a question unavailable on its kind's give-up count in a row, told once by reason: failed or turned away" in {
    val clock   = at
    val settled = scala.collection.mutable.ArrayBuffer.empty[String]
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL", settled += _)
    val (record, find) = (Question.Record(TmdbId(7)), Question.Find(ImdbId("tt1")))
    (1 until QuestionPolicies.SettleGiveUpFailures).foreach { _ => memory.failed(Seq(record), clock.instant()); clock.advance(Duration.ofHours(7)) }
    settled shouldBe empty                                                       // retried on its backoff: still awaited
    memory.givenUp(record) shouldBe false
    memory.failed(Seq(record), clock.instant())
    memory.givenUp(record) shouldBe true
    memory.failed(Seq(record), clock.instant())                                 // asked again on its backoff, failing: counted once
    memory.turnedAway(Seq(find), clock.instant())
    clock.advance(QuestionPolicies.TurnAwayGiveUp.toJava)
    memory.turnedAway(Seq(find), clock.instant()); memory.turnedAway(Seq(find), clock.instant())
    thePoint {
      memory.givenUp(find) shouldBe true
      settled.toSeq shouldBe Seq(QuestionMemory.Unavailable.Failed, QuestionMemory.Unavailable.TurnedAway)
    }
  }

  // The agreement stage's quiet apply reads none of the questions it waits on while this count stands still: it must move
  // on every write of a marker, and on no read.
  it should "count its writes, each answer, non-answer and failure marked, and no read" in {
    val clock  = at
    val memory = this.memory()
    val find   = Question.Find(ImdbId("tt1"))
    memory.marks shouldBe 0L
    memory.attempted(imdbLalka); memory.due(Set[Question](imdbLalka), clock.instant()); memory.outcomes(Set[Question](imdbLalka, find))
    memory.marks shouldBe 0L
    memory.answered(Seq(imdbLalka), clock.instant())
    memory.marks shouldBe 1L
    memory.unanswered(Seq(find), clock.instant()); memory.failed(Seq(Question.Record(TmdbId(7))), clock.instant())
    memory.marks shouldBe 3L
    memory.answered(Nil, clock.instant()); memory.failed(Nil, clock.instant())                                       // nothing to mark: nothing written
    thePoint {
      memory.marks shouldBe 3L
    }
  }

  it should "release a host's failures when that host recovers, and no other host's" in {
    val clock  = at
    val memory = this.memory()
    val wiki   = Question.Family(VoterFamily.Wiki, "title|Lalka")
    memory.failed(Seq(imdbLalka), clock.instant(), Some("v3.sg.media-imdb.com")); memory.failed(Seq(wiki), clock.instant(), Some("query.wikidata.org"))
    memory.roundEnded(answered = 0, failed = 3, deferred = 0, clock.instant(), host = "v3.sg.media-imdb.com")
    clock.advance(Duration.ofMinutes(1))
    memory.roundEnded(answered = 2, failed = 0, deferred = 0, clock.instant(), host = "v3.sg.media-imdb.com")
    thePoint {
      memory.due(Set[Question](imdbLalka, wiki), clock.instant()) shouldBe Set(imdbLalka)
      QuestionMemory.healthMarker(QuestionMemory.TmdbHost) shouldBe "unanswered|tmdb-health"   // TMDB's keeps its id
    }
  }

  // A host's breaker closing is its recovery too (HostRecovery): no round of the fill's has to see it come back.
  it should "release a host's failures, and only its, when it is marked recovered, and name the questions that failed against it" in {
    val clock  = at
    val memory = this.memory()
    val wiki   = Question.Family(VoterFamily.Wiki, "title|Lalka")
    val rt     = Question.Family(VoterFamily.RottenTomatoes, "title|Lalka")
    memory.failed(Seq(imdbLalka), clock.instant(), Some("v3.sg.media-imdb.com")); memory.failed(Seq(wiki), clock.instant(), Some("query.wikidata.org"))
    memory.failed(Seq(Question.Candidate(lalka)), clock.instant())                         // a model question's, with no host: TMDB's
    memory.unanswered(Seq(rt), clock.instant())
    val asked = Set[Question](imdbLalka, wiki, rt, Question.Candidate(lalka))
    memory.failedAgainst("v3.sg.media-imdb.com", asked) shouldBe Set(imdbLalka)
    memory.failedAgainst(QuestionMemory.TmdbHost, asked) shouldBe Set(Question.Candidate(lalka))
    clock.advance(Duration.ofSeconds(30))
    memory.recovered("v3.sg.media-imdb.com", clock.instant())
    memory.due(asked - rt, clock.instant()) shouldBe Set(imdbLalka)
    clock.advance(Duration.ofSeconds(30))
    memory.failed(Seq(imdbLalka), clock.instant(), Some("v3.sg.media-imdb.com"))           // failing again after the recovery: waits again
    thePoint {
      memory.due(asked - rt, clock.instant()) shouldBe empty
    }
  }
}
