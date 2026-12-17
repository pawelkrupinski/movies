package services.identity
package adapters

import models.TmdbId
import services.lookupfill.{LiveAsks, StoredFirstLookups}
import services.tmdb.{InMemoryTmdbDocuments, QuestionMemory, QuestionPolicies, TmdbKind}
import clients.tools.FailingHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.MutableClock

import java.time.{Duration, Instant}
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, AnswersChanged, CandidateQuery, Hit, Question}
import tools.ThePoint.thePoint

/** The model asks live what is new, at once; a gap it already asked and was left without waits out its backoff, the
 *  fill's to ask (docs/design/identity-questions.md, step 3). */
class LiveAsksSpec extends AnyFlatSpec with Matchers {
  private val lalka = CandidateQuery.Title("Lalka")

  /** The live side: each ask's lookups built over its own requests ([[over]]), a read that fails failing through the
   *  counted fetch they ask -- on the asking thread, or `elsewhere`. */
  private final class Live(answer: => Answer[Seq[Hit]], fail: Boolean = false, failing: String = "https://api.themoviedb.org/3/x",
                           elsewhere: Boolean = false) {
    var asked = 0
    def over(requests: LiveAsks.Requests): IdentityLookups = new PagelessLookups {
      def candidates(q: CandidateQuery): Answer[Seq[Hit]] = {
        asked += 1
        if (fail) {
          val read = () => scala.util.Try(new LiveAsks.Counted(new FailingHttpFetch((_, _) => new java.net.SocketTimeoutException("slow")), requests).get(failing))
          if (elsewhere) { val thread = java.util.concurrent.Executors.newSingleThreadExecutor(); try thread.submit(() => read()).get() finally thread.shutdown() }
          else read()
        }
        answer
      }
      def film(tmdbId: TmdbId): Answer[Option[Film]] = Answer.Known(None)
    }
  }

  "the model's live asks" should "ask a new question at once, then leave one left unanswered to the fill for a day" in {
    val clock   = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val live    = new Live(Answer.Unknown)
    val lookups = new StoredFirstLookups(UnansweredTmdbLookups, live.over, clock, LiveAsks.remembered(memory))
    lookups.candidates(lalka) shouldBe Answer.Unknown
    lookups.candidates(lalka) shouldBe Answer.Unknown
    live.asked shouldBe 1                                                     // asked once, then the gap it is
    memory.due(AnswersChanged(Set(lalka), Set.empty), clock.instant()) shouldBe AnswersChanged.Empty
    clock.advance(Duration.ofHours(25))
    lookups.candidates(lalka)
    thePoint {
      live.asked shouldBe 2
    }
  }

  // The batch adapter (docs/design/resolver-answer-snapshot.md, plan step 2): a round's gaps are one unit of work -- asked
  // live in the round's fetch, the clock read once for all of their due checks and the non-answers they leave, and a gap
  // given up on read `Failed` there -- so the decision reading the snapshot asks nothing and reads no clock. At the
  // base each gap read the clock for itself, inside its own ask.
  "a round's gaps" should "be asked live in the round's fetch, the clock read once for the round" in {
    val moving  = new MutableClock(Instant.parse("2026-10-24T12:00:00Z")).movingEachReadBy(Duration.ofMinutes(1))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val live    = new Live(Answer.Known(Nil))
    val lookups = new StoredFirstLookups(UnansweredTmdbLookups, live.over, moving, LiveAsks.remembered(memory))
    val asked   = Seq(lalka, CandidateQuery.Title("Faraon"), CandidateQuery.Title("Potop"))
    val before  = moving.readCount
    val read    = lookups.fetch(AnswerSource.Questions(searches = asked))
    thePoint {
      moving.readCount - before shouldBe 1
      live.asked shouldBe 3
      asked.map(read.searches) shouldBe Seq.fill(3)(Answer.Known(Nil))
    }
  }

  /** Every search of `asked`, unanswered at `marked`, is due again a day after that instant and no earlier. */
  private def shouldWaitADay(memory: QuestionMemory, asked: Set[CandidateQuery], marked: Instant): Unit = {
    val gaps = AnswersChanged(asked, Set.empty)
    memory.due(gaps, marked.plus(Duration.ofHours(23))) shouldBe AnswersChanged.Empty
    memory.due(gaps, marked.plus(Duration.ofHours(25))) shouldBe gaps
    ()
  }

  it should "leave every one unanswered to the fill at the round's one instant" in {
    val started = Instant.parse("2026-10-24T12:00:00Z")
    val moving  = new MutableClock(started).movingEachReadBy(Duration.ofDays(1))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val asked   = Set(lalka, CandidateQuery.Title("Faraon"))
    new StoredFirstLookups(UnansweredTmdbLookups, new Live(Answer.Unknown).over, moving, LiveAsks.remembered(memory))
      .fetch(AnswerSource.Questions(searches = asked.toSeq.sorted))
    thePoint { shouldWaitADay(memory, asked, started) }
  }

  // Read once (CLAUDE.md): a live ask is one unit of work, the wait it checks and the non-answer it marks one instant. With a
  // clock moving a day on every read, a second read would mark the question a day late, and it would still be held at 25 h.
  it should "read the clock once a question, the wait it checks and the non-answer it marks one instant" in {
    val started = Instant.parse("2026-10-24T12:00:00Z")
    val moving  = new MutableClock(started).movingEachReadBy(Duration.ofDays(1))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val lookups = new StoredFirstLookups(UnansweredTmdbLookups, new Live(Answer.Unknown).over, moving, LiveAsks.remembered(memory))
    val before  = moving.readCount
    lookups.candidates(lalka) shouldBe Answer.Unknown
    thePoint {
      moving.readCount - before shouldBe 1
      shouldWaitADay(memory, Set(lalka), started)
    }
  }

  it should "remember a read that failed on the failure backoff, minutes not a day" in {
    val clock   = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val live    = new Live(Answer.Unknown, fail = true)
    val lookups = new StoredFirstLookups(UnansweredTmdbLookups, live.over, clock, LiveAsks.remembered(memory))
    lookups.candidates(lalka)
    lookups.candidates(lalka)
    live.asked shouldBe 1
    clock.advance(Duration.ofMinutes(6))
    lookups.candidates(lalka)
    thePoint {
      live.asked shouldBe 2
    }
  }

  // The failure is the ask's own, not its thread's: at the base a per-thread count told a live ask's failure from a
  // durable non-answer, so a read that failed on another thread than the asking one went unseen and the question waited
  // a day instead of minutes. Its requests ([[LiveAsks.Requests]]) are now handed to the lookups built for the ask.
  it should "count a read that failed as its ask's whatever thread it ran on" in {
    val clock   = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val live    = new Live(Answer.Unknown, fail = true, elsewhere = true)
    val lookups = new StoredFirstLookups(UnansweredTmdbLookups, live.over, clock, LiveAsks.remembered(memory))
    lookups.candidates(lalka)
    memory.outcome(Question.Candidate(lalka)).collect { case f: QuestionMemory.Outcome.Failed => f.host } shouldBe Some(Some("api.themoviedb.org"))
    clock.advance(Duration.ofMinutes(6))
    lookups.candidates(lalka)
    thePoint {
      live.asked shouldBe 2
    }
  }

  it should "answer Failed for a gap its kind has given up on, Unknown while its retries last" in {
    // docs/design/identity-structural-fixes.md fix 4b: given up (failed its give-up count in a row) is decided on, never awaited
    val clock   = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val lookups = new StoredFirstLookups(UnansweredTmdbLookups, new Live(Answer.Unknown).over, clock, LiveAsks.remembered(memory))
    val question = Question.Candidate(lalka)
    val giveUp   = QuestionPolicies.giveUpFailures(question.kind)
    (1 until giveUp).foreach(_ => memory.failed(Seq(question), clock.instant()))
    lookups.candidates(lalka) shouldBe Answer.Unknown
    memory.failed(Seq(question), clock.instant())
    thePoint {
      lookups.candidates(lalka) shouldBe Answer.Failed
    }
  }

  private val page = {
    val title = "Lalka"
    Listing(models.KinoMuza, models.ListingKey.Published(models.KinoMuza.displayName, title, None, Nil), title, title, title, None, Nil, None, None, None)
  }

  // A replay's world is its recording (RecordedCorpus.settled): a venue page it never read is given up on, and the model
  // decides without it instead of waiting on a page no reader will file.
  it should "read a venue page given up on as Failed, and every other page as its store holds it" in {
    val clock   = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val other   = page.copy(key = models.ListingKey.Published(models.KinoMuza.displayName, "Faraon", None, Nil))
    val lookups = new StoredFirstLookups(RefusingLookups, _ => RefusingLookups, clock,
      LiveAsks.remembered(memory, _ == Question.VenuePage(page.key)))
    thePoint {
      lookups.detail(page) shouldBe Answer.Failed
      lookups.detail(other) shouldBe Answer.Unknown
      new StoredFirstLookups(UnansweredTmdbLookups, _ => RefusingLookups, clock, LiveAsks.remembered(memory, _ => true))
        .detail(page) shouldBe Answer.Known(None)                                 // a page the store holds is never given up
    }
  }

  // Production's memory keeps no venue page (its reader files gone pages itself), so a page gap stays a gap there: the
  // model waits for venue_pages as it did.
  it should "never give a venue page up through production's memory, however often its read failed" in {
    val clock   = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val lookups = new StoredFirstLookups(RefusingLookups, _ => RefusingLookups, clock, LiveAsks.remembered(memory))
    (1 to QuestionPolicies.giveUpFailures(Question.VenuePage(page.key).kind) + 1)
      .foreach(_ => memory.failed(Seq(Question.VenuePage(page.key)), clock.instant()))
    thePoint {
      lookups.detail(page) shouldBe Answer.Unknown
    }
  }

  it should "remember nothing of a question answered, and ask every gap without a memory" in {
    val clock    = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val docs     = new InMemoryTmdbDocuments
    val answered = new Live(Answer.Known(Nil))
    new StoredFirstLookups(UnansweredTmdbLookups, answered.over, clock, LiveAsks.remembered(new QuestionMemory(docs, "pl-PL"))).candidates(lalka) shouldBe Answer.Known(Nil)
    docs.size(TmdbKind.Marker) shouldBe 0
    val always = new Live(Answer.Unknown)
    val plain  = new StoredFirstLookups(UnansweredTmdbLookups, always.over, clock)
    plain.candidates(lalka); plain.candidates(lalka)
    thePoint {
      always.asked shouldBe 2
    }
  }

  // An IMDb-backed candidate question (its suggestions are IMDb's) failed against IMDb: IMDb's recovery releases it, not
  // TMDB's. A timeout names no host; the request's own does.
  it should "mark a failed read against the host it went to, which releases it on recovering" in {
    val clock   = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory  = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val imdb    = "v3.sg.media-imdb.com"
    val query   = CandidateQuery.Imdb("Lalka")
    val live    = new Live(Answer.Unknown, fail = true, failing = s"https://$imdb/suggestion/l/lalka.json")
    new StoredFirstLookups(UnansweredTmdbLookups, live.over, clock, LiveAsks.remembered(memory)).candidates(query)
    memory.outcome(Question.Candidate(query)).collect { case f: QuestionMemory.Outcome.Failed => f.host } shouldBe Some(Some(imdb))
    clock.advance(Duration.ofSeconds(30))
    memory.recovered(QuestionMemory.TmdbHost, clock.instant())
    memory.due(Set[Question](Question.Candidate(query)), clock.instant()) shouldBe empty      // TMDB back says nothing of IMDb
    memory.recovered(imdb, clock.instant())
    thePoint {
      memory.due(Set[Question](Question.Candidate(query)), clock.instant()) shouldBe Set(Question.Candidate(query))
    }
  }
}
