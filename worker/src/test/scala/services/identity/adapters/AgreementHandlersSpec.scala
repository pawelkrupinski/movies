package services.identity
package adapters

import models.{ImdbId, TmdbId}
import services.tasks.WorkerId

import services.agreementasks.{AgreementQuestionMetrics, AgreementQuestions, CatalogueAnswerStore, FamilySource, FilmwebFamily}
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, QuestionMemory, QuestionPolicies}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.{SourceHit, SourceRecord}
import services.identity.measures.Film
import services.identity.vocabulary.VoterFamily
import services.tasks.{HandlerOutcome, InMemoryTaskQueue, Task}
import models.TaskType
import tools.{CircuitOpenException, HttpStatusException, MutableClock}

import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import services.identity.vocabulary.{Answer, CatalogueId, Question, ScreeningDays}
import tools.ThePoint.thePoint

/** The agreement's open questions go on the task queue once each, one task type naming them by id; the asker asks the
 *  family's source, files the answer and asks for a projection — a refused query or a missing page filed as no film, a
 *  host whose breaker is open waited out, any other failure remembered and neither queued nor asked again until its wait
 *  ends — and asks the tasks of the types before it still queued as it asks its own. */
class AgreementHandlersSpec extends AnyFlatSpec with Matchers {
  private val clock = new MutableClock(Instant.parse("2026-10-04T00:00:00Z"))
  private def world() = new FamilyAnswerStore(new InMemoryTmdbDocuments, clock)
  private def newMemory() = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")

  /** A family answering every title, or failing every ask with `failure`. */
  /** The agreement's question reports in the order they came: each enqueue's result and each ask's outcome, by family. */
  private final class RecordedQuestionMetrics extends AgreementQuestionMetrics {
    val enqueues = scala.collection.mutable.ArrayBuffer.empty[(String, Boolean)]
    val outcomes = scala.collection.mutable.ArrayBuffer.empty[(String, String)]
    def enqueued(family: String, added: Boolean): Unit = { enqueues += family -> added; () }
    def asked(family: String, outcome: String): Unit   = { outcomes += family -> outcome; () }
  }

  private final class Answering(val family: VoterFamily, failure: Option[Throwable] = None) extends FamilySource {
    val asked = new AtomicInteger
    private def answering[A](value: => A): A = { asked.incrementAndGet(); failure.fold(value)(e => throw e) }
    def titled(text: String): Seq[SourceHit]     = answering(Seq(SourceHit("x1", text, None, Some(2020))))
    def directedBy(name: String): Seq[SourceHit] = answering(Nil)
    def record(id: String): Option[SourceRecord] = answering(Some(SourceRecord(Film(id), Map("imdb" -> id))))
  }
  private def task(family: VoterFamily, question: String) = AgreementAskers.task(Question.Family(family, question))()
  private def asker(store: FamilyAnswerStore, sources: Map[VoterFamily, FamilySource], filed: () => Unit = () => (),
                    metrics: AgreementQuestionMetrics = AgreementQuestionMetrics.Silent, memory: QuestionMemory = newMemory()) =
    AgreementAskers.over(store, clock)(sources = sources, filed = filed, memory = memory, metrics = metrics)

  "the agreement's open questions" should "go on the queue once each, however often the stage meets them" in {
    val queue = new InMemoryTaskQueue
    val open  = Set(Question.Family(VoterFamily.Imdb, "title|Klondike"), Question.Family(VoterFamily.RottenTomatoes, "record|klondike_2022"),
      Question.Find(ImdbId("tt16315948")))
    val asked = newMemory()
    AgreementQuestions.enqueue(queue, open, asked, clock.instant())
    AgreementQuestions.enqueue(queue, open, asked, clock.instant())
    thePoint {
      queue.monitor().counts.values.sum shouldBe 3
    }
  }

  it should "move a question queued behind the others forward when it is asked again ahead of them" in {
    // the identity model's input gate asks at claimAhead 0; the same question already queued 7 days behind kept its place
    // and held the listing for hours (prod, 2026-11-06)
    val queue    = new InMemoryTaskQueue
    val klondike = Set[Question](Question.Family(VoterFamily.Imdb, "title|Klondike"))
    AgreementQuestions.enqueue(queue, klondike, newMemory(), clock.instant())
    queue.enqueue(TaskType.ScrapeCinema, "scrape|Kino Muza", submittedAt = clock.instant())
    AgreementQuestions.enqueue(queue, klondike, newMemory(), clock.instant(), claimAhead = scala.concurrent.duration.Duration.Zero)
    thePoint {
      queue.claim(WorkerId("w1"), scala.concurrent.duration.Duration(1, "minute"), clock.instant().plusSeconds(1)).map(_.taskType) shouldBe Some(TaskType.AskQuestion)
    }
  }

  it should "raise only a duplicate, and only for an ask claimed ahead of the agreement's own" in {
    import models.EnqueueResult
    val now = clock.instant()
    thePoint {
      AgreementQuestions.raisedTo(EnqueueResult.Duplicate, scala.concurrent.duration.Duration.Zero, now) shouldBe Some(now)
      AgreementQuestions.raisedTo(EnqueueResult.Duplicate, -AgreementQuestions.Behind, now) shouldBe None
      AgreementQuestions.raisedTo(EnqueueResult.Added, scala.concurrent.duration.Duration.Zero, now) shouldBe None
    }
  }

  it should "be claimed after every other task, one enqueued after them included" in {
    val queue = new InMemoryTaskQueue
    AgreementQuestions.enqueue(queue, Set(Question.Family(VoterFamily.Imdb, "title|Klondike")), newMemory(), clock.instant())
    queue.enqueue(TaskType.ScrapeCinema, "scrape|Kino Muza", submittedAt = clock.instant().plusSeconds(60))
    thePoint {
      queue.claim(WorkerId("w1"), scala.concurrent.duration.Duration(1, "minute"), clock.instant().plusSeconds(61)).map(_.taskType) shouldBe Some(TaskType.ScrapeCinema)
      queue.claim(WorkerId("w1"), scala.concurrent.duration.Duration(1, "minute"), clock.instant().plusSeconds(61)).map(_.taskType) shouldBe Some(TaskType.AskQuestion)
    }
  }

  "a family question" should "file the family's answer and ask for a projection, then skip it while it is fresh" in {
    val store = world(); val projections = new AtomicInteger
    val imdb  = new Answering(VoterFamily.Imdb)
    val handler = asker(store, Map(VoterFamily.Imdb -> imdb), () => { projections.incrementAndGet(); () })
    thePoint {
      handler.handle(task(VoterFamily.Imdb, "title|Klondike")) shouldBe HandlerOutcome.Done
      store.answers(VoterFamily.Imdb).titled("Klondike") shouldBe Answer.Known(Seq(SourceHit("x1", "Klondike", None, Some(2020))))
      handler.handle(task(VoterFamily.Imdb, "title|Klondike")) shouldBe HandlerOutcome.Skipped
      (imdb.asked.get, projections.get) shouldBe ((1, 1))
    }
  }

  // A family this worker has no source for was skipped with nothing filed or remembered: never attempted, so a cluster
  // waiting on it waited for good, and the stage handed it over -- and OutstandingQuestions queued it -- every 10 min.
  it should "file a family it has no source for once as no film, attempted, and skip it after" in {
    val store = world(); val remembered = newMemory(); val projections = new AtomicInteger
    val dune    = Question.Family(VoterFamily.Wiki, "title|Dune")
    val handler = asker(store, Map(VoterFamily.Imdb -> new Answering(VoterFamily.Imdb)), () => { projections.incrementAndGet(); () },
      memory = remembered)
    thePoint {
      handler.handle(AgreementAskers.task(dune)()) shouldBe HandlerOutcome.Done
      store.answers(VoterFamily.Wiki).titled("Dune") shouldBe Answer.Known(Nil)
      remembered.attempted(dune) shouldBe true
      projections.get shouldBe 1
      handler.handle(AgreementAskers.task(dune)()) shouldBe HandlerOutcome.Skipped   // filed: fresh for the family's age
      projections.get shouldBe 1
    }
  }

  it should "file a venue's programme the family's site lists" in {
    val store     = world()
    val programme = Seq(services.identity.agreement.Showing("10085635", ScreeningDays.of(Seq(java.time.LocalDate.parse("2026-10-07")))))
    val filmweb   = new FilmwebFamily(new services.enrichment.FilmwebClient(new clients.tools.FakeHttpFetch("filmweb-programmes", strict = true)),
      venue => if (venue == "Kozienicki Dom Kultury") programme else Nil)
    thePoint {
      asker(store, Map(VoterFamily.Filmweb -> filmweb))
        .handle(task(VoterFamily.Filmweb, "showing|Kozienicki Dom Kultury")) shouldBe HandlerOutcome.Done
      store.answers(VoterFamily.Filmweb).showing("Kozienicki Dom Kultury") shouldBe Answer.Known(programme)
    }
  }

  it should "file a query the site refuses or a page not there as no film" in {
    val store = world()
    val refusing = new Answering(VoterFamily.Filmweb, Some(new HttpStatusException(400, "GET", "https://www.filmweb.pl/api/v1/live/search", None)))
    thePoint {
      asker(store, Map(VoterFamily.Filmweb -> refusing))
        .handle(task(VoterFamily.Filmweb, "title|Akademia Polskiego Filmu: wykład")) shouldBe HandlerOutcome.Done
      store.answers(VoterFamily.Filmweb).titled("Akademia Polskiego Filmu: wykład") shouldBe Answer.Known(Nil)
    }
  }

  // An ask a host's open breaker or the fleet pacer turned away (both CircuitOpenException) was Deferred with nothing
  // remembered: never attempted, so a cluster waiting on it waited as long as the host stayed blocked, re-run every
  // <= 30 min (prod, 14 days to 11-05: 366 Wikidata asks). It is a failed attempt against that host now: the settle rule
  // decides without it, it is asked again once its wait ends (or the host is back, HostRecovery). Since 2026-11-06 it is
  // a WAIT, not a failure: attempted, but no failure counted (a flapping host spent every attempt), until a day of them.
  it should "remember an ask a host's open breaker turned away as a wait on that host, no failure counted, filing nothing" in {
    val store = world(); val remembered = newMemory(); val projections = new AtomicInteger
    val dune    = Question.Family(VoterFamily.RottenTomatoes, "title|Dune")
    val blocked = new Answering(VoterFamily.RottenTomatoes, Some(new CircuitOpenException("www.rottentomatoes.com", 60000L)))
    val down    = new Answering(VoterFamily.Metacritic, Some(new HttpStatusException(503, "GET", "https://www.metacritic.com/search/x", None)))
    val handler = asker(store, Map(VoterFamily.RottenTomatoes -> blocked, VoterFamily.Metacritic -> down),
      () => { projections.incrementAndGet(); () }, memory = remembered)
    thePoint {
      handler.handle(AgreementAskers.task(dune)()) shouldBe HandlerOutcome.Done
      handler.handle(task(VoterFamily.Metacritic, "title|Dune")) shouldBe HandlerOutcome.Done
      store.answers(VoterFamily.RottenTomatoes).titled("Dune") shouldBe Answer.Unknown
      store.answers(VoterFamily.Metacritic).titled("Dune") shouldBe Answer.Unknown
      remembered.attempted(dune) shouldBe true
      remembered.outcome(dune).collect { case QuestionMemory.Outcome.Failed(0, _, host) => host } shouldBe Some(Some("www.rottentomatoes.com"))
      remembered.givenUp(dune) shouldBe false                                          // a wait: a take waiting on it waits
      projections.get shouldBe 2                                                       // attempted: a waiting cluster may settle
      handler.handle(AgreementAskers.task(dune)()) shouldBe HandlerOutcome.Skipped     // inside its wait: not asked again
      blocked.asked.get shouldBe 1
    }
  }

  // Until C3 a failed ask went back on the queue's backoff while the stage, the inline asks and the memory knew nothing of
  // it: one memory now decides when it is asked again, and the queue does not ask it a second time.
  it should "remember any other failure: neither queue it nor ask it again until its wait ends, then ask it" in {
    val store = world(); val remembered = newMemory(); val queue = new InMemoryTaskQueue
    val dune  = Question.Family(VoterFamily.Metacritic, "title|Dune")
    var fails = true
    val asked = new AtomicInteger
    val metacritic = new FamilySource {
      val family: VoterFamily = VoterFamily.Metacritic
      def titled(text: String): Seq[SourceHit] = {
        asked.incrementAndGet()
        if (fails) throw new HttpStatusException(503, "GET", "https://www.metacritic.com/search/x", None) else Seq(SourceHit("m1", text, None, Some(2021)))
      }
      def directedBy(name: String): Seq[SourceHit] = Nil
      def record(id: String): Option[SourceRecord] = None
    }
    val handler = asker(store, Map(VoterFamily.Metacritic -> metacritic), memory = remembered)
    handler.handle(AgreementAskers.task(dune)()) shouldBe HandlerOutcome.Done
    handler.handle(AgreementAskers.task(dune)()) shouldBe HandlerOutcome.Skipped                      // inside its wait: not asked
    AgreementQuestions.enqueue(queue, Set(dune), remembered, clock.instant())
    queue.monitor().counts.values.sum shouldBe 0                                                      // nor queued
    asked.get shouldBe 1
    remembered.outcome(dune).collect { case QuestionMemory.Outcome.Failed(1, _, host) => host } shouldBe Some(Some("www.metacritic.com"))
    clock.advanceMillis(QuestionPolicies.FirstFailureWait.toMillis + 1)
    AgreementQuestions.enqueue(queue, Set(dune), remembered, clock.instant())
    queue.monitor().counts.values.sum shouldBe 1
    fails = false
    thePoint {
      handler.handle(AgreementAskers.task(dune)()) shouldBe HandlerOutcome.Done
      store.answers(VoterFamily.Metacritic).titled("Dune").answered.map(_.size) shouldBe Some(1)
      remembered.outcome(dune) shouldBe Some(QuestionMemory.Outcome.Answered)
    }
  }

  // Read once (CLAUDE.md): a task is one unit of work, its due check and the marker of its failure one instant. With a clock
  // moving a day on every read, a task reading twice would mark the failure a day after it checked the wait.
  it should "read the clock once a task: the wait it checks and the failure it marks are one instant" in {
    val started = clock.instant()
    val moving  = new MutableClock(started).movingEachReadBy(java.time.Duration.ofDays(1))
    val dune    = Question.Family(VoterFamily.Metacritic, "title|Dune")
    val failing = new FamilySource {
      val family: VoterFamily = VoterFamily.Metacritic
      def titled(text: String): Seq[SourceHit]     = throw new HttpStatusException(503, "GET", "https://www.metacritic.com/search/x", None)
      def directedBy(name: String): Seq[SourceHit] = Nil
      def record(id: String): Option[SourceRecord] = None
    }
    val memory  = newMemory()
    val handler = AgreementAskers.over(world(), moving)(sources = Map(VoterFamily.Metacritic -> failing), memory = memory)
    val before  = moving.readCount
    handler.handle(AgreementAskers.task(dune)()) shouldBe HandlerOutcome.Done
    moving.readCount - before shouldBe 1
    val expected = newMemory()
    expected.failed(Seq(dune), started, Some("www.metacritic.com"))
    thePoint {
      memory.outcome(dune) shouldBe expected.outcome(dune)
    }
  }

  "the agreement's questions" should "report each enqueue's result and each question's outcome" in {
    val metrics  = new RecordedQuestionMetrics
    val queue = new InMemoryTaskQueue
    AgreementQuestions.enqueue(queue, Set(Question.Family(VoterFamily.Imdb, "title|Klondike"), Question.Find(ImdbId("tt1"))), newMemory(), clock.instant(), metrics)
    AgreementQuestions.enqueue(queue, Set(Question.Family(VoterFamily.Imdb, "title|Klondike")), newMemory(), clock.instant(), metrics)
    metrics.enqueues.toSeq shouldBe Seq("imdb" -> true, "tmdb-find" -> true, "imdb" -> false)
    val store = world()
    val handler = asker(store, Map(VoterFamily.Imdb -> new Answering(VoterFamily.Imdb),
      VoterFamily.Metacritic -> new Answering(VoterFamily.Metacritic, Some(new HttpStatusException(503, "GET", "https://www.metacritic.com/x", None))),
      VoterFamily.Filmweb -> new Answering(VoterFamily.Filmweb, Some(new HttpStatusException(404, "GET", "https://www.filmweb.pl/x", None))),
      VoterFamily.RottenTomatoes -> new Answering(VoterFamily.RottenTomatoes, Some(new CircuitOpenException("www.rottentomatoes.com", 60000L)))),
      metrics = metrics)
    handler.handle(task(VoterFamily.Imdb, "title|Klondike")); handler.handle(task(VoterFamily.Imdb, "title|Klondike"))
    handler.handle(task(VoterFamily.Metacritic, "title|Dune")); handler.handle(task(VoterFamily.Filmweb, "title|Dune"))
    handler.handle(task(VoterFamily.RottenTomatoes, "title|Dune"))
    val finds = AgreementAskers.over(store, clock)(find = id => if (id == ImdbId("tt2")) throw new CircuitOpenException("api.themoviedb.org", 60000L) else
      if (id == ImdbId("tt3")) throw new java.io.IOException("reset") else (), metrics = metrics)
    Seq("tt1", "tt2", "tt3").foreach(id => finds.handle(AgreementAskers.task(Question.Find(ImdbId(id)))()))
    thePoint {
      metrics.outcomes.toSeq shouldBe Seq("imdb" -> "answered", "imdb" -> "fresh", "metacritic" -> "failed", "filmweb" -> "nothing",
        "rt" -> "deferred", "tmdb-find" -> "answered", "tmdb-find" -> "deferred", "tmdb-find" -> "failed")
    }
  }

  "a find's handler" should "ask TMDB about the agreed IMDb id and ask for a projection" in {
    val found = new java.util.concurrent.ConcurrentLinkedQueue[String]; val projections = new AtomicInteger
    thePoint {
      AgreementAskers.over(world(), clock)(find = id => { found.add(id.value); () }, filed = () => { projections.incrementAndGet(); () })
        .handle(AgreementAskers.task(Question.Find(ImdbId("tt16315948")))()) shouldBe HandlerOutcome.Done
      (found.toArray.toSeq, projections.get) shouldBe ((Seq("tt16315948"), 1))
    }
  }

  "a record the broadcast take waits on" should "be queued once, read again through TMDB, and ask for a projection" in {
    val queue = new InMemoryTaskQueue
    val metrics = new RecordedQuestionMetrics
    AgreementQuestions.enqueue(queue, Set(Question.Record(TmdbId(1703624))), newMemory(), clock.instant(), metrics)
    AgreementQuestions.enqueue(queue, Set(Question.Record(TmdbId(1703624))), newMemory(), clock.instant(), metrics)
    queue.monitor().counts.values.sum shouldBe 1
    val task = queue.claim(WorkerId("w1"), scala.concurrent.duration.Duration(1, "minute"), clock.instant()).get
    val reread = scala.collection.mutable.Buffer.empty[Int]; val projections = new AtomicInteger
    thePoint {
      AgreementAskers.over(world(), clock)(reread = film => { reread += film.value; () }, filed = () => { projections.incrementAndGet(); () }, metrics = metrics)
        .handle(task) shouldBe HandlerOutcome.Done
      (reread.toSeq, projections.get) shouldBe ((Seq(1703624), 1))
      metrics.enqueues.toSeq shouldBe Seq("tmdb-record" -> true, "tmdb-record" -> false)
      metrics.outcomes.toSeq shouldBe Seq("tmdb-record" -> AgreementQuestionMetrics.Answered)
    }
  }

  // the four task types AskQuestion replaced, retired: a task of one still queued is completed, never handed back
  // unhandled, and asks nothing -- the stage asks what it still wants as an AskQuestion
  "a task of a type before AskQuestion" should "be completed unasked" in {
    val store = world()
    val found = scala.collection.mutable.Buffer.empty[ImdbId]; val reread = scala.collection.mutable.Buffer.empty[TmdbId]
    val catalogue = new CatalogueAnswerStore(store, clock, Nil)
    val mapped = scala.collection.mutable.Buffer.empty[Seq[CatalogueId]]
    val old = AgreementAskers.over(store, clock)(sources = Map(VoterFamily.Imdb -> new Answering(VoterFamily.Imdb)),
      find = id => { found += id; () }, reread = film => { reread += film; () }, catalogue = catalogue,
      mapping = ids => { mapped += ids; Map.empty }).retired.map(handler => handler.taskType -> handler).toMap
    old.keySet shouldBe Set(TaskType.AgreementQuestion, TaskType.AgreementFind, TaskType.AgreementPoster, TaskType.AgreementCatalogue)
    def asked(taskType: TaskType, payload: (String, String)*) = old(taskType).handle(Task("t", taskType, "old", payload.toMap, 1))
    thePoint {
      asked(TaskType.AgreementQuestion, "family" -> "imdb", "question" -> "title|Klondike") shouldBe HandlerOutcome.Done
      asked(TaskType.AgreementFind, "imdbId" -> "tt16315948") shouldBe HandlerOutcome.Done
      asked(TaskType.AgreementFind, "tmdbRecord" -> "1703624") shouldBe HandlerOutcome.Done
      asked(TaskType.AgreementCatalogue, "source" -> "webedia", "ids" -> "1,2") shouldBe HandlerOutcome.Done
      (store.answers(VoterFamily.Imdb).titled("Klondike").answered, found.toSeq, reread.toSeq, mapped.toSeq) shouldBe ((None, Nil, Nil, Nil))
    }
  }
}
