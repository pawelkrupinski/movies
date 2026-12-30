package services.identity
package adapters

import java.util.concurrent.atomic.AtomicReference
import services.agreementasks.{AgreementQuestions, FailedAskHost, FamilySource}
import services.tmdb.{FamilyAnswerStore, HostRecovery, InMemoryTmdbDocuments, QuestionMemory}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.{SourceHit, SourceRecord}
import services.identity.vocabulary.VoterFamily
import services.tasks.{HandlerOutcome, InMemoryTaskQueue}
import tools.HostCircuitBreakerHttpFetch.Transition
import tools.{CircuitOpenException, HostCircuitBreakerHttpFetch, HttpStatusException, MutableClock, SpecTimeouts}

import java.time.{Duration, Instant}
import scala.concurrent.duration.*
import services.identity.vocabulary.Question
import ratchets.testsupport.ThePoint.thePoint

/** A host that is back has the identity questions that failed against it asked again at once, not after their failure
 *  wait (the owner, 2026-10-24): an open breaker closing, or an answer after a run of failures that never opened it. */
class HostRecoverySpec extends AnyFlatSpec with Matchers {
  private val imdbHost = "v3.sg.media-imdb.com"
  private val wikiHost = "query.wikidata.org"
  private val imdb     = Question.Family(VoterFamily.Imdb, "title|Lalka")
  private val wiki     = Question.Family(VoterFamily.Wiki, "title|Lalka")
  private val imdbUrl  = s"https://$imdbHost/suggestion/l/lalka.json"

  private class World {
    val clock  = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val queue  = new InMemoryTaskQueue
    var open: Set[Question] = Set(imdb, wiki)
    var fills  = 0
    val filledAt = scala.collection.mutable.Buffer.empty[Instant]
    val said   = scala.collection.mutable.Buffer.empty[String]
    val recovery = new HostRecovery(memory, () => open, (questions, now) => AgreementQuestions.enqueue(queue, questions, memory, now), at => { fills += 1; filledAt += at }, clock,
      line => { said += line; () })
    def queued: Long = queue.monitor().counts.values.sum
    /** Each open question asked and failed against its host, as the asker records it. */
    def failedAgainstHosts(): Unit = {
      memory.failed(Seq(imdb), clock.instant(), FailedAskHost.of(new HttpStatusException(503, "GET", imdbUrl, None)))
      memory.failed(Seq(wiki), clock.instant(), Some(wikiHost))
    }
  }

  private final class Switching(
      val respond: AtomicReference[String => String] = new AtomicReference[String => String](url => throw new HttpStatusException(503, "GET", url, None)))
      extends clients.tools.AnyMethodByUrlHttpFetch(url => respond.get.apply(url))

  /** A fetch whose every request times out, as a dead connection does: no status, no host in the failure. */
  private def timingOut(): Switching = {
    val fetch = new Switching
    fetch.respond.set(_ => throw new java.net.http.HttpTimeoutException("request timed out"))
    fetch
  }

  /** The agreement asker over `world`'s memory, IMDb its one source: `search` is what its title search does. */
  private def imdbAsker(world: World)(search: => Seq[SourceHit]) = {
    val source = new FamilySource {
      val family: VoterFamily = VoterFamily.Imdb
      def titled(text: String): Seq[SourceHit] = search
      def directedBy(name: String): Seq[SourceHit] = Nil
      def record(id: String): Option[SourceRecord] = None
    }
    AgreementAskers.over(new FamilyAnswerStore(new InMemoryTmdbDocuments, world.clock, feed = new services.tmdb.FiledAnswerFeed), world.clock)(
      sources = Map(VoterFamily.Imdb -> source), memory = world.memory)
  }

  "a host back" should "queue again, at once, the open questions whose last ask failed against it, and ask for a fill round" in {
    val world = new World
    world.failedAgainstHosts()
    world.memory.due(world.open, world.clock.instant()) shouldBe empty                            // inside their failure wait
    world.clock.advance(Duration.ofSeconds(90))
    thePoint {
      world.recovery.recovered(imdbHost) shouldBe Set(imdb)
      world.queued shouldBe 1
      world.memory.due(world.open, world.clock.instant()) shouldBe Set(imdb)                        // Wikidata's failure still waits
      world.fills shouldBe 1
      world.said.toSeq shouldBe Seq(s"$imdbHost back: 1 questions asked again")
    }
  }

  // Read once (CLAUDE.md): the recovery reads the clock once; the questions asked again and the fill round both get that instant.
  it should "read the clock once, and ask the fill round at the instant the questions were queued" in {
    val world = new World
    world.failedAgainstHosts()
    world.clock.advance(Duration.ofSeconds(90))
    val moving = world.clock.movingEachReadBy(Duration.ofDays(1))
    val before = moving.readCount
    val askedAt = scala.collection.mutable.Buffer.empty[Instant]
    val recovery = new HostRecovery(world.memory, () => world.open, (_, at) => askedAt += at, at => world.filledAt += at, moving, _ => ())
    recovery.recovered(imdbHost)
    moving.readCount - before shouldBe 1
    world.filledAt.toSeq shouldBe askedAt.toSeq
  }

  it should "queue nothing a host other than the one back failed, nor a question no longer open" in {
    val world = new World
    world.failedAgainstHosts()
    world.open = Set(wiki)
    world.recovery.recovered(imdbHost) shouldBe empty
    world.queued shouldBe 0
  }

  "the enrichment breaker" should "release a host's questions when it closes after an outage, and on an answer after failures that never opened it" in {
    val world    = new World
    val delegate = new Switching
    val breaker  = new HostCircuitBreakerHttpFetch(delegate, failureThreshold = 4, openDuration = 60.seconds, clock = world.clock,
      onTransition = world.recovery.heard)
    (1 to 4).foreach(page => a[HttpStatusException] should be thrownBy breaker.get(s"$imdbUrl?page=$page")) // a server error counts once a page
    world.failedAgainstHosts()
    a[CircuitOpenException] should be thrownBy breaker.get(imdbUrl)
    world.queued shouldBe 0                                                // opening releases nothing
    world.clock.advance(Duration.ofSeconds(61))
    delegate.respond.set(_ => "{}")
    breaker.get(imdbUrl) shouldBe "{}"
    world.queued shouldBe 1

    val wikiUrl = s"https://$wikiHost/sparql"
    delegate.respond.set(url => throw new HttpStatusException(503, "GET", url, None))
    (1 to QuestionMemory.MinOutageReads).foreach(page => a[HttpStatusException] should be thrownBy breaker.get(s"$wikiUrl?page=$page"))
    delegate.respond.set(_ => "{}")
    thePoint {
      breaker.get(wikiUrl) shouldBe "{}"
      world.queued shouldBe 2
    }
  }

  it should "hold a question's backoff when its host answers after fewer failures than an outage takes" in {
    HostRecovery.recovers(Transition.Answered(QuestionMemory.MinOutageReads - 1)) shouldBe false
    HostRecovery.recovers(Transition.Opened) shouldBe false
    HostRecovery.recovers(Transition.Closed) shouldBe true
  }

  // A timeout, a refused connection, names no host: the ask's failure is marked against the host it requested, which the
  // breaker notes as the request goes out, so the host's recovery releases it like any other.
  "a timed-out ask" should "be marked against the host it went to, and asked again when that host is back" in {
    val world   = new World
    val timeout = timingOut()
    val breaker = new HostCircuitBreakerHttpFetch(timeout, failureThreshold = 4, openDuration = 60.seconds, clock = world.clock,
      onTransition = world.recovery.heard)
    val asker = imdbAsker(world)(search = { breaker.get(imdbUrl); Nil })
    asker.handle(AgreementAskers.task(imdb)()) shouldBe HandlerOutcome.Done
    world.memory.outcome(imdb).collect { case QuestionMemory.Outcome.Failed(1, _, host) => host } shouldBe Some(Some(imdbHost))
    world.open = Set(imdb)
    (1 to 2).foreach(_ => a[java.net.http.HttpTimeoutException] should be thrownBy breaker.get(imdbUrl))
    timeout.respond.set(_ => "{}")
    thePoint {
      breaker.get(imdbUrl) shouldBe "{}"                                     // answered after 3 failures in a row: back
      world.queued shouldBe 1
      world.memory.due(Set[Question](imdb), world.clock.instant()) shouldBe Set(imdb)
    }
  }

  // The host rides on the failure, not on the asking thread: a source whose request runs on a pool thread of its own
  // (a fan-out, an async read) still has its timed-out ask marked against the host it went to.
  "a timed-out ask whose request ran on another thread" should "be marked against the host it went to" in {
    val world   = new World
    val timeout = timingOut()
    val breaker = new HostCircuitBreakerHttpFetch(timeout, failureThreshold = 4, openDuration = 60.seconds, clock = world.clock)
    val pool    = java.util.concurrent.Executors.newSingleThreadExecutor()
    val asker = imdbAsker(world)(search =
      try { pool.submit(() => breaker.get(imdbUrl)).get(); Nil }
      catch { case e: java.util.concurrent.ExecutionException => throw e.getCause })
    try asker.handle(AgreementAskers.task(imdb)()) shouldBe HandlerOutcome.Done
    finally { pool.shutdown(); pool.awaitTermination(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) }
    thePoint {
      world.memory.outcome(imdb).collect { case QuestionMemory.Outcome.Failed(1, _, host) => host } shouldBe Some(Some(imdbHost))
    }
  }

  // Read once (CLAUDE.md): a recovery is one unit of work, the marker it writes and the questions it queues one instant.
  "a host's recovery" should "read the clock once" in {
    val world = new World
    world.failedAgainstHosts()
    world.clock.movingEachReadBy(Duration.ofDays(1))
    val before = world.clock.readCount
    world.recovery.recovered(imdbHost) shouldBe Set(imdb)
    world.clock.readCount - before shouldBe 1
    world.queued shouldBe 1
  }

  "the host of a failed ask" should "be the one its failure names, through any wrapping, else the one it requested" in {
    FailedAskHost.of(new java.util.concurrent.CompletionException(new HttpStatusException(503, "GET", imdbUrl, None)),
      Some(wikiHost)) shouldBe Some(imdbHost)
    FailedAskHost.of(new CircuitOpenException("Query.Wikidata.org", 1000L), None) shouldBe Some(wikiHost)
    FailedAskHost.of(new java.net.ConnectException("refused"), Some(wikiHost)) shouldBe Some(wikiHost)
    FailedAskHost.of(new java.net.ConnectException("refused"), None) shouldBe None
  }

  // ERROR: the host is back and its failed questions stay unasked until the next failure (WorkerErrorLogRate counts this line).
  "a recovery whose asking again threw" should "be logged at ERROR with the country and host, not thrown" in {
    val world = new World
    val broken = new HostRecovery(world.memory, () => throw new IllegalStateException("queue down"), (_, _) => (), _ => (), world.clock)
    val errors = _root_.tools.LogCapture.errorsThisThread(classOf[HostRecovery].getName) {
      broken.heardOrLogged(imdbHost, Transition.Closed, "pl")
    }
    thePoint {
      errors shouldBe Seq(s"[pl] identity questions: $imdbHost back, but asking again failed")
    }
  }
}
