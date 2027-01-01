package integration

import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.LoneElement.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.fallback.{FallbackState, MongoFallbackStore}

import java.time.Instant

/**
 * The Filmweb-fallback store's mirror against real MongoDB. A boot hydrate that FAILED left the
 * mirror empty and every read answered "no cinema is on fallback": the scraper rebuilt each state
 * from nothing and wrote it over the stored one, losing its failure streak, its history and
 * whether it had already paged. A read now hydrates again, or throws.
 */
class FallbackStoreHydrateIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private val isolated = tools.IsolatedMongoDatabase.open(mongoTarget, "fallback-hydrate")
  // Nothing listens on port 1: every read fails once server selection gives up.
  private val unreachable = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")

  override protected def afterAll(): Unit = try { unreachable.close(); isolated.drop() } finally super.afterAll()

  "MongoFallbackStore" should "read back a stored state through a fresh store's hydrate" in {
    val at    = Instant.parse("2026-10-01T00:00:00Z")
    val state = FallbackState(cinema = "Kino Test", active = true, fallbackSource = "Filmweb", fallbackRef = None,
      since = Some(at), lastReason = None, consecutiveFailures = 2, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
      updatedAt = at, history = Nil)
    new MongoFallbackStore(Some(isolated.database), _root_.tools.Stopwatch.System).put(state)
    new MongoFallbackStore(Some(isolated.database), _root_.tools.Stopwatch.System).get("Kino Test").map(_.active) shouldBe Some(true)
  }

  it should "throw, not answer 'not on fallback', while its hydrate cannot read the collection" in {
    val blind = new MongoFallbackStore(Some(unreachable.getDatabase("fallback-hydrate")), _root_.tools.Stopwatch.System)
    an[IllegalStateException] should be thrownBy blind.get("Kino Test")
    an[IllegalStateException] should be thrownBy blind.findAll()
  }

  // Paced on a monotonic ticker, not the wiring's clock: a harness's pinned clock never let a failed
  // hydrate come due again.
  it should "throw at once between hydrate retries, and retry once the monotonic ticker has moved on" in {
    val ticks = new java.util.concurrent.atomic.AtomicLong(0L)
    val blind = new MongoFallbackStore(Some(unreachable.getDatabase("fallback-hydrate")), new _root_.tools.Stopwatch(() => ticks.get()))
    (1 to 5).foreach(_ => an[IllegalStateException] should be thrownBy blind.get("Kino Test"))
    blind.hydrateAttempts shouldBe 1
    ticks.addAndGet(MongoFallbackStore.HydrateRetry.toNanos)
    an[IllegalStateException] should be thrownBy blind.findAll()
    blind.hydrateAttempts shouldBe 2
  }

  it should "list every stored state through a fresh store's hydrate" in {
    val at = Instant.parse("2026-10-02T00:00:00Z")
    def state(cinema: String) = FallbackState(cinema = cinema, active = false, fallbackSource = "Filmweb", fallbackRef = None,
      since = None, lastReason = None, consecutiveFailures = 0, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
      updatedAt = at, history = Nil)
    val writer = new MongoFallbackStore(Some(isolated.database), _root_.tools.Stopwatch.System, "fallback-list")
    Seq("Kino A", "Kino B").foreach(cinema => writer.put(state(cinema)))
    new MongoFallbackStore(Some(isolated.database), _root_.tools.Stopwatch.System, "fallback-list")
      .findAll().map(_.cinema).sorted shouldBe Seq("Kino A", "Kino B")
  }

  // Someone acts on this line: the mirror holds the state, so this pod and Mongo disagree until a restart.
  it should "log at ERROR a write Mongo refused, and keep the state in its mirror" in {
    val at    = Instant.parse("2026-10-03T00:00:00Z")
    val blind = new MongoFallbackStore(Some(unreachable.getDatabase("fallback-hydrate")), _root_.tools.Stopwatch.System)
    val lines = _root_.tools.LogCapture.errors("services.fallback.MongoFallbackStore") {
      blind.put(FallbackState(cinema = "Kino Test", active = true, fallbackSource = "Filmweb", fallbackRef = None,
        since = Some(at), lastReason = None, consecutiveFailures = 1, lastPrimaryProbeAt = None, nextPrimaryProbeAt = None,
        updatedAt = at, history = Nil))
    }
    lines.loneElement should startWith ("Filmweb-fallback write failed for Kino Test: ")
  }
}
