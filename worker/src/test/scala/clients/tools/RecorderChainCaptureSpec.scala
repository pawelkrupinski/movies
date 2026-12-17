package clients.tools

import clients.tools.ScriptedByUrlHttpFetch
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{FallbackHttpFetch, HttpFetch}

import settings.FixtureRoot

import java.io.File
import java.nio.file.{Files, Path}
import tools.ThePoint.thePoint

/**
 * Guards `RecordAllDataToFixture`'s capture of the paid-egress cinemas (Multikino,
 * Kino Kameralne / biletyna, flicks / Cineworld, Vue). Those sit behind a WAF that blocks our datacenter
 * IP, so they're fetched through a residential proxy → `direct` chain whose
 * proxy leg tunnels through its OWN clients. A `RecordingHttpFetch` wired as the
 * chain's inner `direct` fallback therefore never sees a proxy-served response —
 * the scrape succeeds but the corpus silently lacks every `www.multikino.pl`
 * fixture. The recorder fixes this by wrapping the WHOLE chain in recording.
 *
 * Both halves are pinned here with a hermetic stand-in for the proxy leg (a
 * fetch that returns a body without delegating to `direct`) — no network, no
 * proxy credentials needed.
 */
class RecorderChainCaptureSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val temporaryRoot: Path = _root_.tools.TempDirectories.create("recorder-chain-capture-spec")
  private val root                 = FixtureRoot(temporaryRoot)
  // The recorder script's wiring, built for this spec — forcing its lazy fetches builds the chains only
  // (no Mongo, no network, no `run()`) — over an empty configuration, so nothing the process sets reaches it.
  private lazy val recordingWiring = new RecordAllDataToFixture(new _root_.settings.ProcessConfiguration(_root_.tools.Env.of()), fixtureRoot = root)
  private val MultikinoFilmsUrl =
    "https://www.multikino.pl/api/microservice/showings/cinemas/0011/films"

  /** Stand-in for the proxy leg: serves `body` for any URL without consulting a
   *  fallback — the same shape as a proxy tunnel that succeeds. */
  private def proxyServing(body: String): HttpFetch = new ScriptedByUrlHttpFetch(_ => body)

  private def filmsFixture(directory: String): File =
    temporaryRoot.resolve(s"$directory/www.multikino.pl/api/microservice/showings/cinemas/0011/films").toFile

  "Recording wired as the chain's inner `direct` fallback (the old wiring)" should
    "miss a proxy-served response — the bug this fix closes" in {
    val recorderAsDirect = new RecordingHttpFetch(
      "inner-direct", proxyServing("unused"), root = root)
    // The proxy serves first, so the `direct` recorder is never consulted.
    val chain = new FallbackHttpFetch(Seq(
      "proxy"  -> proxyServing("films-json-from-proxy"),
      "direct" -> recorderAsDirect), _root_.tools.SpecStopwatch.Frozen)

    thePoint {
      chain.get(MultikinoFilmsUrl) shouldBe "films-json-from-proxy"
      filmsFixture("inner-direct").exists shouldBe false
    }
  }

  "Recording wrapped around the whole chain (the new wiring)" should
    "capture the proxy-served response keyed by the target URL" in {
    val chain: HttpFetch = new FallbackHttpFetch(Seq(
      "proxy"  -> proxyServing("films-json-from-proxy"),
      "direct" -> proxyServing("unused")), _root_.tools.SpecStopwatch.Frozen)
    // Compiles only because RecordingHttpFetch's delegate was widened from
    // RealHttpFetch to HttpFetch — the change that lets the recorder wrap the
    // proxy chain at all.
    val recorder = new RecordingHttpFetch("outer", chain, root = root)

    recorder.get(MultikinoFilmsUrl) shouldBe "films-json-from-proxy"
    val f = filmsFixture("outer")
    thePoint {
      f.exists shouldBe true
      new String(Files.readAllBytes(f.toPath), "UTF-8") shouldBe "films-json-from-proxy"
    }
  }

  "The recorder's wiring" should
    "wrap the Multikino and biletyna chains in recording from the OUTSIDE" in {
    // The actual fix: these must be RecordingHttpFetch (recording the whole
    // proxy chain), not a bare FallbackHttpFetch with recording buried inside as
    // `direct`. Forcing these lazy vals builds the chains only — no Mongo, no
    // network, no `main()`.
    thePoint {
      recordingWiring.multikinoFetch shouldBe a[RecordingHttpFetch]
      recordingWiring.biletynaFetch  shouldBe a[RecordingHttpFetch]
    }
  }

  it should "fetch the flicks / Cineworld and Vue routes through the residential proxy, recorded from the OUTSIDE" in {
    // Record scrape fixtures #2238: the recorder left `flicksFetch` on the direct leg, so every
    // Cineworld detail request 403'd from the runner's IP. The `.invalid` host makes the old
    // direct wiring fail at DNS rather than reach a real origin.
    val wiring = new RecordAllDataToFixture(
      new _root_.settings.ProcessConfiguration(_root_.tools.Env.of("KINOWO_FIXTURE_DIR" -> "proxied-routes")),
      (_, _) => Some(IndexedSeq(proxyServing("detail-json-from-proxy"))), fixtureRoot = root)
    val detailUrl = "https://cineworld.invalid/api/gatsby-source-boxofficeapi/movies?ids=HO00012345"
    thePoint {
      wiring.flicksFetch.get(detailUrl) shouldBe "detail-json-from-proxy"
      wiring.vueFetch.get(detailUrl) shouldBe "detail-json-from-proxy"
      wiring.flicksFetch shouldBe a[RecordingHttpFetch]
      wiring.vueFetch shouldBe a[RecordingHttpFetch]
    }
  }

  /** A leg that counts what reaches it and serves `body`, or fails like a dead tunnel. */
  private final class Leg(body: Option[String], val calls: java.util.concurrent.atomic.AtomicInteger = new java.util.concurrent.atomic.AtomicInteger)
      extends ScriptedByUrlHttpFetch(_ => {
        calls.incrementAndGet()
        body.getOrElse(throw new java.io.IOException("proxy: Tunnel failed, got: 503"))
      })

  "The recorder's paid-egress chain" should "be `direct` alone when there is no residential proxy" in {
    val direct = new Leg(Some("from-direct"))
    thePoint {
      _root_.tools.ProxyChain.paidEgressChain(None, direct, _root_.tools.SpecClock.Pinned, _root_.tools.SpecStopwatch.Frozen) should be theSameInstanceAs direct
    }
  }

  it should "ask the proxy first and leave `direct` unasked when the proxy answers" in {
    val proxy  = new Leg(Some("from-proxy"))
    val direct = new Leg(Some("from-direct"))
    thePoint {
      _root_.tools.ProxyChain.paidEgressChain(Some(IndexedSeq(proxy)), direct, _root_.tools.SpecClock.Pinned, _root_.tools.SpecStopwatch.Frozen)
        .get(MultikinoFilmsUrl) shouldBe "from-proxy"
      direct.calls.get shouldBe 0
    }
  }

  it should "fall straight back to `direct` behind a proxy that failed" in {
    val direct = new Leg(Some("from-direct"))
    thePoint {
      _root_.tools.ProxyChain.paidEgressChain(Some(IndexedSeq(new Leg(None))), direct, _root_.tools.SpecClock.Pinned, _root_.tools.SpecStopwatch.Frozen)
        .get(MultikinoFilmsUrl) shouldBe "from-direct"
      direct.calls.get shouldBe 1
    }
  }

  "The recorder's capture directory" should
    "default to `today` (the daily artifact directory), overridable via KINOWO_FIXTURE_DIR" in {
    // No KINOWO_FIXTURE_DIR in the test env → the dateless `today` directory the daily
    // country-fixture job + local sync key off (refresh-fixtures.yml overrides
    // it to a dd-MM-yyyy directory). Pins that the recorder no longer hard-codes a
    // date literal a workflow must sed.
    thePoint {
      recordingWiring.captureDate shouldBe "today"
    }
  }

  it should "build httpFetch's fixture tree under that directory (init-order safe)" in {
    // Regression: when captureDate was a runtime `val`, httpFetch (a lazy val
    // forced during super-construction) captured it as null → the corpus went to
    // `test/resources/fixtures/null` while only CAPTURE_DATE landed in `today`
    // (the 323-byte artifact). The lazy val caches that, so this asserts the
    // cached instance is keyed off the right directory.
    thePoint {
      recordingWiring.httpFetch
        .asInstanceOf[RecordingHttpFetch].fixtureRoot shouldBe root.of("today")
    }
  }

  "The captures" should "leave nothing under the repository's checked-in fixtures directory" in {
    thePoint {
      Files.exists(FixtureRoot.RepositoryRelative.value.resolve("recorder-chain-capture-spec")) shouldBe false
    }
  }

  override def afterAll(): Unit = {
    _root_.tools.TempDirectories.delete(temporaryRoot)
    super.afterAll()
  }
}
