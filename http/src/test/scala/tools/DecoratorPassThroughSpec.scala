package tools

import clients.tools.ConstantHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.IOException
import java.util.concurrent.{CompletableFuture, CompletionException}
import scala.collection.mutable
import scala.concurrent.duration.*

/** The paths the decorators take when they have nothing of their own to do: a request naming no host, an async read,
 *  a note no sink ends, and the leaves that refuse what they never serve. */
class DecoratorPassThroughSpec extends AnyFlatSpec with Matchers {

  private final class Watched extends HttpTelemetry.Sink {
    val ended    = mutable.ListBuffer.empty[Option[Throwable]]
    val noted    = mutable.ListBuffer.empty[String]
    var endsNote = false
    def watch(url: String): Option[HttpTelemetry.Request] = Some[HttpTelemetry.Request](failure => { ended += failure; () })
    def noteUnexpectedContent(url: String): Boolean = { noted += url; endsNote }
  }

  private object Unwatched extends HttpTelemetry.Sink {
    def watch(url: String): Option[HttpTelemetry.Request] = None
    def noteUnexpectedContent(url: String): Boolean = false
  }

  private final class NoteCounting extends ConstantHttpFetch("body") {
    val heard = mutable.ListBuffer.empty[String]
    override def noteUnexpectedContent(url: String, answeredBy: List[String]): Unit = { heard += url; () }
  }

  "an async read through telemetry" should "tell the sink how it ended, a failure unwrapped from its future" in {
    val sink = new Watched
    val telemetry = new HttpTelemetry(new ConstantHttpFetch("page"), sink)
    telemetry.getAsync("https://a.test/x").get() shouldBe "page"
    val refused = new IOException("refused")
    val failing = new HttpTelemetry(new ConstantHttpFetch("") { override def getAsync(url: String) = CompletableFuture.failedFuture(new CompletionException(refused)) }, sink)
    (the[CompletionException] thrownBy failing.getAsync("https://a.test/y").join()).getCause shouldBe refused
    sink.ended.toList shouldBe List(None, Some(refused))
  }

  it should "answer an async read the sink does not watch, as its delegate did" in {
    new HttpTelemetry(new ConstantHttpFetch("page"), Unwatched).getAsync("https://a.test/x").get() shouldBe "page"
  }

  "a note of unexpected content" should "stop at the sink that ends it, and pass on to the delegate otherwise" in {
    val sink = new Watched
    val delegate = new NoteCounting
    val telemetry = new HttpTelemetry(delegate, sink)
    sink.endsNote = true
    telemetry.noteUnexpectedContent("https://a.test/ends", Nil)
    sink.endsNote = false
    telemetry.noteUnexpectedContent("https://a.test/passes", Nil)
    sink.noted.toList shouldBe List("https://a.test/ends", "https://a.test/passes")
    delegate.heard.toList shouldBe List("https://a.test/passes")
  }

  "a request naming no host" should "reach the delegate of a per-host decorator untouched, sync or async" in {
    val breaker = new HostCircuitBreakerHttpFetch(new ConstantHttpFetch("page"), failureThreshold = 4, openDuration = 60.seconds, clock = java.time.Clock.fixed(java.time.Instant.parse("2027-01-01T00:00:00Z"), java.time.ZoneOffset.UTC))
    breaker.get("not a url") shouldBe "page"
    breaker.getAsync("not a url").get() shouldBe "page"
  }

  "a sticky shard fetch" should "read asynchronously from the shard that owns the url" in {
    val fetch = new StickyShardHttpFetch(IndexedSeq(new ConstantHttpFetch("a"), new ConstantHttpFetch("b")))
    fetch.getAsync("https://a.test/x").get() shouldBe fetch.get("https://a.test/x")
  }

  "a get-only fetch" should "refuse a post, naming the url" in {
    val getOnly = new GetOnlyHttpFetch { def get(url: String): String = "page" }
    the[UnsupportedOperationException] thrownBy getOnly.post("https://a.test/q", "{}", "application/json") should
      have message "GetOnlyHttpFetch does not implement post (url=https://a.test/q)"
  }

  "the stored-only fetch" should "refuse a post as it refuses a get: no page is stored" in {
    (the[PageNotStored] thrownBy StoredOnlyFetch.post("https://a.test/q", "{}", "application/json")).url shouldBe "https://a.test/q"
  }

  "a fallback chain" should "tell only the leg named as having answered, and nobody when none is named" in {
    val leg = new NoteCounting
    val chain = new FallbackHttpFetch(Seq("only" -> leg), new Stopwatch(() => 0L))
    chain.noteUnexpectedContent("https://a.test/x", Nil)
    chain.noteUnexpectedContent("https://a.test/x", List("only"))
    leg.heard.toList shouldBe List("https://a.test/x")
  }
}
