package tools

import play.api.libs.json.JsObject
import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import java.util.concurrent.ForkJoinPool

/** A JSON read answered with a page through a detail cache or a memo wrapping a [[FallbackHttpFetch]] is still counted on the
 *  leg that answered it: the cache keeps the reply's `answeredBy`, on the read that fetched and on every read it replays. */
class CachedUnexpectedContentSpec extends AnyFlatSpec with Matchers {

  private val ocineDetail = "https://tickets.ocinegirona.es/api/v1/pelicula/11260?lang=es"

  private def chain(seen: mutable.ListBuffer[String]) =
    new FallbackHttpFetch(
      Seq("proxy" -> new HttpTelemetry(new FakeHttpFetch("ocine-html-shell"), new OutcomeCounting((o: String) => { seen += s"proxy:$o"; () }))),
      new Stopwatch(() => 0L))

  private def readTwice(fetch: HttpFetch): Unit =
    (1 to 2).foreach(_ => HttpRead.json(fetch, ocineDetail)((o: JsObject) => ReadOutcome.Answered(o)) shouldBe a [ReadOutcome.Failed])

  private val unexpectedTwice = List.fill(2)("proxy:" + HttpOutcome.UnexpectedContent)

  "CachingDetailFetch" should "count the unexpected content on the leg that answered, fetched or replayed" in {
    val seen = mutable.ListBuffer.empty[String]
    readTwice(new CachingDetailFetch(chain(seen), maintenance = ForkJoinPool.commonPool()))
    seen.toList.filter(_.endsWith(HttpOutcome.UnexpectedContent.toString)) shouldBe unexpectedTwice
  }

  "MemoizedHttpFetch" should "count the unexpected content on the leg that answered, fetched or replayed" in {
    val seen = mutable.ListBuffer.empty[String]
    readTwice(new MemoizedHttpFetch(chain(seen)))
    seen.toList.filter(_.endsWith(HttpOutcome.UnexpectedContent.toString)) shouldBe unexpectedTwice
  }

  "CachingDetailFetch" should "share one metadata value across entries, not copy it per entry" in {
    val fetch = new CachingDetailFetch(new FallbackHttpFetch(Seq("proxy" -> new clients.tools.ConstantHttpFetch("page")),
      new Stopwatch(() => 0L)), maintenance = ForkJoinPool.commonPool())
    Seq("https://x.test/a", "https://x.test/b").foreach(fetch.getReply(_, Map.empty)) // fetch and remember each
    val a = fetch.getReply("https://x.test/a", Map.empty); val b = fetch.getReply("https://x.test/b", Map.empty) // replayed from memory
    a.answeredBy shouldBe List("proxy")
    a.answeredBy should be theSameInstanceAs b.answeredBy
  }
}
