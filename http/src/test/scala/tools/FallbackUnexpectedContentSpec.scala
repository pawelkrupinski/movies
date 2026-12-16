package tools

import play.api.libs.json.JsObject
import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

/** A JSON read through a [[FallbackHttpFetch]] that was answered with a page is counted on the leg that answered it. */
class FallbackUnexpectedContentSpec extends AnyFlatSpec with Matchers {

  private val ocineDetail = "https://tickets.ocinegirona.es/api/v1/pelicula/11260?lang=es"

  private class Leg(name: String, fetch: => HttpFetch, seen: mutable.ListBuffer[String]) {
    val counted = new HttpTelemetry(new HttpFetchBy(() => fetch), new OutcomeCounting((o: String) => { seen += s"$name:$o"; () }))
  }

  /** Defers to a fetch that may throw, so a leg can be a failing one. */
  private class HttpFetchBy(inner: () => HttpFetch) extends GetOnlyHttpFetch {
    override def get(url: String): String = inner().get(url)
  }

  private def chain(seen: mutable.ListBuffer[String], proxy: => HttpFetch, direct: => HttpFetch) =
    new FallbackHttpFetch(Seq("proxy" -> new Leg("proxy", proxy, seen).counted, "direct" -> new Leg("direct", direct, seen).counted),
      new Stopwatch(() => 0L))

  "a JSON read answered by the second leg with a page" should "record unexpected_content on that leg only" in {
    val seen  = mutable.ListBuffer.empty[String]
    val fetch = chain(seen, throw new java.io.IOException("proxy down"), new FakeHttpFetch("ocine-html-shell"))
    HttpRead.json(fetch, ocineDetail)((o: JsObject) => ReadOutcome.Answered(o)) shouldBe a [ReadOutcome.Failed]
    seen.toList shouldBe List("proxy:" + HttpOutcome.classify(new java.io.IOException("proxy down")), "direct:" + HttpOutcome.Success,
      "direct:" + HttpOutcome.UnexpectedContent)
  }

  it should "record it on the first leg when that one answered" in {
    val seen  = mutable.ListBuffer.empty[String]
    val fetch = chain(seen, new FakeHttpFetch("ocine-html-shell"), throw new IllegalStateException("never asked"))
    HttpRead.json(fetch, ocineDetail)((o: JsObject) => ReadOutcome.Answered(o)) shouldBe a [ReadOutcome.Failed]
    seen.toList shouldBe List("proxy:" + HttpOutcome.Success, "proxy:" + HttpOutcome.UnexpectedContent)
  }
}
