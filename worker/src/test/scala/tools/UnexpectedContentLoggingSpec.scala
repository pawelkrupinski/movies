package tools

import play.api.libs.json.JsObject
import ch.qos.logback.classic.Level
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The log-level rule (CLAUDE.md, "Log levels") for a response in an unexpected format: a source that answers a page
 *  where JSON was asked (Ocine, 2026-12) is an ERROR, one line a read, beside the `unexpected_content` count. */
class UnexpectedContentLoggingSpec extends AnyFlatSpec with Matchers {

  private val Url = "https://ocine.example/api/film/42"

  private def answering(body: String): HttpFetch = new clients.tools.ConstantHttpFetch(body)

  private def logged(body: String): Seq[(Level, String)] =
    LogCapture.thisThread(classOf[OutcomeCounting].getName) {
      val _ = HttpRead.json(new HttpTelemetry(answering(body), new OutcomeCounting((_: String) => ())), Url)((o: JsObject) => ReadOutcome.Answered(o))
    }.map(event => (event.getLevel, event.getFormattedMessage))

  // Kept log assertions: the ERROR line is what infra's WorkerErrorLogRate / WebErrorLogRate alerts count (CLAUDE.md, "Log levels").
  "a JSON read answered with an HTML page" should "log one ERROR line naming the URL" in {
    val lines = logged("<!doctype html><html><body>Ocine</body></html>")
    lines.map(_._1) shouldBe Seq(Level.ERROR)
    lines.head._2 should include("ocine.example/api/film/42")
  }

  "a JSON read answered with a JSON object" should "log no ERROR" in {
    logged("""{"id": 42}""").filter(_._1 == Level.ERROR) shouldBe empty
  }
}
