package tools

import clients.tools.ScriptedByUrlHttpFetch
import ch.qos.logback.classic.Level
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A failure the code handles by policy is seen at WARN, never swallowed (CLAUDE.md, "Log levels"; "Errors are seen,
 *  calls are total, signatures are small", 2026-12-09): a cold read warmed and retried. */
class HandledFailureLoggingSpec extends AnyFlatSpec with Matchers {

  private def warnings(logger: String)(body: => Unit): Seq[String] =
    LogCapture.thisThread(logger, Some(Level.DEBUG))(body).filter(_.getLevel == Level.WARN).map(_.getFormattedMessage)

  "a cold read the session warming retries" should "be logged at WARN before the warm-up" in {
    var calls = 0
    val delegate = new ScriptedByUrlHttpFetch(_ => { calls += 1; if (calls == 1) throw new IllegalStateException("401") else "ok" })
    val fetch = new SessionWarmingHttpFetch(delegate, "https://site/")
    var answer = ""
    warnings(classOf[SessionWarmingHttpFetch].getName) { answer = fetch.get("https://site/films") } shouldBe
      Seq("a cold read failed (401): warming the session at https://site/ and reading once more")
    answer shouldBe "ok"
  }
}
