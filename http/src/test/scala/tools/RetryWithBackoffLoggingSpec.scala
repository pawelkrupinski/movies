package tools

import java.util.concurrent.CancellationException

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** What a retried call says: each attempt and a recovery at DEBUG, its outcome once, at ERROR when it ran out. */
class RetryWithBackoffLoggingSpec extends AnyFlatSpec with Matchers {

  private val log = ClassLog.named("tools.RetryWithBackoff")

  private def label(name: String): String = s"retry-log-$name-${java.util.UUID.randomUUID()}"

  /** The lines the call labelled `named` wrote, as `(level, message)`. */
  private def run(named: String, maxAttempts: Int = 3, retryOn: Throwable => Boolean = _ => true)(block: => String): (Either[Throwable, String], List[(String, String)]) = {
    val result = scala.util.Try(RetryWithBackoff(named, maxAttempts, 1.second, sleep = _ => (), retryOn = retryOn, random = () => 0.5)(block)).toEither
    (result, log.about(named))
  }

  // Kept log assertions: the give-up ERROR line is what infra's WorkerErrorLogRate / WebErrorLogRate alerts count (CLAUDE.md, "Log levels").
  "a retried call" should "refuse no attempt at all" in {
    the[IllegalArgumentException] thrownBy RetryWithBackoff("x", maxAttempts = 0, sleep = _ => ())("ok") should have message
      "requirement failed: maxAttempts must be ≥ 1 (got 0)"
    RetryWithBackoff("x", maxAttempts = 1, sleep = _ => ())("ok") shouldBe "ok"
  }

  it should "say nothing when its first attempt answers" in {
    val name = label("first")
    run(name)("ok")._2 shouldBe empty
  }

  it should "log each failed attempt and the recovery at DEBUG, the wait drawn from the jitter" in {
    val name  = label("recovers")
    var asked = 0
    val (result, lines) = run(name) { asked += 1; if asked < 3 then throw new IllegalStateException(s"boom $asked") else "ok" }
    result shouldBe Right("ok")
    thePoint {
      lines shouldBe List(
        "debug" -> s"$name attempt 1/3 failed: IllegalStateException: boom 1; retrying in 500ms",
        "debug" -> s"$name attempt 2/3 failed: IllegalStateException: boom 2; retrying in 1000ms",
        "debug" -> s"$name succeeded on attempt 3/3")
    }
  }

  it should "log its exhaustion once at ERROR, naming its attempts, and throw the last failure" in {
    val name = label("exhausted")
    val (result, lines) = run(name)(throw new IllegalStateException("down"))
    result.left.toOption.map(_.getMessage) shouldBe Some("down")
    lines.filter(_._1 != "debug") shouldBe List("error" -> s"$name failed after 3 attempts: IllegalStateException: down")
  }

  it should "log one attempt in the singular, at ERROR when the call could have been retried" in {
    val name = label("single")
    val (_, lines) = run(name, maxAttempts = 1)(throw new IllegalStateException("down"))
    lines shouldBe List("error" -> s"$name failed after 1 attempt: IllegalStateException: down")
  }

  it should "leave a failure its first attempt may not retry to its caller: DEBUG, not ERROR" in {
    val name = label("refused")
    val (_, lines) = run(name, retryOn = _ => false)(throw new IllegalStateException("permanent"))
    lines shouldBe List("debug" -> s"$name failed after 1 attempt: IllegalStateException: permanent")
  }

  it should "log at ERROR a failure refused after a retry, as the call was retried" in {
    val name  = label("refused-late")
    var asked = 0
    val (_, lines) = run(name, retryOn = _ => asked == 1) { asked += 1; throw new IllegalStateException(s"boom $asked") }
    lines.last shouldBe ("error" -> s"$name failed after 2 attempts: IllegalStateException: boom 2")
  }

  it should "not blame the host for a call its caller abandoned" in {
    val name = label("cancelled")
    val (_, lines) = run(name)(throw new CancellationException("cut"))
    lines.filter(_._1 != "debug") shouldBe empty
    lines.last shouldBe ("debug" -> s"$name failed after 3 attempts: CancellationException: cut")
  }

  it should "describe a failure by its type and message" in {
    RetryWithBackoff.describe(new java.io.IOException("reset")) shouldBe "IOException: reset"
  }
}
