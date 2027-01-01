package controllers

import org.apache.pekko.http.scaladsl.model.{EntityStreamException, ErrorInfo}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.http.HttpErrorConfig

/**
 * Regression: `EntityStreamException` from a sendBeacon-truncated POST
 * to `/uptime/img-event` used to log at ERROR via Play's default error
 * handler and reach Sentry. The predicate now classifies those as
 * client-side truncation so the handler can route them to WARN.
 */
class TruncationTolerantHttpErrorsSpec extends AnyFlatSpec with Matchers {

  private val handler = new TruncationTolerantHttpErrors(
    HttpErrorConfig(showDevErrors = false, playEditor = None),
    sourceMapper = None,
    router       = None
  )

  private def truncation(message: String = "truncated"): EntityStreamException =
    EntityStreamException(new ErrorInfo(message))

  "isClientTruncation" should "match a bare EntityStreamException cause" in {
    handler.isClientTruncation(truncation()) shouldBe true
  }

  it should "see through Play's UnexpectedException wrapper to the EntityStreamException cause" in {
    val nested = new RuntimeException("wrapper", truncation())
    handler.isClientTruncation(nested) shouldBe true
  }

  it should "see through multiple wrapper layers (up to 4)" in {
    val deep = new RuntimeException("L1",
      new RuntimeException("L2",
        new RuntimeException("L3", truncation())))
    handler.isClientTruncation(deep) shouldBe true
  }

  it should "ignore an unrelated exception chain (Mongo blip, NPE, parse error, …)" in {
    handler.isClientTruncation(new RuntimeException("Mongo connection lost")) shouldBe false
    handler.isClientTruncation(new NullPointerException()) shouldBe false
  }

  it should "treat a null cause as non-truncation (don't crash on it)" in {
    handler.isClientTruncation(null) shouldBe false
  }

  // Pekko 1.x's HTTP parser sometimes wraps the truncation deep enough
  // that the chain is longer than 4. The predicate bottoms out at depth
  // 4 to keep this cheap and to avoid a runaway chain; verify the
  // bottom-out doesn't accidentally classify a long non-truncation
  // chain as truncation.
  it should "stop walking the cause chain past depth 4 (returns false, not true)" in {
    val deep = new RuntimeException("L1",
      new RuntimeException("L2",
        new RuntimeException("L3",
          new RuntimeException("L4",
            new RuntimeException("L5",
              new RuntimeException("L6", truncation()))))))
    handler.isClientTruncation(deep) shouldBe false
  }

  private val loggerName = classOf[TruncationTolerantHttpErrors].getName

  private def serverError(cause: Throwable) = {
    val request = play.api.test.FakeRequest("POST", "/uptime/img-event")
    scala.concurrent.Await.result(handler.onServerError(request, cause), _root_.tools.SpecTimeouts.Io)
  }

  "a server error from a truncated body" should "be logged once, at WARN, naming the request and the cause, and still answer 500" in {
    var status = 0
    val events = _root_.tools.LogCapture.thisThread(loggerName) { status = serverError(truncation("Entity stream truncation")).header.status }
    status shouldBe 500
    events.map(e => e.getLevel.toString -> e.getFormattedMessage) shouldBe
      Seq("WARN" -> "Client truncated request body for POST /uptime/img-event: EntityStreamException: Entity stream truncation")
  }

  "a server error of any other kind" should "keep Play's default ERROR, not the truncation WARN" in {
    val events = _root_.tools.LogCapture.thisThread(loggerName) { serverError(new IllegalStateException("Mongo blip")) }
    events.map(_.getLevel.toString) shouldBe Seq("ERROR")
  }
}
