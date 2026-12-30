package services.movies

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.Logger

/** The ERROR line of a failed repository write: `WriteFailureTripwire` and the worker's ERROR-rate alert read it. */
class RepositoryWriteErrorLogSpec extends AnyFlatSpec with Matchers {

  "a failed write" should "log `<what> failed: <message>` at ERROR and answer Failed" in {
    val loggerName = "services.movies.RepositoryWriteErrorLogSpec"
    var outcome: WriteOutcome = null
    val errors = _root_.tools.LogCapture.errorsThisThread(loggerName) {
      outcome = RepositoryWrite.attempt("movies", "upsert", "upsert of 'x'", RepositoryWriteMetrics.noop, Logger(loggerName))(
        throw new RuntimeException("boom"))
    }
    errors shouldBe Seq("upsert of 'x' failed: boom")
    outcome shouldBe a[WriteOutcome.Failed]
  }
}
