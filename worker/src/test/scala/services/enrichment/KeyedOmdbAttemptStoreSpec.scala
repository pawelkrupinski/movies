package services.enrichment

import ch.qos.logback.classic.Level
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{LogCapture, ScanOutcome, StoreDetached, StoreReader}

/** A failed backoff read answers as if nothing were recorded -- the store's policy -- and says so at WARN (CLAUDE.md,
 *  "Log levels": a failure handled by policy is seen, never swallowed). */
class KeyedOmdbAttemptStoreSpec extends AnyFlatSpec with Matchers {

  private val unreachable = new StoreReader[String, OmdbAttempt] with StoreDetached[String, OmdbAttempt] {
    def get(key: String): Option[OmdbAttempt]                         = throw new IllegalStateException("store down")
    def getAll(keys: Seq[String]): Map[String, OmdbAttempt]           = throw new IllegalStateException("store down")
    def scan(each: Seq[(String, OmdbAttempt)] => Unit): ScanOutcome   = throw new IllegalStateException("store down")
    def putDetached(key: String, value: OmdbAttempt)(onFailure: Throwable => Unit): Unit = ()
  }

  "a failed read" should "answer nothing recorded, and log the failure at WARN" in {
    val store = new KeyedOmdbAttemptStore(unreachable)
    var answer: Option[OmdbAttempt] = Some(OmdbAttempt(java.time.Instant.EPOCH, 9))
    val logged = LogCapture.thisThread(classOf[KeyedOmdbAttemptStore].getName, Some(Level.DEBUG)) { answer = store.get("tt1") }
    answer shouldBe None
    logged.map(e => e.getLevel -> e.getFormattedMessage) shouldBe
      Seq(Level.WARN -> "OMDb backoff read of tt1 failed, handled as nothing read: store down")
  }
}
