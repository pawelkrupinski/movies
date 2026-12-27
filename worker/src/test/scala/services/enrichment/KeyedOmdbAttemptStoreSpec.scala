package services.enrichment

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{ScanOutcome, StoreDetached, StoreReader}

/** A failed backoff read answers as if nothing were recorded -- the store's policy. */
class KeyedOmdbAttemptStoreSpec extends AnyFlatSpec with Matchers {

  private val unreachable = new StoreReader[String, OmdbAttempt] with StoreDetached[String, OmdbAttempt] {
    def get(key: String): Option[OmdbAttempt]                         = throw new IllegalStateException("store down")
    def getAll(keys: Seq[String]): Map[String, OmdbAttempt]           = throw new IllegalStateException("store down")
    def scan(each: Seq[(String, OmdbAttempt)] => Unit): ScanOutcome   = throw new IllegalStateException("store down")
    def putDetached(key: String, value: OmdbAttempt)(onFailure: Throwable => Unit): Unit = ()
  }

  "a failed read" should "answer nothing recorded" in {
    val store = new KeyedOmdbAttemptStore(unreachable)
    store.get("tt1") shouldBe None
  }
}
