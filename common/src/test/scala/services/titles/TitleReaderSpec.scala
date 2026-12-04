package services.titles

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `TitleNormalizer.reading`: one process-wide reader at a time, set and cleared only by its owner. */
class TitleReaderSpec extends AnyFlatSpec with Matchers {
  private final class Heard extends TitleNormalizer.Reader {
    val methods = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    def read(country: String, method: String, args: Array[String], out: String): Unit = methods.add(method)
  }
  private val pl = TitleNormalizer.forCountry(Country.Poland)

  "reading" should "tell the reader what the normalisers read, and none once it returned" in {
    val heard = new Heard
    TitleNormalizer.reading(heard)(pl.sanitize("Gwiezdne Wojny"))
    heard.methods.size should be > 0
    val after = heard.methods.size
    pl.sanitize("Inny Film")
    heard.methods.size shouldBe after
  }

  it should "refuse a second reader while one is set, and leave the first one set" in {
    val first, second = new Heard
    TitleNormalizer.reading(first) {
      an[IllegalArgumentException] should be thrownBy TitleNormalizer.reading(second)(())
      pl.sanitize("Alien")
    }
    first.methods.size should be > 0
    second.methods.size shouldBe 0
  }

  it should "refuse a second thread's reader while the first thread's is set, and take over once it ends" in {
    val first, second = new Heard
    val inside  = new java.util.concurrent.CountDownLatch(1)
    val release = new java.util.concurrent.CountDownLatch(1)
    // A raw thread: the case races or blocks this thread against the test's own, and needs its handle (join, state, interrupt).
    val holder  = Thread.ofPlatform().unstarted(() => TitleNormalizer.reading(first) { inside.countDown(); release.await() })
    holder.start(); inside.await()
    val refused = scala.util.Try(TitleNormalizer.reading(second)(())).failed.toOption
    release.countDown(); holder.join()
    refused.exists(_.isInstanceOf[IllegalArgumentException]) shouldBe true
    TitleNormalizer.reading(second)(pl.sanitize("Dune"))
    second.methods.size should be > 0
  }
}
