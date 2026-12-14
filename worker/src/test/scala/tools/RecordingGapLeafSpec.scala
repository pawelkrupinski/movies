package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.FileNotFoundException
import scala.collection.mutable

/** A [[RecordingGapLeaf]] counts and remembers every request that reached it, and answers each as `onMiss` says. */
class RecordingGapLeafSpec extends AnyFlatSpec with Matchers {
  import RecordingGapLeaf.{Miss, Request}

  "a recording gap leaf" should "count every miss, remember each once in the order first met, and answer as told" in {
    val told = mutable.ListBuffer.empty[Miss]
    val leaf = new RecordingGapLeaf(miss => { told += miss; "{}" })
    leaf.get("https://a.test/1") shouldBe "{}"
    leaf.get("https://a.test/1", Map("h" -> "v")) shouldBe "{}"
    new String(leaf.getBytes("https://a.test/2"), "UTF-8") shouldBe "{}"
    leaf.post("https://a.test/q", "{p}", "application/json") shouldBe "{}"
    leaf.met shouldBe 4
    leaf.missed shouldBe Seq(Request("GET", "https://a.test/1", None), Request("BYTES", "https://a.test/2", None),
      Request("POST", "https://a.test/q", Some("{p}")))
    leaf.hasMet(Request("GET", "https://a.test/1", None)) shouldBe true
    leaf.hasMet(Request("GET", "https://a.test/3", None)) shouldBe false
    told(1) shouldBe Miss(Request("GET", "https://a.test/1", None), headers = Map("h" -> "v"))
    told(3).contentType shouldBe "application/json"
  }

  it should "refuse a miss when `onMiss` throws, still having counted it" in {
    val leaf = new RecordingGapLeaf(miss => throw new FileNotFoundException(miss.request.url))
    intercept[FileNotFoundException](leaf.get("https://a.test/gone")).getMessage shouldBe "https://a.test/gone"
    leaf.met shouldBe 1
    leaf.missed.map(_.url) shouldBe Seq("https://a.test/gone")
  }
}
