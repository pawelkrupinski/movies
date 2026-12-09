package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.tasks.WorkerId

/** The typed ids (CLAUDE.md, "Typed ids, not strings"): each renders as its raw value -- what a log line, a URL and a
 *  Twirl template print -- and none compares equal to a raw String or Int, a mistake universal equality would let through
 *  silently (`derives CanEqual`). */
class TypedIdsSpec extends AnyFlatSpec with Matchers {

  "a worker id" should "render as its raw value and refuse a comparison with a raw String" in {
    WorkerId("pod-a-3").toString shouldBe "pod-a-3"
    WorkerId("pod-a").thread(3) shouldBe WorkerId("pod-a-3")
    assertTypeError("""WorkerId("pod-a-3") == "pod-a-3"""")
    assertCompiles("""WorkerId("pod-a-3") == WorkerId("pod-a-3")""")
  }

}
