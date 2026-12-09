package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.tasks.WorkerId

/** The typed ids (CLAUDE.md, "Typed ids, not strings"): each renders as its raw value -- what a log line, a URL and a
 *  Twirl template print. That none compares equal to a raw String (`derives CanEqual`) the compiler holds wherever one
 *  is compared; a compile-time check here (`assertTypeError`) is left out: in one compile run with the other specs it
 *  broke their implicit conversions (a clean `common/Test/compile` failed in 6 unrelated specs, 2026-12-09). */
class TypedIdsSpec extends AnyFlatSpec with Matchers {

  "a worker id" should "render as its raw value, and name a process's worker threads after it" in {
    WorkerId("pod-a-3").toString shouldBe "pod-a-3"
    WorkerId("pod-a").thread(3) shouldBe WorkerId("pod-a-3")
  }
}
