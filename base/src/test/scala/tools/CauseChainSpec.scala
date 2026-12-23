package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CauseChainSpec extends AnyFlatSpec with Matchers {

  private val root  = new RuntimeException("root")
  private val mid   = new RuntimeException("mid", root)
  private val outer = new RuntimeException("outer", mid)

  "CauseChain.of" should "list the failure first, then each cause down to the root" in {
    CauseChain.of(outer, 10).toList shouldBe List(outer, mid, root)
  }

  it should "stop at the limit" in {
    CauseChain.of(outer, 2).toList shouldBe List(outer, mid)
  }

  it should "be empty for a null failure and end on a cyclic chain at the limit" in {
    val cyclic = new RuntimeException("a")
    val back   = new RuntimeException("b", cyclic)
    cyclic.initCause(back)
    CauseChain.of(null, 5).toList shouldBe Nil
    CauseChain.of(new RuntimeException("x", cyclic), 4).size shouldBe 4
  }
}
