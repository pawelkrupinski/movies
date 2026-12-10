package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SortedIntSetSpec extends AnyFlatSpec with Matchers {

  private val ids = Seq(1_000_042, 7, 1_000_042, -3, 550_000, 7)

  "a sorted int set" should "hold each member once, ascending, equal to and hashing as the Set[Int] of them" in {
    val set = SortedIntSet.from(ids)
    set.toSeq shouldBe Seq(-3, 7, 550_000, 1_000_042)
    set.ascending shouldBe Seq(-3, 7, 550_000, 1_000_042)
    set shouldBe ids.toSet
    ids.toSet shouldBe set
    set.hashCode shouldBe ids.toSet.hashCode
    set.size shouldBe 4
  }

  it should "answer membership, and add and drop members as a set does" in {
    val set = SortedIntSet.from(ids)
    set.contains(550_000) shouldBe true
    set.contains(550_001) shouldBe false
    set.incl(8) shouldBe (ids.toSet + 8)
    set.incl(7) should be theSameInstanceAs set
    set.excl(7) shouldBe (ids.toSet - 7)
    set.excl(9) should be theSameInstanceAs set
    SortedIntSet.from(Nil) shouldBe Set.empty[Int]
  }
}
