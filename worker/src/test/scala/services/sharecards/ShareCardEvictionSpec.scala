package services.sharecards

import models.CardId

import java.nio.file.Paths
import java.time.Instant

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.ShareCardRef

/** Which files a budget pass deletes and which films a prune re-projects, decided from values alone. */
class ShareCardEvictionSpec extends AnyFlatSpec with Matchers {
  private def file(name: String, bytes: Long) = StoredFile(Paths.get(name), name, "card", StoredFileState.Finished, bytes, Instant.EPOCH)
  private val Seq(f1, f2, f3) = Seq(file("a", 40), file("b", 30), file("c", 20))

  "An eviction round" should "take the oldest files that free the excess, if every delete succeeds" in {
    ShareCardPrunePass.evictions(Seq(f1, f2, f3), total = 100, budgetBytes = 55) shouldBe Seq(f1, f2)
    ShareCardPrunePass.evictions(Seq(f1, f2, f3), total = 100, budgetBytes = 60) shouldBe Seq(f1)
  }

  it should "take nothing within budget, and everything there is when that is not enough" in {
    ShareCardPrunePass.evictions(Seq(f1, f2, f3), total = 100, budgetBytes = 100) shouldBe Nil
    ShareCardPrunePass.evictions(Seq(f1, f2, f3), total = 500, budgetBytes = 100) shouldBe Seq(f1, f2, f3)
    ShareCardPrunePass.evictions(Nil, total = 500, budgetBytes = 100) shouldBe Nil
  }

  "The films left pointing at a deleted card" should "be those off the screens whose card file went" in {
    val live = LiveShareCards.Films(
      refs = Seq(ShareCardRef(CardId("on"), Some("x")), ShareCardRef(CardId("off"), Some("y")), ShareCardRef(CardId("offKept"), Some("z")), ShareCardRef(CardId("offNone"), None)),
      screened = Set(CardId("on")), complete = true, tokens = Set.empty)
    ShareCardJanitor.dangling(live, Set(CardId("on"), CardId("off"), CardId("offNone"))) shouldBe Seq(CardId("off"))
  }
}
