package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.IncrementalResolver.{FamilySize, FamilySizes, Timings}

/** The lines the model reports of itself: how large its families are, and where its time went. */
class IncrementalResolverReportsSpec extends AnyFlatSpec with Matchers {
  "the model's family sizes" should "read as each largest family's size with its busiest nodes' titles, or as none" in {
    val lalka = FamilySize(10, 4, 3, Seq("Lalka\u0000Helios\u0000x" -> 2, "Dom\u0000Muza" -> 1))
    FamilySizes(Seq(lalka, FamilySize(2, 1, 1, Nil)), largestNodes = 4, large = 1, regionBatch = 5).render shouldBe
      "1 families over 5 listings; largest 10 listings / 4 nodes / 3 keys (Lalka×2, Dom×1); 2 listings / 1 nodes / 1 keys ()"
    FamilySizes(Nil, largestNodes = 0, large = 0, regionBatch = 5).render shouldBe "0 families over 5 listings; largest none"
  }

  "the model's timings" should "read as the seconds spent in each part and the listings of the slowest regions resolved" in {
    val timings = new Timings
    timings.context(())
    timings.slices(())
    timings.resolves(7)(())
    timings.resolves(3)(())
    timings.render should fullyMatch regex """context \d+[.,]\ds, resolves \d+[.,]\ds, slices \d+[.,]\ds; slowest regions (\d+[.,]\ds/[37] ?){2}"""
  }
}
