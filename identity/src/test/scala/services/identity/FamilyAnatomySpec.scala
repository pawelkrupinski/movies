package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The report's lines of a taken-apart family: its size, its block keys, then what dropping each leaves of its largest piece. */
class FamilyAnatomySpec extends AnyFlatSpec with Matchers {
  "a family's anatomy" should "render its size and keys, then each kind and key dropped, then its connectors" in {
    FamilyAnatomy(5, 3, keys = Seq("t:lalka" -> 3, "q:lalka" -> 2), withoutKey = Seq("t:lalka" -> 1),
      connectors = Seq("Lalka (Kino Muza)" -> Seq("t:lalka", "q:lalka")), withoutKind = Seq("t" -> 2)).render shouldBe Seq(
      "family of 5 listing(s) in 3 node(s)",
      "  keys by nodes: t:lalka ×3, q:lalka ×2",
      "  without every t key: largest piece 2 node(s)",
      "  without t:lalka: largest piece 1 node(s)",
      "  connector Lalka (Kino Muza): t:lalka, q:lalka")
  }

  it should "render only its size and keys when it holds nothing more" in {
    FamilyAnatomy(1, 1, keys = Seq("w:a" -> 1), withoutKey = Nil).render shouldBe Seq(
      "family of 1 listing(s) in 1 node(s)", "  keys by nodes: w:a ×1")
  }
}
