package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import TitleRelation.Forms

/** The keys a title shows under and the probes that find it, and when two titles relate by any use. */
class TitleRelationFormsSpec extends AnyFlatSpec with Matchers {
  private def forms(whole: String, originals: Set[String] = Set.empty, segments: Set[String] = Set.empty, groups: Set[String] = Set.empty,
                    groupKey: String = "") =
    Forms(whole, whole, originals, segments, groupKey, groups, whole, None, Nil)

  private val alpha = forms("alpha", originals = Set("beta"), segments = Set("gamma"), groups = Set("delta"), groupKey = "alpha")

  "a title's forms" should "show under its whole title, search form, group, originals, segments and groups" in {
    alpha.shown.toSet shouldBe Set("w:alpha", "q:alpha", "k:alpha", "o:beta", "s:gamma", "g:delta")
  }

  it should "probe for a title with the same whole, search form or original, one it is a segment of, and one filed in a group it backs" in {
    alpha.probes.toSet shouldBe Set("w:alpha", "q:alpha", "o:alpha", "g:alpha", "s:alpha", "w:beta", "o:beta", "w:gamma", "k:delta")
  }

  it should "probe for nothing of an empty title, and not for a segment of it" in {
    forms("").probes.toSet shouldBe Set.empty
  }

  "two titles" should "relate when one is filed in a group the other's backing reads, or by a title link" in {
    val backer = forms("omega", groupKey = "delta")
    TitleRelation.backs(backer, alpha) shouldBe true
    TitleRelation.backs(alpha, backer) shouldBe false
    TitleRelation.backs(forms("omega"), alpha) shouldBe false
    TitleRelation.related(alpha, backer) shouldBe true
    TitleRelation.related(backer, alpha) shouldBe true
    TitleRelation.related(alpha, forms("alpha")) shouldBe true
    TitleRelation.related(alpha, forms("omega")) shouldBe false
  }
}
