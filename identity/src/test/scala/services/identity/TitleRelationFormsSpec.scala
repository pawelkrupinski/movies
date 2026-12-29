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

  "two titles billing originals" should "link by an original naming the other's whole title, or by the same originals unless those are ignored" in {
    def tier(a: Forms, b: Forms, shared: TitleRelation.SharedOriginal = TitleRelation.SharedOriginal.Links) =
      TitleRelation.tier(a, b, _ => false, _ => false, shared)
    val named = forms("a", originals = Set("b"))
    tier(named, forms("b")) shouldBe Some((3, ConstraintEdges.OriginalTitle))
    tier(named, forms("b"), TitleRelation.SharedOriginal.Ignored) shouldBe Some((3, ConstraintEdges.OriginalTitle))
    val sharing = (forms("a", originals = Set("x")), forms("b", originals = Set("x")))
    tier(sharing._1, sharing._2) shouldBe Some((3, ConstraintEdges.OriginalTitle))
    tier(sharing._1, sharing._2, TitleRelation.SharedOriginal.Ignored) shouldBe None
    tier(forms("a", originals = Set("x")), forms("b", originals = Set("y"))) shouldBe None
  }

  "a title's block keys" should "hold the relay's keys beside the title's own" in {
    val normalizer = services.movies.SingleCountryNormalizer.titleNormalizer
    val relayed    = forms("lalka").copy(cleanTitle = "Lalka", relays = Set("relay:key"))
    relayed.keys(normalizer, _ => false, _ => false) should contain("relay:key")
    relayed.keys(normalizer, _ => false, _ => false).size should be > 1
  }

  "a listing's groups" should "hold each title group once, none empty" in {
    val groups = TitleRelation.groups(services.identity.measures.MeasuredListing("Lalka"))
    groups should not be empty
    groups.distinct shouldBe groups
    groups.forall(_.nonEmpty) shouldBe true
  }
}
