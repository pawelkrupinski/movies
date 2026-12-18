package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.TakeJudgements
import services.titles.rules.TitleRuleKey

class OlderRefTypesSpec extends AnyFlatSpec with Matchers {
  "judgementWord" should "read this checkout's TakeJudgements.Verdict" in {
    OlderRefTypes.judgementWord(TakeJudgements.Verdict.Confirmed) shouldBe "RIGHT"
    OlderRefTypes.judgementWord(TakeJudgements.Verdict.Denied) shouldBe "WRONG"
    OlderRefTypes.judgementWord(TakeJudgements.Verdict.Unjudged) shouldBe "UNJUDGED"
  }

  it should "read the Option[Boolean] verdict of a ref from before 2026-12-07" in {
    OlderRefTypes.judgementWord(Some(true)) shouldBe "RIGHT"
    OlderRefTypes.judgementWord(Some(false)) shouldBe "WRONG"
    OlderRefTypes.judgementWord(None) shouldBe "UNJUDGED"
  }

  "the replay's decorators" should "extend this checkout's own StringMemberDecorator, never the older refs' stand-in" in {
    Seq(classOf[SliceHttp.Noting], classOf[FiledAnswers.LiveLeaf], classOf[RecordedCorpus.RememberedVerdicts])
      .map(_.getSuperclass).distinct shouldBe Seq(classOf[StringMemberDecorator])
  }

  "a venue's title-rule key" should "be this checkout's own TitleRuleKey, never the older refs' String" in {
    implicitly[OlderRefTypes.RuleKeys.RefTitleRuleKey =:= TitleRuleKey]
    "val raw: OlderRefTypes.RuleKeys.RefTitleRuleKey = \"Kino\"" shouldNot typeCheck
  }
}
