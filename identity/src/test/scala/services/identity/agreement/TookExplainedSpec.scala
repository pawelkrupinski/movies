package services.identity.agreement

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.AgreementTakes.Took
import services.identity.measures.ResolverDecision
import tools.ThePoint.thePoint

/** [[Took.explainedIfUnchanged]]: a take that left the cluster as the model had it says why; another take's film is never relabelled. */
class TookExplainedSpec extends AnyFlatSpec with Matchers {
  private val model = ResolverDecision(Nil, None, 0.5, ResolverDecision.Basis.OwnMatch, Seq("model"))()
  private val other = model.copy(film = Some(TmdbId(7)))(model.trace)

  "A take still the model's decision" should "gain the line, once, as its last explanation" in {
    thePoint {
      Took(model).explainedIfUnchanged(model, Some("why")).decision.explanation shouldBe Seq("model", "why")
    }
  }

  it should "stay as it is with no line" in {
    thePoint {
      Took(model).explainedIfUnchanged(model, None).decision should be theSameInstanceAs model
    }
  }

  "A take another rule decided" should "keep its decision untouched" in {
    thePoint {
      Took(other).explainedIfUnchanged(model, Some("why")).decision should be theSameInstanceAs other
    }
  }
}
