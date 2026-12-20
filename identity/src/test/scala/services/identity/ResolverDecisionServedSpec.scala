package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.{ListingKey, TmdbId}
import services.identity.measures.{ResolverDecision, TakeOutcome}

/** What a decision serves, named once (`source:id`): its TMDB film, else its fallback's film, else nothing. */
class ResolverDecisionServedSpec extends AnyFlatSpec with Matchers {

  private val snowLeopard: ListingKey = ListingKey.Published("Kinozentrum Frauentor", "Snow Leopard", Some(2020), Nil)
  private val fallback = ResolverDecision.Fallback("imdb", "tt13920372", 0.31)

  private def decision(film: Option[TmdbId], fallback: Option[ResolverDecision.Fallback]) =
    ResolverDecision(Seq(snowLeopard), film, 0.8, ResolverDecision.Basis.OwnMatch, Nil, fallback = fallback)()

  "a decision's served film" should "be its TMDB film as `tmdb:<id>`, and as the outcome's taken film" in {
    val matched = decision(Some(TmdbId(996584)), None)
    matched.served shouldBe Some("tmdb:996584")
    matched.outcome shouldBe TakeOutcome.Taken("tmdb:996584")
  }

  it should "be its TMDB film over a fallback's" in {
    decision(Some(TmdbId(996584)), Some(fallback)).served shouldBe Some("tmdb:996584")
  }

  it should "be the fallback's `source:id` when no TMDB film was taken" in {
    val fallen = decision(None, Some(fallback))
    fallen.served shouldBe Some("imdb:tt13920372")
    fallen.outcome shouldBe TakeOutcome.Taken("imdb:tt13920372")
  }

  it should "be none for a decision with neither" in {
    decision(None, None).served shouldBe None
  }
}
