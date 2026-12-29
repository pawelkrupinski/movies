package services.identity

import models.{ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{DecisionTrace, ResolverDecision}
import services.identity.measures.ResolverDecision.Basis
import services.identity.vocabulary.Question

/** How a decision names itself: its headline, the explanation lines a screen shows, its percent and whether it still waits. */
class ResolverDecisionHeadlineSpec extends AnyFlatSpec with Matchers {
  private val member = ListingKey.Published("Venue A", "Film A", None, Nil)

  private def decision(film: Option[Int], fallback: Option[ResolverDecision.Fallback] = None, explanation: Seq[String] = Seq("why")) =
    ResolverDecision(Seq(member), film.map(TmdbId(_)), 0.5, Basis.OwnMatch, explanation, fallback = fallback)()

  "a decision's headline" should "name its film, else its fallback's source and id, else no film, beside its confidence and basis" in {
    val fallback = ResolverDecision.Fallback("imdb", "tt0064570", 0.8)
    Seq(decision(Some(7)), decision(None, Some(fallback)), decision(None)).map(_.headline) shouldBe
      Seq("tmdb 7 (50.0%, OwnMatch)", "imdb:tt0064570 (50.0%, OwnMatch)", "no film (50.0%, OwnMatch)")
  }

  it should "render its headline, its listing count and its explanation, one line each" in {
    decision(Some(7), explanation = Seq("a", "b")).render shouldBe "tmdb 7 (50.0%, OwnMatch) — 1 listing(s)\n    a\n    b"
  }

  "a decision's shown explanation" should "keep its first lines and say how many it left out, or all when they fit" in {
    val lines = Seq("a", "b", "c", "d")
    (decision(Some(7), explanation = lines).explanationShown(4), decision(Some(7), explanation = lines).explanationShown(2)) shouldBe
      ((lines, Seq("a", "b", "… and 2 more")))
  }

  "a percent" should "show one decimal of the probability as a percentage" in {
    (ResolverDecision.percent(0.5), ResolverDecision.percent(0.1234)) shouldBe (("50.0%", "12.3%"))
  }

  "a take outcome" should "be pending only while it awaits questions" in {
    val pending = decision(Some(7)).copy(awaits = Set[Question](Question.FilmRecord(TmdbId(7))))(DecisionTrace.Empty).outcome
    (pending.isPending, decision(Some(7)).outcome.isPending, decision(None).outcome.isPending) shouldBe ((true, false, false))
  }
}
