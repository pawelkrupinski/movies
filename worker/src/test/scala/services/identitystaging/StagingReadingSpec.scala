package services.identitystaging

import models.{ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.TakeChange
import services.identity.measures.{Film, Resolution, ResolverDecision}

/** What a staging snapshot reads its takes against: the fallback film's line, and the take a moved listing held. */
class StagingReadingSpec extends AnyFlatSpec with Matchers {
  private val dune    = ListingKey.Published("Kino Muza", "Diuna", None, Nil)
  private val reading = new StagingReading(Resolution(Nil, 0, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map(TmdbId(5) -> Film("Dune"), TmdbId(6) -> Film("Dune: Part Two"))),
    _ => None, _ => Nil)

  private def decision(fallback: Option[ResolverDecision.Fallback]) =
    ResolverDecision(Seq(dune), None, 0.5, ResolverDecision.Basis.NoEvidence, Nil, fallback = fallback)()

  "A take" should "name its fallback film by source, id and title where the fallback has one" in {
    reading.take(decision(Some(ResolverDecision.Fallback("imdb", "tt1160419", 0.8, title = Some("Dune")))), Nil).fallback shouldBe Some("imdb:tt1160419 Dune")
    reading.take(decision(Some(ResolverDecision.Fallback("imdb", "tt1160419", 0.8))), Nil).fallback shouldBe Some("imdb:tt1160419")
    reading.take(decision(None), Nil).fallback shouldBe None
  }

  "The take a moved listing held" should "say what it knows of the decision it came from, and the runner-up's identity as the film taken now" in {
    val prior = TakeChange.Prior(ResolverDecision.Basis.OwnMatch, 0.9, Some("title match"), decidedBy = Some("title-rule"), runnerUp = Some(TmdbId(6)))
    val held  = reading.prior(Some(TmdbId(5)), Seq(dune -> prior), now = Some(TmdbId(6)))
    held.basis shouldBe "OwnMatch"
    held.confidence shouldBe 0.9
    held.explanation shouldBe Seq("title match", "decided by title-rule", "runner-up then: tmdb 6 Dune: Part Two — the film taken now")
    reading.prior(Some(TmdbId(5)), Seq(dune -> prior), now = Some(TmdbId(5))).explanation.last shouldBe "runner-up then: tmdb 6 Dune: Part Two"
    reading.prior(Some(TmdbId(5)), Seq(dune -> prior.copy(runnerUp = Some(TmdbId(7)))), now = None).explanation.last shouldBe "runner-up then: tmdb 7"
  }

  it should "be unknown when the projection saw none of its listings' decision" in {
    val held = reading.prior(Some(TmdbId(5)), Nil, now = None)
    (held.title, held.basis, held.confidence, held.explanation) shouldBe ((Some("Dune"), "unknown", 0.0, Nil))
  }
}
