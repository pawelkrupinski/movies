package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Candidate, Film, Measure}
import services.identity.measures.MeasuredListing
import services.identity.vocabulary.Denial

/** A scored candidate's own readings: whether a rule may take it, why it is denied, what its title says of it. */
class ScoredSpec extends AnyFlatSpec with Matchers {
  private val lalka   = Film("Lalka", year = Some(1968))
  private val scored  = PlainScored(Candidate(TmdbId(81315), lalka), 0.5, Map("rivals" -> Measure.Number(3)), denial = None, MeasuredListing("Lalka"), Some(1))
  private val cut     = Some(Denial("reads low", Denial.Kind.ProbabilityCut))

  "a film no veto took a rival of" should "keep its very measures, no copy made" in {
    val measures = Map[String, Measure]("rivals" -> Measure.Number(3))
    (scored.unvetoed(measures) eq measures) shouldBe true
    scored.copy(vetoedRivals = 2).unvetoed(measures) shouldBe Map("rivals" -> Measure.Number(1))
  }

  "a film" should "be takeable only neither denied nor untaken" in {
    scored.takeable shouldBe true
    scored.copy(denial = cut).takeable shouldBe false
    scored.copy(untaken = Some(services.identity.measures.Scored.EventNamed)).takeable shouldBe false
  }

  it should "be denied by the cut only where a probability cut, and no pin, denies it" in {
    scored.deniedByCutOnly shouldBe false
    scored.copy(denial = cut).deniedByCutOnly shouldBe true
    scored.copy(denial = cut, deniedBy = services.identity.measures.Scored.DeniedBy.Pin).deniedByCutOnly shouldBe false
  }

  it should "be named by its title only where the title measure says so" in {
    scored.titleNamesIt shouldBe false
  }
}
