package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Candidate, Film, IdentityMeasures, MeasuredListing, Measure, Scored}
import services.identity.measures.Measure.{Category, Number}
import services.identity.vocabulary.Denial

/** What the acceptance's fact rules read of a billing and its candidates, and what its table's refusals say of them. */
class AcceptanceFactsAndNamesSpec extends AnyFlatSpec with Matchers {
  private val acceptance = new Acceptance(IdentityCalibration.resolver)
  private val table      = acceptance.rules
  private val facts      = new AcceptanceFactRules(acceptance.weights, new AcceptanceTitleRules)

  private def scored(film: Film, listing: MeasuredListing, id: Int, measures: (String, Measure)*): Scored =
    PlainScored(Candidate(TmdbId(id), film), 0.5, measures.toMap, denial = None, listing, rank = Some(id))
  private val billed = MeasuredListing("Hen")
  private val hen    = scored(Film("Hen"), billed, 1)

  "a refusal's account of a candidate" should "say the facts the listing published, as the contradiction it met" in {
    facts.contradiction(hen) shouldBe ""
    facts.contradiction(scored(Film("Hen"), billed, 1, "year.distance" -> Number(3), "runtime.delta" -> Number(-12))) shouldBe "year.distance=3 runtime.delta=-12"
  }

  it should "say why the best was denied, the title relation, the title's year delta and the numeral" in {
    val denied = hen.copy(denial = Some(Denial("a pin")))
    table.bestDenied(acceptance.weighing(Seq(denied))) shouldBe s"best denied: ${Denial("a pin")}"
    table.bestDenied(acceptance.weighing(Seq(hen))) shouldBe ""
    table.titleRelation(scored(Film("Hen"), billed, 1, "title" -> Category("exact"))) shouldBe "title=exact"
    table.titleRelation(hen) shouldBe "title=absent"
    table.titleYearDelta(scored(Film("Hen"), billed, 1, "titleYear.delta" -> Number(2))) shouldBe "titleYear.delta=2"
    table.titleYearDelta(hen) shouldBe ""
    table.numeral(scored(Film("Hen"), billed, 1, "numeral" -> Category("other"))) shouldBe "numeral=other"
    table.numeral(hen) shouldBe "numeral="
  }

  "a billing joining two works" should "be read against the record that names only one of them" in {
    val joined = MeasuredListing("Alien // Aliens")
    table.joinedToAnotherWork(acceptance.weighing(Seq(scored(Film("Alien"), joined, 1))), scored(Film("Alien"), joined, 1)) shouldBe true
    table.joinedToAnotherWork(acceptance.weighing(Seq(hen)), hen) shouldBe false
  }

  "a director's other film" should "stand beside a best the title names nothing of, where their facts fit alike" in {
    val directed = Seq("director" -> IdentityMeasures.SamePersonMeasure)
    val best     = scored(Film("Innerspace"), MeasuredListing("Gremlins Special Event"), 1, ("title" -> Category("none")) +: directed*)
    val other    = scored(Film("Gremlins"), MeasuredListing("Gremlins Special Event"), 2, ("title" -> Category("exact")) +: directed*)
    facts.anotherOfItsDirector(best, Seq(best, other)) shouldBe Some(other)
    facts.anotherOfItsDirector(best, Seq(best)) shouldBe None
    facts.anotherOfItsDirector(best.copy(measures = best.measures.updated("title", Category("exact"))), Seq(best, other)) shouldBe None
  }

  "a billing's words" should "inflect a record's title in another language, or not" in {
    val polish = scored(Film("The Curious World of Hieronymus Bosch"), MeasuredListing("Osobliwy świat Hieronymusa Boscha"), 1)
    facts.inflects(polish) shouldBe true
    facts.inflects(scored(Film("The Curious World of Hieronymus Bosch"), MeasuredListing("Zupełnie inny tytuł"), 1)) shouldBe false
  }

  "a billing naming a film within another's longer title" should "be read only beside another eligible candidate" in {
    val listing = MeasuredListing("Kacper i Emma – najlepsi przyjaciele Edukacja Młode Horyzonty")
    val short   = scored(Film("Najlepsi przyjaciele"), listing, 1)
    val longer  = scored(Film("Kacper i Emma: Najlepsi przyjaciele"), listing, 2)
    facts.namedWithinAnother(short, Seq(short, longer)) shouldBe true
    facts.namedWithinAnother(short, Seq(short)) shouldBe false
  }

  "a festival's bare billing" should "name the newer of two namesakes it names alike" in {
    val festival = MeasuredListing("The Dating Game", Some("Pornfilmfestival: The Dating Game"), dating = services.identity.vocabulary.ListingDating(screeningsSeason = Some(2026)))
    val older    = scored(Film("The Dating Game", year = Some(2024)), festival, 1)
    val newer    = scored(Film("The Dating Game", year = Some(2025)), festival, 2)
    val weighing = acceptance.weighing(Seq(older, newer))
    facts.newerNamedAlikeByAFestival(weighing, older) shouldBe Some(newer)
    facts.newerNamedAlikeByAFestival(weighing, newer) shouldBe None
  }
}
