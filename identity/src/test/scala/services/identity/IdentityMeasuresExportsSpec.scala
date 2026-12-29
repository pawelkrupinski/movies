package services.identity

import models.TmdbId
import services.identity.measures.*
import services.identity.measures.Measure.Category

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** [[IdentityMeasures]] exports each measure family's members: a call through the facade reads the family's own answer. */
class IdentityMeasuresExportsSpec extends AnyFlatSpec with Matchers {
  private val film    = Film("Wielka Ucieczka", year = Some(1963))
  private val billed  = MeasuredListing("Wielka Ucieczka + Q&A", searchTitles = Seq("Wielka Ucieczka", "Q&A"), runtime = Some(180))

  "the title text exports" should "answer as the family does" in {
    IdentityMeasures.spellingKey("Straße") shouldBe TitleTextMeasures.spellingKey("Straße")
    IdentityMeasures.sharpSKey("Straße") shouldBe TitleTextMeasures.sharpSKey("Straße")
    IdentityMeasures.sharpSKey("Straße") should include ("ss")
    IdentityMeasures.spansIn(Seq(Seq("wielka", "ucieczka")), Seq(film)) shouldBe TitleTextMeasures.spansIn(Seq(Seq("wielka", "ucieczka")), Seq(film))
    IdentityMeasures.namedWithinAnother(Seq(Seq("herr", "ringe")), Seq(Seq(Seq("herr", "der", "ringe", "rueckkehr")))) shouldBe
      TitleTextMeasures.namedWithinAnother(Seq(Seq("herr", "ringe")), Seq(Seq(Seq("herr", "der", "ringe", "rueckkehr"))))
    IdentityMeasures.YearWord.matches("2024") shouldBe true
    IdentityMeasures.YearWord.matches("1066") shouldBe false
  }

  "the title shape exports" should "answer as the family does" in {
    IdentityMeasures.titledParts(Seq("Rocky 2: Powrot")) shouldBe TitleShapeMeasures.titledParts(Seq("Rocky 2: Powrot"))
    IdentityMeasures.namesAnEvent(Seq("q", "a")) shouldBe TitleShapeMeasures.namesAnEvent(Seq("q", "a"))
    IdentityMeasures.namesAnEvent(Seq("wielka", "ucieczka")) shouldBe false
  }

  "the numeral, runtime and year exports" should "answer as the family does" in {
    IdentityMeasures.RomanNumeral.toString shouldBe NumeralMeasures.RomanNumeral.toString
    IdentityMeasures.RuntimeBand shouldBe YearRuntimeMeasures.RuntimeBand
    IdentityMeasures.isoCountryOfKey("zzz") shouldBe YearRuntimeMeasures.isoCountryOfKey("zzz")
    IdentityMeasures.runsAnEvent(billed) shouldBe YearRuntimeMeasures.runsAnEvent(billed)
    IdentityMeasures.relaysTheRecord(billed, film, Category("exact")) shouldBe YearRuntimeMeasures.relaysTheRecord(billed, film, Category("exact"))
    IdentityMeasures.listingRuntimeDelta(billed, billed.copy(runtime = Some(120))) shouldBe
      YearRuntimeMeasures.listingRuntimeDelta(billed, billed.copy(runtime = Some(120)))
  }

  "the search exports" should "answer as the family does" in {
    val pool = Map(TmdbId(1) -> film, TmdbId(2) -> film.copy(title = "Inna"))
    IdentityMeasures.workSearches(billed, 2026) shouldBe SearchMeasures.workSearches(billed, 2026)
    IdentityMeasures.stageWorkQueries(billed) shouldBe SearchMeasures.stageWorkQueries(billed)
    IdentityMeasures.seasonProductionQueries(billed) shouldBe SearchMeasures.seasonProductionQueries(billed)
    IdentityMeasures.yearsWritten(MeasuredListing("Milosc 2024")) shouldBe Set(2024)
    IdentityMeasures.numbersASet(MeasuredListing("Bolek i Lolek zestaw IV")) shouldBe true
    IdentityMeasures.numbersASet(billed) shouldBe false
    IdentityMeasures.pieceStandsForTheWhole(billed, film, 1) shouldBe SearchMeasures.pieceStandsForTheWhole(billed, film, 1)
    thePoint { IdentityMeasures.rivals(MeasuredListing("Wielka Ucieczka"), pool, TmdbId(2)) shouldBe SearchMeasures.rivals(MeasuredListing("Wielka Ucieczka"), pool, TmdbId(2)) }
  }
}
