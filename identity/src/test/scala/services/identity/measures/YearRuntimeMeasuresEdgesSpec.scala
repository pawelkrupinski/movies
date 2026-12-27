package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.ListingDating
import services.titles.billing.DecorationWords

/** The edges of the running-time and year measures: where a runtime stops agreeing, which of the record's runtimes is
 *  the closest, what a billing's extra minutes are no fact about, and which brackets date a screening. */
class YearRuntimeMeasuresEdgesSpec extends AnyFlatSpec with Matchers {
  import YearRuntimeMeasures.*
  import IdentityMeasures.MissingListing
  import Measure.{Category, Number}

  private def film(runtimes: Int*) = Film("Apocalypse Now", runtime = runtimes.headOption, alternativeRuntimes = runtimes.drop(1))
  private def delta(listingRuntime: Int, record: Film, title: String = "Apocalypse Now") =
    runtimeDelta(MeasuredListing(title, runtime = Some(listingRuntime)), record, None)

  "a runtime gap" should "be the stated minutes less the record's closest, the venue's longer on a tie, whatever order the record lists them" in {
    delta(100, film(90, 110)) shouldBe Number(10.0)
    delta(100, film(110, 90)) shouldBe Number(10.0)
    delta(100, film(90, 50, 130)) shouldBe Number(10.0)
    delta(100, film(50, 90)) shouldBe Number(10.0)
    delta(100, film(130, 90, 50)) shouldBe Number(10.0)
    delta(100, film(90, 90)) shouldBe Number(10.0)
    delta(100, film(120, 30)) shouldBe Number(-20.0)
  }

  it should "leave out a runtime of no minutes the record states" in {
    delta(30, film(0, 100)) shouldBe Number(-70.0)
  }

  it should "be neutral for a longer edition billed, but not one of the record's own length" in {
    val extended = "Apocalypse Now (Extended Edition)"
    delta(150, film(100), extended) shouldBe MissingListing
    delta(100, film(100), extended) shouldBe Number(0.0)
    delta(90, film(100), extended) shouldBe Number(-10.0)
  }

  it should "be neutral past the band for an event billed beside the film, and no further than it" in {
    val event = "Apocalypse Now + Q&A"
    delta(100 + RuntimeBand + 1, film(100), event) shouldBe MissingListing
    delta(100 + RuntimeBand, film(100), event) shouldBe Number(RuntimeBand.toDouble)
  }

  "two listings' runtimes" should "be apart by their difference, absent where the one billing an event runs longer past the band" in {
    val plain = MeasuredListing("Apocalypse Now", runtime = Some(100))
    def event(minutes: Int) = MeasuredListing("Apocalypse Now + Q&A", runtime = Some(minutes))
    listingRuntimeDelta(event(100 + RuntimeBand + 1), plain) shouldBe MissingListing
    listingRuntimeDelta(plain, event(100 + RuntimeBand + 1)) shouldBe MissingListing
    listingRuntimeDelta(event(100 + RuntimeBand), plain) shouldBe Number(RuntimeBand.toDouble)
    listingRuntimeDelta(plain, event(100 + RuntimeBand)) shouldBe Number(RuntimeBand.toDouble)
  }

  "a relay of the record" should "be billed only in the season the record is dated in, never by a record with no year" in {
    val relay = MeasuredListing("NT Live: Hay Fever", dating = ListingDating(screeningsSeason = Some(2026)))
    def record(year: Option[Int]) = Film("National Theatre Live: Hay Fever", year = year)
    relaysTheRecord(relay, record(Some(2026)), Category("exact")) shouldBe true
    relaysTheRecord(relay, record(Some(2027)), Category("exact")) shouldBe true
    relaysTheRecord(relay, record(Some(2025)), Category("exact")) shouldBe false
    relaysTheRecord(relay, record(None), Category("exact")) shouldBe false
  }

  "a bracket's words" should "date a screening when an edition, an event, a format, a month, or a compound of an event's word" in {
    datesAScreening("remastered") shouldBe DecorationWords.EditionWords("remastered")
    DecorationWords.EditionWords.headOption.foreach(datesAScreening(_) shouldBe true)
    DecorationWords.EventWords.headOption.foreach(datesAScreening(_) shouldBe true)
    datesAScreening("4k") shouldBe true
    datesAScreening("march") shouldBe true
    datesAScreening("lalka") shouldBe false
    datesAScreening("krimifestival") shouldBe true
    val five = DecorationWords.EventWords.filter(_.length == 5).toSeq.sorted
    five should not be empty
    five.foreach(event => datesAScreening("zz" + event) shouldBe true)
    val short = DecorationWords.EventWords.filter(_.length < 5).toSeq.sorted
    short.foreach(event => withClue(event)(datesAScreening("zz" + event) shouldBe false))
  }
}
