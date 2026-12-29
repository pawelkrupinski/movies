package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Candidate, Film, IdentityMeasures, MeasuredListing, Measure, Scored}
import services.identity.measures.Measure.Category

/** The pure readings of a billing's title against a record's ([[AcceptanceTitleRules]]) the table's rules ask. */
class AcceptanceTitleRulesSpec extends AnyFlatSpec with Matchers {
  private val rules      = new AcceptanceTitleRules()
  private val acceptance = new Acceptance(IdentityCalibration.resolver)

  private def scored(film: Film, listing: MeasuredListing, rank: Option[Int], measures: (String, Measure)*): Scored =
    PlainScored(Candidate(TmdbId(1), film), 0.5, measures.toMap, denial = None, listing, rank)
  private def tokens(title: String) = IdentityMeasures.yearlessTokens(title)

  "a piece's words" should "read in the order a title has them, others between them at most" in {
    rules.inOrder(Seq("a", "c"), Seq("a", "b", "c")) shouldBe true
    rules.inOrder(Seq("c", "a"), Seq("a", "b", "c")) shouldBe false
    rules.inOrder(Seq("a", "d"), Seq("a", "b", "c")) shouldBe false
    rules.inOrder(Nil, Seq("a")) shouldBe true
  }

  "a title" should "read a billing's piece in its order, or all within one of its parts" in {
    val title = "Opéra national de Paris 2024: Schwanensee"
    rules.readIn(Seq("national", "paris"), title, tokens(title)) shouldBe true
    // another's phrase: the words come in two parts, the other way round
    val series = "Once Upon a Time… All About My Mother"
    rules.readIn(Seq("about", "time"), series, tokens(series)) shouldBe false
    val reordered = "National Paris Opera: Schwanensee"
    (rules.inOrder(Seq("paris", "national"), tokens(reordered)), rules.readIn(Seq("paris", "national"), reordered, tokens(reordered))) shouldBe ((false, true))
  }

  "a billing's words" should "touch a title's parts whole, or leading, but not by chance across its parts" in {
    rules.touchesPartsWhole(tokens("About Time: Once Upon a Time"), "Once Upon a Time… All About My Mother", "About Time: Once Upon a Time") shouldBe false
    rules.touchesPartsWhole(tokens("GÖTTERDÄMMERUNG Royal Opera"), "Royal Ballet & Opera 2026/27: Götterdämmerung", "GÖTTERDÄMMERUNG Royal Opera") shouldBe true
  }

  "a weighing's candidates" should "say how many films the searches found, and whether a sole result names itself" in {
    val listing = MeasuredListing("Hen")
    val found   = acceptance.weighing(Seq(scored(Film("Hen"), listing, Some(1)), scored(Film("Other"), listing, None), scored(Film("Hen"), listing, Some(2))))
    rules.resultsFound(found) shouldBe "2 film(s) found by its searches"
    rules.namesItsOnlyResult(scored(Film("Hen"), listing, None, "title" -> Category("exact"))) shouldBe true
    rules.namesItsOnlyResult(scored(Film("Quite Another"), listing, None, "title" -> Category("none"))) shouldBe false
  }

  "a billing of several films" should "be taken by no film its marker does not name, unless the marker bills one title alone" in {
    val trilogy = MeasuredListing("The Dark Knight Trilogy")
    val knight  = scored(Film("The Dark Knight"), trilogy, Some(1))
    val lehman  = scored(Film("The Lehman Trilogy"), trilogy, Some(2))
    rules.takesNoBill(Seq(knight))((knight -> 0.9, "rule")) shouldBe false
    rules.takesNoBill(Seq(knight, lehman))((lehman -> 0.9, "rule")) shouldBe true
    val plain = scored(Film("The Dark Knight"), MeasuredListing("The Dark Knight"), Some(1))
    rules.takesNoBill(Seq(plain))((plain -> 0.9, "rule")) shouldBe true
  }

  "an event's words" should "be named with the record sharing only them" in {
    val tribute = scored(Film("Straight Talk", year = Some(1992)), MeasuredListing("Straight Talk: A Tribute to Dolly Parton", year = Some(1992)), Some(1))
    rules.onlyTheEventsWords(tribute) shouldBe s"${Acceptance.named(tribute)}: its record shares only the event's words (${tribute.listing.eventWords.mkString(", ")})"
    rules.onlyTheEventsWords(tribute) should startWith("1 Straight Talk (1992): its record shares only the event's words (")
  }

  "a billing naming a performance beside a film" should "name the performance piece the film's titles do not share a word with" in {
    val tribute = scored(Film("Straight Talk", year = Some(1992)), MeasuredListing("Straight Talk: A Tribute to Dolly Parton"), Some(1))
    rules.performedBeside(tribute) shouldBe Some("1 Straight Talk (1992) beside: A Tribute to Dolly Parton")
    rules.performedBeside(scored(Film("Straight Talk", year = Some(1920)), MeasuredListing("Straight Talk: A Tribute to Dolly Parton"), Some(1))) shouldBe None
    rules.performedBeside(scored(Film("Straight Talk"), MeasuredListing("Straight Talk"), Some(1))) shouldBe None
  }

  "a record IMDb lists a billing's piece under" should "be taken only by more than one word of it, unless it is dated" in {
    def titledBy(billing: String, titles: Set[String], year: Option[Int] = None) =
      rules.titledByMoreThanAWord(scored(Film("Legacy", year = year), MeasuredListing(billing), Some(1)).copy(imdbTitled = titles))
    // DE "Friday the 13th: Legacy", a fan film, is not Slade's undated "Legacy" IMDb lists under the billing's last word
    titledBy("Friday the 13th: Legacy", Set("Legacy")) shouldBe false
    titledBy("Friday the 13th: Legacy", Set("Legacy"), year = Some(2020)) shouldBe true
    titledBy("Friday the 13th: Legacy", Set("Friday the 13th")) shouldBe true
    titledBy("Spooked: Ringu", Set("Ring")) shouldBe false
    titledBy("Legacy", Set("Legacy")) shouldBe true
    titledBy("Legacy of Blood", Set("Legacy")) shouldBe true
    titledBy("Friday the 13th: Legacy", Set.empty) shouldBe false
  }

  "a page reused for another billing" should "name the record its copied original title and director stand in, for every film but one the billing names whole" in {
    // DE kinoheld: Kaminwerk's "Teenie Fasching" on Schweikart's "Fasching" (1939), the page's original title and director copied from it
    val listing = MeasuredListing("Teenie Fasching", originalTitle = Some("Fasching"), directors = Seq("Hans Schweikart"))
    val copied  = scored(Film("Fasching", year = Some(1939)), listing, Some(1), "originalTitle" -> Category("match"), "director" -> IdentityMeasures.SamePersonMeasure)
    val named   = scored(Film("Teenie Fasching", year = Some(2001)), listing, Some(2), "title" -> Category("exact"))
    val other   = scored(Film("Fasching Zwei", year = Some(2002)), listing, Some(3), "title" -> Category("partial"))
    def reused(ranked: Seq[Scored], asked: Scored) = rules.reusedPage(acceptance.weighing(ranked), asked)
    reused(Seq(copied, named), copied) shouldBe Some(s"${Acceptance.named(copied)} billed beyond: teenie")
    reused(Seq(copied, named), named) shouldBe None                       // the billing's own whole title may still be taken
    reused(Seq(copied, other), other) shouldBe Some(s"${Acceptance.named(copied)} billed beyond: teenie")
    reused(Seq(named, other), other) shouldBe None                        // no record copied: the page is not reused
  }
}
