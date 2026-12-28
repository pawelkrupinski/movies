package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import Measure.{Category, Missing, Number}
import IdentityMeasures.{ListingListing, MissingFilm, MissingListing}

/** The edges of the measurement sets: which measures are facts, the certificate's gaps, the runtime contradiction, what a
 *  listing's own measurements agree or deny, and the names and categories of the listing-listing measures. */
class IdentityMeasuresEdgesSpec extends AnyFlatSpec with Matchers {
  import IdentityMeasures.*

  private def certificate(own: Option[String], film: Film, country: Option[String], title: String = "exact") =
    certificateRelation(MeasuredListing("Obsession", certificate = own), film, country, Category(title))

  "a certificate relation" should "be missing where the country has no scale, or no own certificate, or no film's" in {
    val film = Film("Obsession", certificates = Some("GB=15"))
    certificate(Some("15"), film, Some("PL")) shouldBe Missing("unrated")
    certificate(Some("15"), film, None) shouldBe Missing("unrated")
    certificate(None, film, Some("GB")) shouldBe MissingListing
    certificate(Some("15"), Film("Obsession"), Some("GB")) shouldBe MissingFilm
    certificate(Some("15"), film, Some("GB"), "fragment") shouldBe Missing("piece")
    certificate(None, film, Some("GB"), "fragment") shouldBe MissingListing
  }

  it should "stand the gap of two steps near both ways, and three steps below or above" in {
    def gap(own: String, rated: String) = certificate(Some(own), Film("Obsession", certificates = Some(s"GB=$rated")), Some("GB"))
    gap("PG", "15") shouldBe Category("near")
    gap("15", "PG") shouldBe Category("near")
    gap("PG", "18") shouldBe Category("below")
    gap("18", "PG") shouldBe Category("above")
  }

  "the fact measures" should "leave out the title, the priors, the pooled count and the certificate guard" in {
    FactMeasures should contain allOf ("year.delta", "director", "runtime.delta", "country", "originalTitle")
    FactMeasures should not contain allOf ("title", "numeral", "certificate", "search.rank")
    ListingFactMeasures should contain allOf ("year.delta", "director", "originalTitle", "chainId")
    ListingFactMeasures should not contain "title"
    ListingFactMeasures should not contain "venue"
  }

  "the facts compared" should "be the fact measures of the scope that are missing on neither side" in {
    val m = Map("title" -> Category("exact"), "director" -> Category("same"), "year.delta" -> MissingListing, "venue" -> Category("same"))
    comparedFacts("listingFilm", m) shouldBe Map("director" -> Category("same"))
    comparedFacts(ListingListing, m) shouldBe Map("director" -> Category("same"))
    comparedFacts("listingFilm", Map("venue" -> Category("same"), "chainId" -> Category("same"))) shouldBe empty
    comparedFacts(ListingListing, Map("chainId" -> Category("same"))) shouldBe Map("chainId" -> Category("same"))
    comparesAFact("listingFilm", m) shouldBe true
    comparesAFact("listingFilm", Map("title" -> Category("exact"))) shouldBe false
    comparesAFact(ListingListing, Map("venue" -> Category("same"))) shouldBe false
  }

  "a runtime contradiction" should "be a gap of thirty minutes either way, no less" in {
    def contradicts(delta: Double) = runtimeContradicts(Map("runtime.delta" -> Number(delta)))
    contradicts(30) shouldBe true
    contradicts(-30) shouldBe true
    contradicts(29) shouldBe false
    contradicts(-29) shouldBe false
    runtimeContradicts(Map("runtime.delta" -> MissingListing)) shouldBe false
    runtimeContradicts(Map.empty) shouldBe false
  }

  "a listing's own agreement" should "name the year, director and original title that agree, and the ones that deny" in {
    ownAgreement(Map("year.distance" -> Number(1))) shouldBe (Set("year"), Set.empty[String])
    ownAgreement(Map("year.distance" -> Number(2))) shouldBe (Set.empty[String], Set("year"))
    ownAgreement(Map("titleYear.delta" -> Number(1))) shouldBe (Set("year"), Set.empty[String])
    ownAgreement(Map("titleYear.delta" -> Number(-1))) shouldBe (Set("year"), Set.empty[String])
    ownAgreement(Map("titleYear.delta" -> Number(2))) shouldBe (Set.empty[String], Set.empty[String])
    ownAgreement(Map("director" -> SamePersonMeasure)) shouldBe (Set("director"), Set.empty[String])
    ownAgreement(Map("director" -> Category("different"))) shouldBe (Set.empty[String], Set("director"))
    ownAgreement(Map("director" -> Category("partial"))) shouldBe (Set.empty[String], Set.empty[String])
    ownAgreement(Map("originalTitle" -> Category("match"))) shouldBe (Set("originalTitle"), Set.empty[String])
    ownAgreement(Map("originalTitle" -> Category("disjoint"))) shouldBe (Set.empty[String], Set("originalTitle"))
    ownAgreement(Map("originalTitle" -> Category("overlap"))) shouldBe (Set.empty[String], Set.empty[String])
    ownAgreement(Map("year.distance" -> Number(5), "titleYear.delta" -> Number(0), "director" -> SamePersonMeasure,
      "originalTitle" -> Category("disjoint"))) shouldBe (Set("year", "director"), Set("year", "originalTitle"))
  }

  "the listing-listing measures" should "name each measure, and what two chains and two venues share" in {
    val a = MeasuredListing("Lalka")
    def measures(venues: Venues, chain: SharedChainId) = listingListing(a, a, venues, chain)
    measures(Venues.Same, SharedChainId.Same)("venue") shouldBe Category("same")
    measures(Venues.Different, SharedChainId.Different)("venue") shouldBe Category("different")
    measures(Venues.Same, SharedChainId.Same)("chainId") shouldBe Category("same")
    measures(Venues.Same, SharedChainId.Different)("chainId") shouldBe Category("different")
    measures(Venues.Same, SharedChainId.Unshared)("chainId") shouldBe Missing("no-shared-namespace")
    measures(Venues.Same, SharedChainId.Same).keySet shouldBe
      Set("title", "originalTitle", "year.delta", "titleYear.delta", "season.delta", "director", "runtime.delta", "venue", "chainId")
  }

  it should "read the year in each listing's title and its season apart" in {
    val a = MeasuredListing("Lalka (1968)", year = None)
    val b = MeasuredListing("Lalka (1970)", year = None)
    listingListing(a, b, Venues.Same, SharedChainId.Unshared)("titleYear.delta") shouldBe Number(2)
    val c = MeasuredListing("Lalka 2024/25")
    val d = MeasuredListing("Lalka 2026/27")
    listingListing(c, d, Venues.Same, SharedChainId.Unshared)("season.delta") shouldBe Number(2)
  }

  it should "call the pair's title an exact one when either names the other's by its original or alternative title, else the forward relation" in {
    def title(a: MeasuredListing, b: MeasuredListing) = listingListing(a, b, Venues.Same, SharedChainId.Unshared)("title")
    title(MeasuredListing("Lalka"), MeasuredListing("Lalka")) shouldBe Category("exact")
    title(MeasuredListing("Lalka"), MeasuredListing("Astra Seniora - Lalka")) shouldBe Category("segment")
    title(MeasuredListing("Astra Seniora - Lalka"), MeasuredListing("Lalka")) shouldBe Category("segment")
    title(MeasuredListing("Lalka"), MeasuredListing("Zzzz Yyyy", originalTitle = Some("Lalka"))) shouldBe Category("exact")
    title(MeasuredListing("Lalka"), MeasuredListing("Zzzz Yyyy", rawTitle = Some("Lalka"))) shouldBe Category("exact")
    title(MeasuredListing("Lalka Qqqq"), MeasuredListing("Lalka")) shouldBe Category("decorated")
    title(MeasuredListing("Lalka Qqqq"), MeasuredListing("Dolly Qqqq")) shouldBe Category("overlap")
  }

  "a listing's credits of the directors left" should "be its own parsed credits when none is taken out, and new ones when one is" in {
    val l = MeasuredListing("Lalka", directors = Seq("Jan Kowalski", "Anna Nowak"))
    l.creditsOf(l.directors) should be theSameInstanceAs l.directorCredits
    l.creditsOf(Seq("Anna Nowak")) should not be theSameInstanceAs(l.directorCredits)
    l.creditsOf(Seq("Anna Nowak")).names shouldBe Seq("Anna Nowak")
    l.creditsOf(Nil).isEmpty shouldBe true
  }

  "the director measure" should "be missing from the listing when it credits none, and from the film when it has no credits" in {
    def director(directors: Seq[String], film: Film) = listingFilm(MeasuredListing("Lalka", directors = directors), film, None, 0, 0)("director")
    director(Nil, Film("Lalka")) shouldBe MissingListing
    director(Seq("  "), Film("Lalka")) shouldBe MissingListing
    director(Seq("Wojciech Has"), Film("Lalka")) shouldBe MissingFilm
    director(Seq("Wojciech Has"), Film("Lalka", directors = Some(Seq("Wojciech Has")))) shouldBe SamePersonMeasure
    director(Seq("Wojciech Has"), Film("Lalka", directors = Some(Seq("Andrzej Wajda")))) shouldBe Category("different")
  }

  "the country measure" should "weigh a mismatch against a concert's director-less record apart" in {
    val concert = Film("André Rieu Live Concert", directors = Some(Nil), countries = Some(Seq("NL")))
    val film = Film("Lalka", directors = Some(Seq("Wojciech Has")), countries = Some(Seq("NL")))
    def country(f: Film) = listingFilm(MeasuredListing("André Rieu Live Concert", countries = Seq("US")), f, None, 0, 0)("country")
    country(concert) shouldBe ConcertMismatch
    country(film) should not be ConcertMismatch
    listingFilm(MeasuredListing("Lalka"), film, Some(3), 4, 5)("search.rank") shouldBe Number(3)
    listingFilm(MeasuredListing("Lalka"), film, None, 4, 5)("search.rank") shouldBe Missing("not-returned")
  }

  "the original title measure" should "stay silent beside a film the title names when it only repeats the title or its tag" in {
    def original(l: MeasuredListing, f: Film) = listingFilm(l, f, None, 0, 0)("originalTitle")
    val film = Film("Lalka")
    original(MeasuredListing("Lalka", originalTitle = Some("Lalka")), film) shouldBe Category("match")
    original(MeasuredListing("Lalka", originalTitle = Some("Zzzz Yyyy")), film) shouldBe a [Category]
    original(MeasuredListing("Lalka", originalTitle = Some("  ")), film) shouldBe MissingListing
    original(MeasuredListing("Lalka", originalTitle = Some("OmU: Lalka")), film) shouldBe MissingListing
  }
}
