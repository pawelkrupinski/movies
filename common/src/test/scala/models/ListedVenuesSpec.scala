package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `ListedVenues`: a scraped venue is always listed; an unscraped one only while it has a showtime to come. */
class ListedVenuesSpec extends AnyFlatSpec with Matchers {

  private val london                    = City.all.find(c => c.isSplit && c.cinemas.size > 3).get
  private val Seq(dark, lit, scraped)   = london.cinemas.take(3)
  private val unscraped                 = Set(dark.displayName, lit.displayName)

  "ListedVenues.of" should "drop an unscraped venue with no showtime to come" in {
    ListedVenues.of(london, unscraped, Set(lit)).cinemas should not contain dark
  }

  it should "keep an unscraped venue that still has a showtime to come" in {
    ListedVenues.of(london, unscraped, Set(lit)).cinemas should contain (lit)
  }

  it should "keep a scraped venue with no showtime at all, as it always was" in {
    ListedVenues.of(london, unscraped, Set.empty).cinemas should contain (scraped)
    ListedVenues.of(london, unscraped, Set.empty).cinemas.toSet shouldBe (london.cinemas.toSet - dark - lit)
  }

  it should "drop the venue from its area too, keeping the areas a partition of the listed venues" in {
    val venues = ListedVenues.of(london, unscraped, Set(lit))
    venues.areas.flatMap(_.cinemas) should not contain dark
    venues.areas.flatMap(_.cinemas).toSet shouldBe venues.cinemas.toSet
    venues.areas.foreach(_.cinemas should not be empty)
  }

  it should "list every venue when nothing is unscraped" in {
    ListedVenues.of(london, Set.empty[String], Set.empty).cinemas shouldBe london.cinemas
  }

  "ListedVenues.named" should "restrict a city to the venues a page was handed" in {
    val venues = ListedVenues.named(london, Seq(lit.displayName))
    venues.cinemas shouldBe Seq(lit)
    venues.areas.flatMap(_.cinemas) shouldBe Seq(lit)
  }

  "UnscrapedVenues" should "name only venues of a roster" in {
    val rostered = City.all.flatMap(_.cinemas).map(_.displayName).toSet
    UnscrapedVenues.all.map(_.venue).filterNot(rostered) shouldBe empty
  }
}
