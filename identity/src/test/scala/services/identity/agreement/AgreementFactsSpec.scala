package services.identity.agreement

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{CatalogueId, CatalogueSources}

/** What the listings' own facts vote for the takers' records ([[Agreement.listingVotes]], [[Agreement.factVotes]]), what they
 *  contradict ([[Agreement.contradictedByTheListing]] and its two siblings) and the running time that rules a film out
 *  ([[Agreement.runsShort]]): each over records and listings that differ at the one fact a guard reads. */
class AgreementFactsSpec extends AnyFlatSpec with Matchers {
  import Agreement.{ListingFacts, ListingRuntime}

  private val Jackson    = "Peter Jackson"
  private val Spielberg  = "Steven Spielberg"
  private def record(title: String, year: Option[Int], directors: Seq[String], runtime: Option[Int], ids: Map[String, String] = Map.empty): SourceRecord =
    SourceRecord(Film(title, None, Nil, year, runtime, Option.when(directors.nonEmpty)(directors), None, None), ids)
  private def billed(year: Option[Int], director: Option[String], runtime: Option[Int]): Listing =
    FilmTable.listing(KinoMuza, "The Fellowship", year, director, runtime)
  private def feedListing(year: Option[Int]): Listing =
    billed(year, None, None).copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Webedia.source, "51988")))
  private val fellowship = record("The Fellowship", Some(2001), Seq(Jackson), Some(178))

  "A listing's year and director" should "vote for a record agreeing with every listing that states them, one running time within five minutes beside it" in {
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), Some(183))), Seq(fellowship)) shouldBe Set(ListingFacts, ListingRuntime)
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), Some(184))), Seq(fellowship)) shouldBe Set(ListingFacts)
    // one record of several running as the listing does is enough; every listing stating a running time must
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), Some(183))), Seq(fellowship, record("Other", Some(2001), Seq(Jackson), Some(90)))) shouldBe
      Set(ListingFacts, ListingRuntime)
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), Some(183)), billed(Some(2001), Some(Jackson), Some(100))), Seq(fellowship)) shouldBe Set(ListingFacts)
  }

  it should "credit every listing by one of the records, not by all of them" in {
    val other = record("Other", Some(1990), Seq(Spielberg), None)
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), None)), Seq(fellowship, other)) shouldBe Set(ListingFacts)
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), None)), Seq(other, fellowship)) shouldBe Set(ListingFacts)
  }

  it should "not vote for a record where one of two listings is not credited by it" in {
    val credited = billed(Some(2001), Some(Jackson), None)
    Agreement.listingVotes(Seq(credited, billed(Some(1990), Some(Spielberg), None)), Seq(fellowship)) shouldBe Set.empty
    Agreement.listingVotes(Seq(credited, credited), Seq(fellowship)) shouldBe Set(ListingFacts)
  }

  it should "credit a record by its director and year both: neither alone, nor a running time with another year" in {
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), None)), Seq(record("X", Some(2001), Seq(Spielberg), None))) shouldBe Set.empty
    // the running times agree, the year of the record does not
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), Some(100))), Seq(record("X", Some(1990), Seq(Jackson), Some(100)))) shouldBe Set.empty
    // a record dating the film nowhere is credited by its director only beside running times that agree
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), None)), Seq(record("X", None, Seq(Jackson), Some(100)))) shouldBe Set.empty
    Agreement.listingVotes(Seq(billed(Some(2001), Some(Jackson), Some(100))), Seq(record("X", None, Seq(Jackson), Some(100)))) shouldBe Set(ListingFacts, ListingRuntime)
  }

  it should "need a director or credit-less records and running times that agree before a year alone votes" in {
    // no director on the listing, directors on a record: nothing to credit it by
    Agreement.listingVotes(Seq(billed(Some(2001), None, Some(100))), Seq(record("A", Some(2001), Nil, Some(100)), fellowship.copy(film = fellowship.film.copy(runtime = Some(100))))) shouldBe Set.empty
    // a director and no year is no dated listing, though a record without a year shares it
    Agreement.listingVotes(Seq(billed(None, Some(Jackson), Some(100))), Seq(record("X", None, Seq(Jackson), Some(100)))) shouldBe Set.empty
  }

  it should "credit records that credit no director by the year alone, each listing by one of them" in {
    val undirected = (year: Option[Int]) => record("X", year, Nil, Some(100))
    val listing    = billed(Some(2001), None, Some(100))
    Agreement.listingVotes(Seq(listing), Seq(undirected(Some(2001)))) shouldBe Set(ListingFacts, ListingRuntime)
    Agreement.listingVotes(Seq(listing), Seq(undirected(Some(2001)), undirected(Some(1990)))) shouldBe Set(ListingFacts, ListingRuntime)
    Agreement.listingVotes(Seq(listing), Seq(undirected(None))) shouldBe Set.empty
  }

  "A running time" should "count a cut of the film the table names, by the record's IMDb number or its IMDb cross-id" in {
    // The Fellowship of the Ring, Extended Edition: 228 minutes (tt0120737)
    val listings = Seq(billed(Some(2001), Some(Jackson), Some(228)))
    val theatrical = (film: Film => Film, ids: Map[String, String]) => SourceRecord(film(fellowship.film), ids)
    Agreement.listingVotes(listings, Seq(theatrical(_.copy(imdbNumber = 120737), Map.empty))) shouldBe Set(ListingFacts, ListingRuntime)
    Agreement.listingVotes(listings, Seq(theatrical(identity, Map("imdb" -> "tt0120737")))) shouldBe Set(ListingFacts, ListingRuntime)
    Agreement.listingVotes(listings, Seq(theatrical(identity, Map("imdb" -> "tt0000001")))) shouldBe Set(ListingFacts)
  }

  "A feed's copied facts" should "vote once for the record, where no venue's own facts do" in {
    Agreement.factVotes(Seq(billed(Some(2001), Some(Jackson), None)), Seq(fellowship)) shouldBe Set(ListingFacts)
    val copied = feedListing(Some(2001)).copy(directors = Seq(Jackson))
    Agreement.factVotes(Seq(copied), Seq(fellowship)) shouldBe Set(Agreement.FeedFacts)
    Agreement.factVotes(Seq(copied.copy(year = Some(1990))), Seq(fellowship)) shouldBe Set.empty
    Agreement.factVotes(Seq(billed(Some(1990), Some(Jackson), None)), Seq(fellowship)) shouldBe Set.empty
  }

  "A listing's year or director" should "contradict a record by either alone, and by any one of the listings" in {
    val dated   = record("X", Some(2022), Seq(Jackson), None)
    val ok      = billed(Some(2022), Some(Jackson), None)
    Agreement.contradictedByAnyListing(Seq(billed(Some(1990), Some(Jackson), None)), dated) shouldBe true
    Agreement.contradictedByAnyListing(Seq(billed(Some(2022), Some(Spielberg), None)), dated) shouldBe true
    Agreement.contradictedByAnyListing(Seq(ok, billed(Some(1990), None, None)), dated) shouldBe true
    Agreement.contradictedByAnyListing(Seq(ok), dated) shouldBe false
    Agreement.contradictedByTheListing(Seq(ok, billed(Some(1990), None, None)), dated) shouldBe true
  }

  it should "be a feed catalogue's only where the facts are the feed's, whichever listing carries them" in {
    val dated = record("X", Some(2022), Seq(Jackson), None)
    Agreement.contradictedByTheCatalogue(Seq(billed(Some(2022), None, None), feedListing(Some(1990))), dated) shouldBe true
    Agreement.contradictedByTheCatalogue(Seq(billed(Some(1990), None, None)), dated) shouldBe false
    Agreement.contradictedByTheListing(Seq(feedListing(Some(1990))), dated) shouldBe false
  }

  "A venue running a film short" should "rule out a record by the minutes it falls short of, to the boundary" in {
    def shorter(stated: Int, year: Option[Int], runtime: Int) =
      Agreement.runsShort(Seq(FilmTable.listing(KinoMuza, "Film", runtime = Some(stated))), record("Film", year, Nil, Some(runtime)), Some(2026))
    shorter(80, Some(1993), 94) shouldBe Some(80 -> 94)
    shorter(84, Some(1993), 94) shouldBe None       // exactly ten minutes short is no more than ten
    shorter(83, Some(1993), 94) shouldBe Some(83 -> 94)
    shorter(60, Some(1993), 119) shouldBe Some(60 -> 119)   // a feature's shortest running time counts
    shorter(59, Some(1993), 119) shouldBe None
    shorter(61, Some(1993), 122) shouldBe None      // half the film exactly is no whole film
    shorter(62, Some(1993), 122) shouldBe Some(62 -> 122)
  }

  it should "read only a record dated after the silent era and before this year" in {
    def shorter(year: Option[Int], thisYear: Option[Int]) =
      Agreement.runsShort(Seq(FilmTable.listing(KinoMuza, "Film", runtime = Some(80))), record("Film", year, Nil, Some(94)), thisYear)
    shorter(Some(1937), Some(2026)) shouldBe Some(80 -> 94)
    shorter(Some(1936), Some(2026)) shouldBe None
    shorter(Some(1993), None) shouldBe Some(80 -> 94)
    shorter(Some(2026), Some(2026)) shouldBe None
    shorter(None, Some(2026)) shouldBe None
  }

  it should "say nothing of a slot that screens a part, where the record's titles bill none" in {
    def shorter(listing: Listing, titles: Seq[String]) = Agreement.runsShort(Seq(listing),
      record(titles.head, Some(1993), Nil, Some(94)).copy(film = Film(titles.head, None, titles.tail, Some(1993), Some(94), None, None, None)), Some(2026))
    val partBilled = FilmTable.listing(KinoMuza, "Film – Teil 1", runtime = Some(80)).copy(title = "Film")
    shorter(partBilled, Seq("Film")) shouldBe None
    shorter(partBilled.copy(rawTitle = "Film"), Seq("Film")) shouldBe Some(80 -> 94)
    shorter(partBilled, Seq("Film Teil 1", "Film")) shouldBe Some(80 -> 94)
  }
}
