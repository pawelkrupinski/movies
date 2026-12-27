package services.identity

import models.{CinemaMovie, KinoApollo, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Listing
import services.identity.vocabulary.{ListedCast, ProseWords, ScreeningDays, VenueNames}
import services.movies.SingleCountryNormalizer

import java.time.{LocalDate, LocalDateTime}

/** What a listing reads off its venue's row, and the facts it dates itself by: each field's trimming, the stage-relay
 *  seasons and air days, the equality's blind spots (`movedOutsideEquality`) and the total order's ties. */
class ListingFactsSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val FeedPage = "https://www.kinoheld.de/film/x"

  private def row(title: String, at: Seq[String] = Nil, year: Option[Int] = None, directors: Seq[String] = Nil, runtime: Option[Int] = None,
                  page: Option[String] = None, original: Option[String] = None, countries: Seq[String] = Nil, rating: Option[String] = None,
                  cast: Seq[String] = Nil, synopsis: Option[String] = None): CinemaMovie =
    CinemaMovie(Movie(title, releaseYear = year, runtimeMinutes = runtime, originalTitle = original, countries = countries), KinoApollo,
      None, page, synopsis, cast, directors, at.map(t => Showtime(LocalDateTime.parse(t), None)), ageRating = rating)
  private def listing(title: String, at: String*): Listing = Listing.of(KinoApollo, row(title, at), normalizer)
  private def listingOf(cm: CinemaMovie): Listing = Listing.of(KinoApollo, cm, normalizer)

  private val Samson = "Samson i Dalila"

  "A stage work's season" should "be unset for a year stated, a director credited or a running time given" in {
    listingOf(row(Samson, Seq("2026-12-05T18:55"), year = Some(2020))).broadcastSeason shouldBe None
    listingOf(row(Samson, Seq("2026-12-05T18:55"), directors = Seq("Ana Lee"))).broadcastSeason shouldBe None
    listingOf(row(Samson, Seq("2026-12-05T18:55"), runtime = Some(190))).broadcastSeason shouldBe None
    listing(Samson, "2026-12-05T18:55").broadcastSeason shouldBe Some(2026)
  }

  it should "be screened in only when the stated year is before it, and never from a lean read's season alone" in {
    listingOf(row(Samson, Seq("2026-12-05T18:55"), year = Some(2025))).screenedSeason shouldBe Some(2026)
    listingOf(row(Samson, Seq("2026-12-05T18:55"), year = Some(2026))).screenedSeason shouldBe None
    listing(Samson, "2026-12-05T18:55").copy(screenings = ScreeningDays.ofSeason(LocalDate.of(2026, 12, 5))).screenedSeason shouldBe None
    // a title naming its season, or stating a year, is no relay with its season to find
    listing("Royal Ballet & Opera 2026-27: Romeo and Juliet", "2026-12-05T18:55").screenedSeason shouldBe None
    listing("The Royal Ballet: The Nutcracker (2025)", "2026-12-05T18:55").screenedSeason shouldBe None
  }

  "A relay's air days" should "be its screening days only where its stated year is more than a season before it" in {
    val days = Seq(LocalDate.of(2026, 12, 5))
    listingOf(row(Samson, Seq("2026-12-05T18:55"), year = Some(2025))).airDays shouldBe empty
    listingOf(row(Samson, Seq("2026-12-05T18:55"), year = Some(2024))).airDays shouldBe days
    listingOf(row(Samson, Seq("2026-12-05T18:55"), year = Some(2026))).airDays shouldBe empty
  }

  it should "follow a bracketed year before the season only where no year is stated and a stage work is billed" in {
    val nutcracker = "The Royal Ballet: The Nutcracker (2025)"
    listing(nutcracker, "2026-12-01T19:00").airDays should not be empty
    listingOf(row(nutcracker, Seq("2026-12-01T19:00"), year = Some(2025))).airDays shouldBe empty
    listing("The Royal Ballet: The Nutcracker (2026)", "2026-12-01T19:00").airDays shouldBe empty
    listing("Lalka (2025)", "2026-12-01T19:00").airDays shouldBe empty
  }

  it should "follow a title's season more than one before it, for a stage work only" in {
    listing("Royal Ballet & Opera 2024-25: Romeo and Juliet", "2027-01-10T19:00").airDays should not be empty
    listing("Royal Ballet & Opera 2025-26: Romeo and Juliet", "2027-01-10T19:00").airDays shouldBe empty
    listing("Lalka 2024-25", "2027-01-10T19:00").airDays shouldBe empty
  }

  "A listing's anniversary and relay years" should "be read off its first screening for the titles that bill them" in {
    listing("The Host: 20th Anniversary", "2026-03-01T18:00").anniversaryScreeningYear shouldBe Some(2026)
    listing("Lalka", "2026-03-01T18:00").anniversaryScreeningYear shouldBe None
    val banner = "Royal Opera House: Otello"
    listingOf(row(banner, Seq("2026-03-01T18:00"), directors = Seq("Ana Lee"))).relayScreeningYear shouldBe Some(2026)
    listing(banner, "2026-03-01T18:00").relayScreeningYear shouldBe None
    listingOf(row("Lalka", Seq("2026-03-01T18:00"), directors = Seq("Ana Lee"))).relayScreeningYear shouldBe None
  }

  "A listing" should "say whether it holds its page's facts and whether its venue still bills it" in {
    val own = listing("Lalka", "2026-03-01T18:00")
    (own.pageFacts, own.isKept) shouldBe (false, false)
    (own.copy(facts = Listing.Facts.WithPage).pageFacts, own.asKept.isKept) shouldBe (true, true)
    (own.asKept.pageFacts, own.copy(facts = Listing.Facts.WithPage).isKept) shouldBe (false, false)
  }

  "A listing's sort key" should "join its ten fields with NUL" in {
    listing("Lalka", "2026-03-01T18:00").sortKey.count(_ == '\u0000') shouldBe 9
  }

  "What a listing's equality leaves out" should "be what moved when only the poster, names, words or known days differ" in {
    val base = listing(Samson, "2026-12-05T18:55")
    def moved(now: Listing) = Listing.movedOutsideEquality(base, now)
    moved(base) shouldBe false
    moved(base.copy(poster = Some("https://a/p.jpg"))) shouldBe true
    moved(base.copy(names = VenueNames.of(Seq("Ana Lee")))) shouldBe true
    moved(base.copy(words = ProseWords.ofProse(Seq("Ana Lee")))) shouldBe true
    moved(listing(Samson, "2026-12-05T18:55", "2026-12-06T18:55")) shouldBe true
    // days count only where both sides know them
    moved(base.copy(screenings = ScreeningDays.None)) shouldBe false
    moved(base.copy(screenings = ScreeningDays.Unknown)) shouldBe false
    Listing.movedOutsideEquality(base.copy(screenings = ScreeningDays.None), base) shouldBe false
    Listing.movedOutsideEquality(base.copy(screenings = ScreeningDays.Unknown), base) shouldBe false
  }

  "A republished listing" should "be held under the held one's own key, only when equal to it and moved" in {
    val held = listing(Samson, "2026-12-05T18:55")
    val now  = listing(Samson, "2026-12-05T18:55", "2026-12-06T18:55")
    val moved = Listing.republishedAs(held, now)
    moved.map(_.screenings) shouldBe Some(now.screenings)
    moved.map(_.key).get should be theSameInstanceAs held.key
    Listing.republishedAs(held, held) shouldBe None
    Listing.republishedAs(held, held.copy()) shouldBe None
    Listing.republishedAs(held, listing("Lalka", "2026-12-05T18:55", "2026-12-06T18:55")) shouldBe None
  }

  "A listing read off a row" should "trim its page, original title, countries and certificate, and keep none blank" in {
    val l = listingOf(row("Lalka", page = Some(" https://a/b "), original = Some(" Doll "), countries = Seq(" PL", "", "FR", "PL "), rating = Some(" 15 ")))
    (l.page, l.originalTitle, l.countries, l.certificate) shouldBe (Some("https://a/b"), Some("Doll"), Seq("FR", "PL"), Some("15"))
    val blank = listingOf(row("Lalka", page = Some("  "), original = Some(" "), countries = Seq(" "), rating = Some(" ")))
    (blank.page, blank.originalTitle, blank.countries, blank.certificate) shouldBe (None, None, Nil, None)
  }

  it should "keep a positive running time only" in {
    listingOf(row("Lalka", runtime = Some(0))).runtime shouldBe None
    listingOf(row("Lalka", runtime = Some(1))).runtime shouldBe Some(1)
  }

  it should "read the cast and the names its synopsis and cast give only where the venue's own" in {
    val cast = Seq("Ana Lee", "Bo Kee")
    listingOf(row("Lalka", cast = cast)).listedCast shouldBe ListedCast.of(cast)
    listingOf(row("Lalka")).listedCast shouldBe ListedCast.None
    listingOf(row("Lalka", cast = cast, page = Some(FeedPage))).listedCast shouldBe ListedCast.None
    listingOf(row("Lalka", cast = cast)).names shouldBe VenueNames.of(Nil, cast)
    listingOf(row("Lalka", synopsis = Some("Ana Lee walks"))).names shouldBe VenueNames.of(Seq("Ana Lee walks"), Nil)
    listingOf(row("Lalka")).names shouldBe VenueNames.None
    listingOf(row("Lalka", cast = cast, synopsis = Some("Ana Lee walks"), page = Some(FeedPage))).names shouldBe VenueNames.None
    listingOf(row("Lalka", synopsis = Some("Ana Lee walks"))).words shouldBe ProseWords.ofProse(Seq("Ana Lee walks"))
    listingOf(row("Lalka", synopsis = Some("Ana Lee walks"), page = Some(FeedPage))).words shouldBe ProseWords.None
  }

  it should "read a performance year off the venue's own synopsis only" in {
    val text = Some("Recorded at the 2019 performance in London")
    listingOf(row("Lalka", synopsis = text)).performanceYear shouldBe Some(2019)
    listingOf(row("Lalka", synopsis = text, page = Some(FeedPage))).performanceYear shouldBe None
  }

  "A director credit" should "split only where every part reads as a name" in {
    Listing.credited("Arash T. Riahi & Verena Soltiz") shouldBe Seq("Arash T. Riahi", "Verena Soltiz")
    Listing.credited("Ana Lee i Bo Kee") shouldBe Seq("Ana Lee", "Bo Kee")
    Listing.credited("Ana Lee, Bo Kee, Cy Dee") shouldBe Seq("Ana Lee", "Bo Kee", "Cy Dee")
    Listing.credited("Ana Lee & Bo") shouldBe Seq("Ana Lee & Bo")
    Listing.credited("Ana Lee i Bo Kee: scenografia") shouldBe Seq("Ana Lee i Bo Kee: scenografia")
    Listing.credited(" Ana Lee ") shouldBe Seq("Ana Lee")
  }

  "Listings tied on every field" should "be ordered by their countries, joined so no two sets read alike" in {
    val a = listing("Lalka", "2026-03-01T18:00").copy(countries = Seq("A", "BC"))
    val b = a.copy(countries = Seq("AB", "C"))
    Listing.ordering.compare(a, b) should be < 0
    Listing.ordering.compare(b, a) should be > 0
    Listing.ordering.compare(a, a.copy()) shouldBe 0
    Listing.ordering.compare(a.copy(countries = Seq("FR")), a.copy(countries = Seq("PL"))) should be < 0
  }
}
