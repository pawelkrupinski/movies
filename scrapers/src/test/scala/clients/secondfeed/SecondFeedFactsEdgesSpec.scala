package clients.secondfeed

import clients.tools.{FakeHttpFetch, WriteSecondFeedFacts}
import models.{Cinema, CinemaMovie, GermanCinema}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{CineamoClient, CinemaScraper, KinoheldClient, ListingLedger, SecondFeedFacts}

import java.time.LocalDate
import java.util.concurrent.atomic.AtomicInteger
import scala.util.Success

/** Mutation-targeted edges of [[SecondFeedFacts]] over Cinema Borken's recorded Cineamo and kinoheld.de programmes:
 *  what makes a row bare, which second-feed row is the same screening, and which facts are lent. */
class SecondFeedFactsEdgesSpec extends AnyFlatSpec with Matchers {
  private val Today  = LocalDate.of(2026, 11, 5)
  private val Cinema = new GermanCinema("Cinema Borken", "Cinema Borken")

  private val (_, cineamoId, kinoheldVenue) = WriteSecondFeedFacts.Venues.find(_._1 == "Cinema Borken").getOrElse(fail("no Borken"))
  private val primary: CinemaScraper = new CineamoClient(new FakeHttpFetch(WriteSecondFeedFacts.Dir), cineamoId, Cinema, today = Today)
  private val second: CinemaScraper  = new KinoheldClient(new FakeHttpFetch(WriteSecondFeedFacts.Dir), kinoheldVenue, Cinema, today = Today)
  private val listed  = primary.fetch()
  private val apples  = listed.filter(_.movie.title == "Bad Apples FK").head
  private val applesOnKinoheld = second.fetch().filter(SecondFeedFacts.sameScreening(apples, _)).head

  private def secondReturning(rows: => Seq[CinemaMovie]): CinemaScraper = new CinemaScraper {
    val cinema: Cinema = Cinema
    def scrapeHosts: Set[String] = second.scrapeHosts
    def fetch()(using ListingLedger): Seq[CinemaMovie] = rows
  }

  // ── the second feed is read only when Cineamo bills something bare ───────────────────────────────────────────────

  "SecondFeedFacts" should "not read the second feed for a listing with no bare row, and read it once for one with" in {
    val reads = new AtomicInteger(0)
    val counted = secondReturning { reads.incrementAndGet(); Nil }
    val linkedOnly = new CinemaScraper {
      val cinema: Cinema = Cinema
      def scrapeHosts: Set[String] = primary.scrapeHosts
      def fetch()(using ListingLedger): Seq[CinemaMovie] = listed.filterNot(SecondFeedFacts.bare)
    }
    new SecondFeedFacts(linkedOnly, counted, _ => Success(Nil)).fetch()
    reads.get shouldBe 0
    new SecondFeedFacts(primary, counted, _ => Success(Nil)).fetch()
    reads.get shouldBe 1
  }

  // ── what the second feed lends ───────────────────────────────────────────────────────────────────────────────────

  it should "lend the second feed's facts to bare rows" in {
    val after  = new SecondFeedFacts(primary, second, _ => Success(Nil)).fetch()
    val filled = after.zip(listed).count((a, b) => a != b)
    filled should be > 0
  }

  // ── bare ─────────────────────────────────────────────────────────────────────────────────────────────────────────

  "SecondFeedFacts.bare" should "need every one of: no ids, no page, no director, no runtime, year, countries, nor a differing original title" in {
    SecondFeedFacts.bare(apples) shouldBe true
    SecondFeedFacts.bare(apples.copy(director = Seq("  "))) shouldBe true
    val facts = Seq(
      apples.copy(externalIds = Map("tmdb" -> "1")),
      apples.copy(filmUrl = Some("https://example.org/film")),
      apples.copy(director = Seq("Jonatan Etzler")),
      apples.copy(movie = apples.movie.copy(runtimeMinutes = Some(100))),
      apples.copy(movie = apples.movie.copy(releaseYear = Some(2026))),
      apples.copy(movie = apples.movie.copy(countries = Seq("Germany"))),
      apples.copy(movie = apples.movie.copy(originalTitle = Some("Another Title"))))
    facts.map(SecondFeedFacts.bare) shouldBe Seq.fill(facts.size)(false)
  }

  "SecondFeedFacts.lentBy" should "name only a row whose page is on the second feed's host" in {
    SecondFeedFacts.lentBy(second)(applesOnKinoheld) shouldBe true
    SecondFeedFacts.lentBy(second)(apples) shouldBe false
    SecondFeedFacts.lentBy(second)(apples.copy(filmUrl = Some("https://example.org/film/bad-apples"))) shouldBe false
  }

  // ── lend ─────────────────────────────────────────────────────────────────────────────────────────────────────────

  "SecondFeedFacts.lend" should "leave a row that states a fact of its own as it is, even beside a matching second-feed row" in {
    val stated = apples.copy(director = Seq("Someone Else"))
    SecondFeedFacts.lend(stated, Seq(applesOnKinoheld)) shouldBe theSameInstanceAs(stated)
  }

  it should "lend to a row with one of several showtimes in common" in {
    val wider = apples.copy(showtimes = apples.showtimes ++ apples.showtimes.map(s => s.copy(dateTime = s.dateTime.plusDays(30))))
    SecondFeedFacts.lend(wider, Seq(applesOnKinoheld)).movie.releaseYear shouldBe Some(2026)
  }

  it should "lend an original title the venue does not bill, and none that only restates the billed title" in {
    val distinct = applesOnKinoheld.copy(movie = applesOnKinoheld.movie.copy(originalTitle = Some("Bad Apples Original")))
    SecondFeedFacts.lend(apples, Seq(distinct)).movie.originalTitle shouldBe Some("Bad Apples Original")

    val restated = applesOnKinoheld.copy(movie = applesOnKinoheld.movie.copy(originalTitle = Some("BAD APPLES FK")))
    SecondFeedFacts.lend(apples, Seq(restated)).movie.originalTitle shouldBe apples.movie.originalTitle
  }

  it should "take a year the venue bills from any one of the entry's year and its title's years" in {
    val billed = apples.copy(movie = apples.movie.copy(title = "Bad Apples FK (2026)"))
    val entry  = applesOnKinoheld.copy(movie = applesOnKinoheld.movie.copy(title = "Bad Apples FK (2019)", releaseYear = Some(2026)))
    SecondFeedFacts.lend(billed, Seq(entry)).movie.releaseYear shouldBe Some(2026)
  }
}
