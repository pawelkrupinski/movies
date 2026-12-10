package clients.curzon

import clients.tools.{FakeHttpFetch, FixtureFile}
import models.UkRoster
import org.scalatest.{LoneElement, OptionValues}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.ScrapeHorizon
import services.cinemas.uk.{CurzonClient, CurzonParser, VistaAuthHarvester, VistaBearer, VistaChain, VistaOcapi, VistaSiteId}

import java.time.{LocalDate, LocalDateTime}

/**
 * Replays REAL captured Curzon `digital-api.curzon.com/ocapi/v1` payloads (site SOH1, Curzon Soho, harvested 2026-12-03)
 * from disk: the site roster, one venue's `film-screening-dates`, one date's `showtimes`, and the token-bearing www
 * page (its signature redacted). Curzon's Vista ocapi has Odeon's shape, so [[CurzonClient]] is [[services.cinemas.uk.VistaClient]]
 * over Curzon's [[VistaChain]]; this spec pins what is Curzon's (addresses, ids, the plan over its days). NEVER hits
 * the network.
 */
class CurzonClientSpec extends AnyFlatSpec with Matchers with OptionValues with LoneElement {

  private val cinema = UkRoster("CurzonSoho")
  private val siteId = "SOH1"
  private val date   = LocalDate.of(2026, 12, 4)

  private val fixtureBase = "test/resources/fixtures/curzon/digital-api.curzon.com/ocapi/v1"

  "parseSites" should "read Curzon's site roster with ids and names" in {
    val sites = CurzonParser.parseSites(FixtureFile.read(s"$fixtureBase/sites.json"))
    sites.size shouldBe 15
    sites.find(_.id == siteId).value.name shouldBe "Soho"
  }

  "parseScreeningDates" should "read the venue's business dates, deduped + sorted, out to the advance bookings" in {
    val dates = CurzonParser.parseScreeningDates(FixtureFile.read(s"$fixtureBase/film-screening-dates.json"), VistaSiteId(siteId))
    dates.size shouldBe 37
    dates.head shouldBe LocalDate.of(2026, 12, 4)
    dates.last shouldBe LocalDate.of(2027, 3, 5)
    dates shouldBe dates.sorted
  }

  private val movies =
    CurzonParser.parseShowtimes(FixtureFile.read(s"$fixtureBase/showtimes/by-business-date/2026-12-05.json"), cinema, VistaSiteId(siteId))

  "parseShowtimes" should "produce one row per film on the day, with Curzon's film facts" in {
    movies.map(_.movie.title) should contain theSameElementsAs
      Seq("I See Buildings Fall Like Lightning", "Minotaur", "RFF 2026: 12:08 East of Bucharest", "You Can See Everything")
    val buildings = movies.find(_.movie.title.startsWith("I See Buildings")).value
    buildings.movie.runtimeMinutes.value shouldBe 109
    buildings.movie.genres should contain("Drama")
    buildings.ageRating.value shouldBe "15"
    buildings.trailerUrl.value should include("youtube.com")
    buildings.synopsis.value should include("Childhood friends")
    buildings.director should not be empty
    buildings.cast should not be empty
    buildings.externalIds shouldBe Map("curzon" -> "HO00007416")
  }

  it should "bound each film's year by the release date Curzon states, and state no year of its own" in {
    movies.map(m => m.movie.title -> m.movie.releaseYearUpperBound).toMap shouldBe Map(
      "I See Buildings Fall Like Lightning" -> Some(2026), "Minotaur" -> Some(2026),
      "RFF 2026: 12:08 East of Bucharest" -> Some(2026), "You Can See Everything" -> Some(2026))
    movies.flatMap(_.movie.releaseYear) shouldBe empty
  }

  it should "give each film its poster on Curzon's Vista CDN and no film page it cannot derive" in {
    val buildings = movies.find(_.movie.title.startsWith("I See Buildings")).value
    buildings.posterUrl.value shouldBe "https://curzn-digital-cdn.app.vista.co/media/entity/get/FilmPosterGraphic/HO00007416?width=480"
    movies.flatMap(_.filmUrl) shouldBe empty
  }

  it should "map a screening to a local date-time with Curzon's seat-picker URL, screen and format tags" in {
    val festival = movies.find(_.movie.title.startsWith("RFF 2026")).value
    val showing  = festival.showtimes.loneElement
    showing.dateTime shouldBe LocalDateTime.of(2026, 12, 5, 18, 30)
    showing.bookingUrl.value shouldBe "https://www.curzon.com/ticketing/seats/SOH1-58073/"
    showing.room.value shouldBe "Screen 1"
    showing.format should contain("35mm")
    showing.format should not contain "Screening followed by a Q&A"
  }

  private val fake = new FakeHttpFetch("curzon")

  private def client(today: LocalDate = date, bearer: VistaBearer = VistaBearer.fixed(Some("test-bearer"))) =
    new CurzonClient(new VistaOcapi(VistaChain.Curzon, fake, bearer), VistaSiteId(siteId), cinema, today = today)

  "planChunks" should "plan exactly the days Curzon's own date list names, none invented" in {
    val days = client().planChunks()
    days.size shouldBe 37
    days.head shouldBe "2026-12-04"
    days.last shouldBe "2027-03-05"
    days shouldBe days.sorted
  }

  it should "drop only the days already past, and bound the rest at the scrape horizon alone" in {
    val onTheLastDay = LocalDate.of(2027, 3, 5)
    client(today = onTheLastDay).planChunks() shouldBe Seq("2027-03-05")
    client(today = onTheLastDay.plusDays(1)).planChunks() shouldBe empty
    client().planChunks().last should be <= date.plusDays(ScrapeHorizon.MaxDays.toLong).toString
  }

  "fetchChunk" should "parse one day's showtimes over the same ocapi" in {
    client().fetchChunk("2026-12-05").map(_.movie.title) should contain("Minotaur")
  }

  it should "throw rather than read an empty listing when no bearer was harvested" in {
    an[IllegalStateException] should be thrownBy client(bearer = VistaBearer.fixed(None)).planChunks()
  }

  "the client" should "scrape Curzon's api host and key its source on the venue's site" in {
    val c = client()
    c.scrapeHosts shouldBe Set("digital-api.curzon.com")
    c.sourceKey.value should endWith(s"/sites/$siteId")
    c.listingFeed shouldBe services.cinemas.common.ListingFeed.Chain
  }

  "The harvest page" should "carry the bearer the harvester reads and the chain's own Vista CDN" in {
    val page  = FixtureFile.read("test/resources/fixtures/curzon/www.curzon.com/venues/soho/page.html")
    val token = VistaAuthHarvester.extractToken(page).value
    VistaAuthHarvester.jwtExpiryMillis(token).value shouldBe 1796376222000L
    page should include(VistaChain.Curzon.posterCdn)
    VistaChain.Curzon.tokenPageUrl shouldBe "https://www.curzon.com/venues/soho/"
  }
}
