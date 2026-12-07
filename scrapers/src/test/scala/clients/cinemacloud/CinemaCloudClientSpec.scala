package clients.cinemacloud

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.CinemaScraperCatalog
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.CinemaCloudClient
import models.VenueClock

import scala.jdk.CollectionConverters.*

/**
 * Replays the REAL pages of the three CinemaCloud cinema sites (2026-12-06): each venue's `/whats-on` and a few film pages, with
 * their scripts, styles and comments removed. NEVER hits the network.
 */
class CinemaCloudClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at       = Instant.parse("2026-12-06T10:00:00Z")
  private val barnes   = "https://www.olympiccinema.com"
  private val station  = "https://www.thecinemainthepowerstation.com"
  private val asked    = new ConcurrentLinkedQueue[String]
  private val http     = new FakeHttpFetch("cinemacloud") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(origin: String, venue: String, now: Instant = at) = new CinemaCloudClient(http, origin, UkRoster(venue), () => now, http)
  private val olympic: Seq[CinemaMovie] = client(barnes, "OlympicCinemaBarnes").fetch()

  private def film(title: String): CinemaMovie = olympic.find(_.movie.title == title).value

  "Olympic Barnes" should "be the days' page once, then each film's page once, never a request per day" in {
    val requests = asked.asScala.toSeq
    requests.head shouldBe s"$barnes/whats-on"
    requests.tail should contain theSameElementsAs olympic.flatMap(_.filmUrl)
    requests.tail.distinct should have size 23
  }

  it should "cover every day its DATE tab prints, to the last one on sale in January" in {
    val shows = olympic.flatMap(_.showtimes)
    olympic should have size 23
    shows should have size 85
    shows.map(_.dateTime.toLocalDate).distinct should have size 21
    shows.map(_.dateTime).min shouldBe LocalDateTime.of(2026, 12, 6, 13, 10)
    shows.map(_.dateTime).max shouldBe LocalDateTime.of(2027, 1, 14, 19, 30)
  }

  it should "link each time to its booking page and keep the film's page and certificate" in {
    val homeAlone = film("Home Alone")
    homeAlone.filmUrl.value shouldBe s"$barnes/film/Home-Alone"
    homeAlone.ageRating shouldBe Some("PG")
    homeAlone.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 12, 11, 30), LocalDateTime.of(2026, 12, 23, 14, 30))
    homeAlone.showtimes.map(_.bookingUrl.value) shouldBe Seq("https://web1.empire.mycloudcinema.com/#/book/64071", "https://web1.empire.mycloudcinema.com/#/book/64078")
    film("Focker-In-Law").ageRating shouldBe Some("12A")
  }

  it should "keep what a button says of its screening as the format, but not how many seats are left" in {
    val dune = film("Dune: Part Three").showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 15, 20, 0)).value
    dune.format shouldBe List("Preview Screening")
    dune.bookingUrl.value shouldBe "https://web1.empire.mycloudcinema.com/#/book/60970/preview-screening"
    film("Maverick: The Epic Adventures of David Lean").showtimes.flatMap(_.format) should contain ("Q&A")
    film("Focker-In-Law").showtimes.flatMap(_.format) should contain ("Babes in Arms")
    film("Home Alone").showtimes.flatMap(_.format) shouldBe Nil
    olympic.flatMap(_.showtimes).flatMap(_.format).toSet should not contain ("Last Few")
  }

  it should "place a day printed without a year in the year its weekday falls in" in {
    film("NT Live: Hay Fever").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 14, 19, 30))
  }

  it should "leave out a certificate the venue has not set" in {
    film("NT Live: Hay Fever").ageRating shouldBe None
  }

  it should "leave out days before the day it is asked on" in {
    val later = client(barnes, "OlympicCinemaBarnes", Instant.parse("2026-12-20T10:00:00Z")).fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 20)
  }

  "The same template on the other two sites" should "read each venue's own page" in {
    val powerStation = client(station, "TheCinemaInThePowerStation").fetch()
    val selfridges   = client("https://www.thecinemaatselfridges.com", "TheCinemaAtSelfridges").fetch()
    powerStation should have size 18
    powerStation.flatMap(_.showtimes) should have size 159
    selfridges should have size 10
    selfridges.flatMap(_.showtimes) should have size 107
    selfridges.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 24)
    powerStation.flatMap(_.filmUrl).forall(_.startsWith(s"$station/film/")) shouldBe true
  }

  it should "fail the scrape on a page with no day sections" in {
    val shell = new FakeHttpFetch("cinemacloud") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new CinemaCloudClient(shell, barnes, UkRoster("OlympicCinemaBarnes"), () => at, shell).fetch()
  }

  // ── the film page ──

  "A film's page" should "give every detail the listing lacks" in {
    val homeAlone = film("Home Alone")
    homeAlone.synopsis.value should startWith ("Eight-year-old Kevin McCallister makes the most of the situation")
    homeAlone.synopsis.value should endWith ("before Christmas Day.")
    homeAlone.director shouldBe Seq("Chris Columbus")
    homeAlone.cast shouldBe Seq("Joe Pesci", "Macaulay Culkin", "Daniel Stern", "John Heard")
    homeAlone.movie.runtimeMinutes shouldBe Some(103)
    homeAlone.movie.countries shouldBe Seq("United States")
    homeAlone.movie.genres shouldBe Seq("Comedy", "Family")
    homeAlone.ageRating shouldBe Some("PG")
    homeAlone.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=jEDaVHmw7r4"
    homeAlone.posterUrl.value shouldBe "https://m.cinemacloud.co.uk/imageFilm/86_7_2.jpg"
  }

  it should "give the badge year as an upper bound only, never as the release year: it may be a re-release or an opening" in {
    film("Home Alone").movie.releaseYearUpperBound shouldBe Some(1990)
    film("NT Live: Hay Fever").movie.releaseYearUpperBound shouldBe Some(2027)
    film("Focker-In-Law").movie.releaseYearUpperBound shouldBe Some(2026)
    olympic.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    olympic.flatMap(_.movie.releaseYearUpperBound) should have size 23
  }

  it should "read an event recording's running time off its badge" in {
    film("NT Live: Hay Fever").movie.runtimeMinutes shouldBe Some(120)
  }

  it should "be read at the venue's own host" in {
    asked.clear()
    val powerStation = client(station, "TheCinemaInThePowerStation").fetch()
    powerStation.find(_.movie.title == "Focker-In-Law").value.director shouldBe Seq("Michael Lerman", "John Hamburg", "Mike Gunther")
    asked.asScala.toSeq.tail.foreach(_ should startWith (s"$station/film/"))
  }

  // ── the catalogue's wiring: a film's page is read once, not on every scrape ──

  "The catalogue's CinemaCloud venue" should "read each film's page once, then reuse it: the second scrape asks for the days only" in {
    val requests = new ConcurrentLinkedQueue[String]
    val counted  = new FakeHttpFetch("cinemacloud") { override def get(url: String): String = { requests.add(url); super.get(url) } }
    val catalog  = new CinemaScraperCatalog(counted, VenueClock.fixedOn(LocalDate.of(2026, 12, 6)), java.time.Clock.fixed(at, java.time.ZoneOffset.UTC))
    val venue    = catalog.all.collect { case cloud: CinemaCloudClient if cloud.sourceUrl.contains(s"$barnes/") => cloud }.head

    val first = venue.fetch()
    val firstRequests = requests.asScala.toSeq
    requests.clear()
    val second = venue.fetch()

    firstRequests.filter(_.contains("/film/")).distinct should have size 23
    requests.asScala.toSeq shouldBe Seq(s"$barnes/whats-on")
    second shouldBe first
  }
}
