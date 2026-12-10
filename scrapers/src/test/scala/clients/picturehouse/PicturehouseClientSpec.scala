package clients.picturehouse

import java.time.{Instant, LocalDate}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import clients.tools.FixtureFile
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{FilmDetail, ListingFeed}
import services.cinemas.uk.{PicturehouseCinemaId, PicturehouseClient, PicturehouseParser, PicturehouseSchedule}
import tools.GetOnlyHttpFetch

/**
 * Replays a REAL captured Picturehouse `POST /api/scheduled-movies-ajax` answer (2026-12-03, trimmed to 11 of its 235
 * films and so 31 of its 6,060 sessions, nothing else altered) from disk: the parser, the per-cinema cut and the
 * shared schedule fetch. NEVER hits the network.
 */
class PicturehouseClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val body  = FixtureFile.read("test/resources/fixtures/picturehouse/www.picturehouses.com/api/scheduled-movies-ajax.json")
  private val today = LocalDate.of(2026, 12, 3)
  private val at    = Instant.parse("2026-12-03T10:00:00Z")
  private val films = PicturehouseParser.parse(body)

  private val littleTheatre = UkRoster("LittleTheatrePicturehouse")
  private val cameo         = UkRoster("TheCameoPicturehouse")

  private def serving(answer: => String, posts: AtomicInteger = new AtomicInteger(0)): GetOnlyHttpFetch = new GetOnlyHttpFetch {
    def get(url: String): String = throw new UnsupportedOperationException(url)
    override def post(url: String, requestBody: String, contentType: String): String = {
      url shouldBe "https://www.picturehouses.com/api/scheduled-movies-ajax"
      posts.incrementAndGet()
      answer
    }
  }

  private val noPages: GetOnlyHttpFetch = new GetOnlyHttpFetch { def get(url: String): String = throw new UnsupportedOperationException(url) }

  "parse" should "read every film with its sessions across cinemas" in {
    films.size shouldBe 11
    films.flatMap(_.sessions).size shouldBe 31
    films.flatMap(_.sessions).map(_.cinemaId.value).distinct.sorted shouldBe
      Seq("001", "002", "003", "004", "005", "008", "010", "013", "017", "018", "019", "021", "022", "029", "030", "031", "032")
  }

  it should "refuse an answer that is not a success rather than read it as an empty programme" in {
    an[IllegalArgumentException] should be thrownBy PicturehouseParser.parse("""{"response":"error","movies":[]}""")
  }

  "moviesAt" should "cut one cinema's listing: its sessions only, a film left with none dropped" in {
    val movies = PicturehouseParser.moviesAt(films, PicturehouseCinemaId("003"), littleTheatre, today)
    movies.map(_.movie.title) should contain theSameElementsAs Seq(
      "Dog Friendly: Ebenezer", "Dog-Friendly Screening: Elf (20th Anniversary)", "George Michael: The Faith Tour",
      "Dog-Friendly Screening: Dune: Part Three")
    movies.map(_.cinema).toSet shouldBe Set(littleTheatre)
    // Dune: Part Three also runs at 008, which is not this cinema's.
    movies.find(_.movie.title.endsWith("Dune: Part Three")).value.showtimes.size shouldBe 1
  }

  it should "carry a session's local time, booking URL, screen and format, and the film's id, poster and trailer" in {
    val harbourLights = UkRoster("HarbourLightsPicturehouse")
    val dune = PicturehouseParser.moviesAt(films, PicturehouseCinemaId("017"), harbourLights, today).find(_.movie.title.startsWith("Dune: Part Two")).value
    dune.externalIds("picturehouse") should startWith("HO")
    dune.posterUrl.value should startWith("https://")
    val first = dune.showtimes.head
    first.bookingUrl.value should startWith("https://www.picturehouses.com/api/movies/checkout/017/")
    first.room.value should startWith("Screen")
    first.format should contain("2D")
    dune.showtimes.map(_.dateTime) shouldBe dune.showtimes.map(_.dateTime).sorted
  }

  it should "tag the formats and drop the programme strands" in {
    films.flatMap(_.sessions).flatMap(_.format).distinct should contain("2D")
    val tagged = PicturehouseParser.formatOf(Seq("2D", "Laser", "Audio D", "Sub Cinema", "HOHSub", "Kids' Club", "Q+A", "Discover"))
    tagged shouldBe List("2D", "Laser", "Audio Described", "Subtitled")
  }

  // The ONE all-cinemas call carries the chain's whole published horizon (checked live 2026-12-03: 139 distinct days to
  // 2027-11-10, and a cinema's own `cinema_id=` call returned exactly its slice of it), so no per-day or per-venue call is made.
  it should "carry every future day the schedule publishes, near and far, for the cinemas that show them" in {
    val allDays = films.flatMap(_.sessions).map(_.cinemaId).distinct.flatMap { id =>
      PicturehouseParser.moviesAt(films, id, cameo, today).flatMap(_.showtimes).map(_.dateTime.toLocalDate)
    }.distinct.sorted
    allDays.size shouldBe 16
    allDays.head shouldBe LocalDate.of(2026, 12, 3)
    allDays.last shouldBe LocalDate.of(2027, 2, 10)   // ten weeks out: nothing near-term-only about the cut
    val oneCinema = PicturehouseParser.moviesAt(films, PicturehouseCinemaId("003"), littleTheatre, today).flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct
    oneCinema.size shouldBe 4
  }

  it should "drop sessions already past on today's date" in {
    val lastDay = films.flatMap(_.sessions).filter(_.cinemaId == PicturehouseCinemaId("003")).map(_.dateTime.toLocalDate).max
    val onLastDay = PicturehouseParser.moviesAt(films, PicturehouseCinemaId("003"), littleTheatre, lastDay).flatMap(_.showtimes)
    onLastDay should not be empty
    all(onLastDay.map(_.dateTime.toLocalDate)) should not be < (lastDay)
    PicturehouseParser.moviesAt(films, PicturehouseCinemaId("003"), littleTheatre, lastDay.plusDays(1)) shouldBe empty
  }

  it should "give a cinema the schedule does not name an empty listing, and a film with no sessions none" in {
    PicturehouseParser.moviesAt(films, PicturehouseCinemaId("999"), cameo, today) shouldBe empty
    PicturehouseParser.moviesAt(films.map(_.copy(sessions = Seq.empty)), PicturehouseCinemaId("003"), littleTheatre, today) shouldBe empty
  }

  "PicturehouseSchedule" should "be fetched once for every venue in a round, and again once it is older than its TTL" in {
    val posts = new AtomicInteger(0)
    val now      = new AtomicReference(Instant.parse("2026-12-03T10:00:00Z"))
    val schedule = new PicturehouseSchedule(serving(body, posts))
    val scrapers = Seq("003" -> littleTheatre, "005" -> cameo).map { case (id, c) => new PicturehouseClient(schedule, PicturehouseCinemaId(id), c, () => now.get(), noPages) }

    scrapers.map(_.fetch().size) shouldBe Seq(4, 3)
    posts.get shouldBe 1
    now.set(Instant.parse("2026-12-03T10:05:00Z"))
    scrapers.foreach(_.fetch())
    posts.get shouldBe 2
  }

  it should "throw for a scrape whose fetch fails, so the venue keeps its last listing" in {
    val schedule = new PicturehouseSchedule(serving(throw new java.io.IOException("403")))
    an[java.io.IOException] should be thrownBy new PicturehouseClient(schedule, PicturehouseCinemaId("003"), littleTheatre, () => at, noPages).fetch()
  }

  "PicturehouseClient" should "name its host and a source key per cinema, as a chain feed" in {
    val client = new PicturehouseClient(new PicturehouseSchedule(serving(body)), PicturehouseCinemaId("003"), littleTheatre, () => at, noPages)
    client.scrapeHosts shouldBe Set("www.picturehouses.com")
    client.sourceKey.value shouldBe "picturehouses.com/cinemas/003"
    client.listingFeed shouldBe ListingFeed.Chain
  }

  it should "fetch no film page off the chain's own site, a retired source's link having no detail to give" in {
    val client = new PicturehouseClient(new PicturehouseSchedule(serving(body)), PicturehouseCinemaId("003"), littleTheatre, () => at, noPages)
    client.fetchFilmDetail("https://www.flicks.co.uk/movie/some-film/").value shouldBe FilmDetail()
  }
}
