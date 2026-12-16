package clients.vue

import java.util.concurrent.atomic.AtomicBoolean
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{ListingFeed, VueCinemaId}
import clients.tools.{FakeHttpFetch, FixtureFile}
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.{VueCinemasPlatformClient, VueCinemasPlatformParser}
import tools.{HttpFetch, RequestJournal}

import java.time.LocalDateTime

/**
 * Replays the real Vue Cinemas platform films payload recorded live on
 * 2026-07-27 from
 * `https://www.myvue.com/api/microservice/showings/cinemas/10032/films`
 * (London — Islington / Angel Central), plus the real
 * `POST /api/microservice/auth/token` response that mints the session cookie.
 * Fixtures under `test/resources/fixtures/vue/www.myvue.com/...`; no live HTTP.
 */
class VueCinemasPlatformClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val IslingtonCinemaId = "10032"
  private val MyVue             = VueCinemasPlatformClient.MyVueBaseUrl

  private def fixture: String =
    FixtureFile.read("test/resources/fixtures/vue/www.myvue.com/api/microservice/showings/cinemas/10032/films.json")

  private val films = VueCinemasPlatformParser.parse(fixture, UkRoster("VueCinemasIslington"), MyVue)

  private def showtimes = films.flatMap(_.showtimes)

  // ── the pure parser over the recorded payload ────────────────────────────

  "parse" should "read every film the venue is showing" in {
    films.size shouldBe 37
    films.map(_.cinema).toSet shouldBe Set(UkRoster("VueCinemasIslington"))
  }

  it should "drop an untitled film rather than fail the venue's whole listing" in {
    // One malformed entry is unshowable; the other 36 films are not.
    val result   = (play.api.libs.json.Json.parse(fixture) \ "result").as[Seq[play.api.libs.json.JsObject]]
    val untitled = play.api.libs.json.Json.obj("result" -> ((result.head - "filmTitle") +: result.tail))
    VueCinemasPlatformParser.parse(untitled.toString, UkRoster("VueCinemasIslington"), MyVue).map(_.movie.title) shouldBe
      films.tail.map(_.movie.title)
  }

  it should "carry a film's title, runtime, director, cast, poster, synopsis and page" in {
    val odyssey = films.find(_.movie.title == "The Odyssey").value
    odyssey.movie.runtimeMinutes.value shouldBe 173
    odyssey.director                   shouldBe Seq("Christopher Nolan")
    odyssey.cast                       should contain("Matt Damon")
    odyssey.filmUrl.value              shouldBe "https://www.myvue.com/film/the-odyssey"
    odyssey.posterUrl.value            should startWith("https://www.myvue.com/-/media/vuecinemas/img/")
    odyssey.synopsis.value             should startWith("A new Christopher Nolan film")
    // filmId is the venue-facing booking id; movieXchangeCode the cross-brand uuid.
    odyssey.externalIds("vue")         shouldBe "HO00020282"
    odyssey.externalIds("mxc")         shouldBe "b63dbbaf-6c0e-4622-b9b1-698037e6247e"
  }

  it should "carry the BBFC certificate verbatim, dropping the 'tbc' placeholder" in {
    // certificate.name is the BBFC label; kept exactly as the API spells it.
    films.find(_.movie.title == "The Odyssey").value.ageRating.value shouldBe "15"
    films.find(_.movie.title == "Toy Story 5").value.ageRating.value  shouldBe "PG"
    // The API lower-cases "12a"; AgeRating.normalize upper-cases it to the
    // canonical BBFC "12A".
    films.find(_.movie.title == "Supergirl").value.ageRating.value    shouldBe "12A"
    // A not-yet-classified film carries certificate.name "tbc" → no rating.
    films.find(_.movie.title == "GHOST: 2 Big To Rig").value.ageRating shouldBe None
  }

  it should "leave releaseYear unset — the API's releaseDate is the local re-release, not the production year" in {
    // "Chicken Run (2000)" is re-run this summer and carries a 2026 releaseDate.
    films.find(_.movie.title == "Chicken Run (2000)").value.movie.releaseYear shouldBe None
  }

  it should "surface originalTitle only when it differs from the decorated run's title" in {
    films.find(_.movie.title == "Chicken Run (2000)").value.movie.originalTitle.value shouldBe "Chicken Run"
    films.find(_.movie.title == "The Odyssey").value.movie.originalTitle              shouldBe None
  }

  it should "parse a session's start time, screen and absolutised booking URL" in {
    val opening = films.find(_.movie.title == "The Odyssey").value.showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 7, 27, 11, 45)).value
    opening.room.value       shouldBe "EPIC"
    // bookingUrl is relative in the payload: /book-tickets/summary/10032/HO00020282/398489
    opening.bookingUrl.value shouldBe "https://www.myvue.com/book-tickets/summary/10032/HO00020282/398489"
  }

  it should "reach months past today in one call" in {
    showtimes.map(_.dateTime).min shouldBe LocalDateTime.of(2026, 7, 27, 10, 0)
    showtimes.map(_.dateTime).max shouldBe LocalDateTime.of(2026, 11, 22, 14, 0)
    showtimes.size                shouldBe 414
  }

  // ── attributes[] → Showtime.format ──────────────────────────────────────

  "format tokens" should "carry the premium-format attributes of the screening" in {
    val epic = films.find(_.movie.title == "The Odyssey").value.showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 7, 27, 11, 45)).value
    epic.format shouldBe List("EPIC", "HDR")
    showtimes.map(_.format) should contain(List("EPIC", "ATMOS", "HDR"))
  }

  it should "tag 3D, open-captioned and audio-described screenings" in {
    val threeD = films.find(_.movie.title == "Spider-Man: Brand New Day").value.showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 7, 29, 18, 15)).value
    threeD.format shouldBe List("3D", "LASER", "AD")

    val openCaptioned = films.find(_.movie.title == "The Odyssey").value.showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 7, 28, 17, 40)).value
    openCaptioned.format shouldBe List("LASER", "OC", "AD")
  }

  it should "append OmU after the presentation tokens when the Language attribute says subtitled (CinemaxX)" in {
    // the recorded payload, its every Language attribute renamed as CinemaxX names an original-with-subtitles screening
    val subtitled = VueCinemasPlatformParser.parse(fixture.replace("\"name\":\"English\"", "\"name\":\"Englisch mit deutschen Untertiteln\""),
      UkRoster("VueCinemasIslington"), MyVue)
    val epic = subtitled.find(_.movie.title == "The Odyssey").value.showtimes
      .find(_.dateTime == LocalDateTime.of(2026, 7, 27, 11, 45)).value
    epic.format shouldBe List("EPIC", "HDR", "OmU")
  }

  it should "drop film-level (Movie) and default-language attributes" in {
    val tokens = showtimes.flatMap(_.format).toSet
    // "Strobe Lighting" / "Family" are Movie attributes — same on every row.
    tokens should contain noElementsOf Set("STROBE FX", "FAMILY", "storbe-fx", "family")
    // Every UK row is in the venue's default language, so no language token at all.
    tokens should not contain "OmU"
    tokens shouldBe Set("EPIC", "3D", "ATMOS", "HDR", "LASER", "OC", "AD")
    // Tokens are individual, never glued with a separator (FormatTokensSpec's rule).
    tokens.foreach(_ should not include "/")
  }

  // ── the same class, a second brand: base URL is the only difference ──────

  "the base URL parameter" should "absolutise booking links against the brand being scraped" in {
    // CinemaxX Germany runs the identical backend on a different host; the same
    // parser must hang the same relative booking path off cinemaxx.de.
    val german = VueCinemasPlatformParser.parse(fixture, UkRoster("VueCinemasIslington"),
      VueCinemasPlatformClient.CinemaxXBaseUrl)
    german.flatMap(_.showtimes).flatMap(_.bookingUrl).head should startWith("https://www.cinemaxx.de/")
  }

  "the endpoint builders" should "hang both microservice paths off the brand's base URL" in {
    VueCinemasPlatformClient.filmsUrlFor(MyVue, VueCinemaId(IslingtonCinemaId)) shouldBe
      "https://www.myvue.com/api/microservice/showings/cinemas/10032/films"
    VueCinemasPlatformClient.tokenUrlFor(VueCinemasPlatformClient.CinemaxXBaseUrl) shouldBe
      "https://www.cinemaxx.de/api/microservice/auth/token"
    VueCinemasPlatformClient.cinemasUrlFor(MyVue) shouldBe
      "https://www.myvue.com/api/microservice/showings/cinemas"
  }

  // ── fetch(): token bootstrap + parse ────────────────────────────────────

  private def client(http: HttpFetch) =
    new VueCinemasPlatformClient(http, MyVue, VueCinemaId(IslingtonCinemaId), UkRoster("VueCinemasIslington"))

  "fetch" should "return the venue's films when the session cookie is already warm" in {
    val warm   = new RequestJournal(new FakeHttpFetch("vue"))
    val movies = client(warm).fetch()

    movies.map(_.movie.title) should contain("The Odyssey")
    movies.size shouldBe 37
    warm.gets.size shouldBe 1
    warm.posts shouldBe empty   // no pointless token POST when the jar already has the cookie
  }

  it should "mint a token via POST and retry once when the films call is rejected" in {
    // Cold connection: the films GET 401s until POST /auth/token sets the cookie.
    val cold   = new RequestJournal(new RejectsFirstGet(new FakeHttpFetch("vue")))
    val movies = client(cold).fetch()

    movies.size shouldBe 37
    // One POST per fetch(), never per film.
    cold.posts     shouldBe Seq("https://www.myvue.com/api/microservice/auth/token")
    cold.gets.size shouldBe 2                         // rejected attempt + the retry
  }

  // myvue (2026-10-29..11-12): a cold token sent every venue's films GET down the whole proxy -> direct chain -- the
  // proxy leg 401 (no token yet), the direct leg refused too -- and the chain warned "All 2 backends failed" once per
  // venue before the client minted the token and read the venue fine. A 401 is the ORIGIN saying who we are not, the
  // same through every route, so it ends the chain unlogged and the client's token refresh is a step, not an incident.
  it should "cost a cold token no warning through the residential-proxy chain" in {
    val proxy  = new RequestJournal(new TokenGated(new FakeHttpFetch("vue")))
    val direct = new RequestJournal(new tools.GetOnlyHttpFetch {
      def get(url: String): String = throw new tools.HttpStatusException(403, "GET", url, None) // Cloudflare's block
    })
    val chain  = tools.ProxyChain.proxyPrimary(IndexedSeq(proxy), direct,
      new tools.MutableClock(java.time.Instant.parse("2026-11-12T00:00:00Z")), tools.SpecStopwatch.Frozen,
      keyOf = tools.StickyShardHttpFetch.hostOnly)

    var movies = Seq.empty[models.CinemaMovie]
    val events = tools.LogCapture.capture(classOf[tools.FallbackHttpFetch].getName) { movies = client(chain).fetch() }

    movies.size shouldBe 37
    events.filter(e => e.getLevel.isGreaterOrEqual(ch.qos.logback.classic.Level.WARN) &&
      e.getFormattedMessage.contains(s"cinemas/$IslingtonCinemaId/")).map(_.getFormattedMessage) shouldBe empty
    proxy.posts shouldBe Seq("https://www.myvue.com/api/microservice/auth/token")
    direct.entries shouldBe empty // the origin's 401 is no reason to try another route
  }

  it should "declare its scrape host and count as a chain" in {
    val scraper = client(new FakeHttpFetch("vue"))
    scraper.scrapeHosts shouldBe Set("www.myvue.com")
    scraper.listingFeed       shouldBe ListingFeed.Chain
    scraper.cinema      shouldBe UkRoster("VueCinemasIslington")
  }

  /** A decorator that makes every request as asked of `delegate`, except that a GET first passes `admit`, which may refuse it. */
  private abstract class GatedGets(delegate: HttpFetch) extends tools.ForwardingHttpFetch {
    protected def next(url: String): HttpFetch = delegate
    protected def around[T](url: String)(call: HttpFetch => T): T = call(delegate)

    protected def admit(url: String): Unit

    override def get(url: String): String = getReply(url, Map.empty).body
    override def getReply(url: String, headers: Map[String, String]): tools.HttpReply = {
      admit(url)
      delegate.getReply(url, headers)
    }
  }

  /** The live API's token gate: every films GET 401s, as an `HttpStatusException`, until the token POST has been
   *  sent through this leg (its cookie jar then holds the token). */
  private class TokenGated(delegate: HttpFetch) extends GatedGets(delegate) {
    private val minted = new AtomicBoolean(false)
    protected def admit(url: String): Unit = if (!minted.get) throw new tools.HttpStatusException(401, "GET", url, None)

    override def post(url: String, body: String, contentType: String): String = {
      val answer = delegate.post(url, body, contentType)
      minted.set(true)
      answer
    }
  }

  /** Rejects the first GET the way the live API does without a `microservicesToken`
   *  cookie (HTTP 401 → the fetch throws), then answers from `delegate`. */
  private class RejectsFirstGet(delegate: HttpFetch) extends GatedGets(delegate) {
    private val rejected = new java.util.concurrent.atomic.AtomicBoolean(false)
    protected def admit(url: String): Unit =
      if (rejected.compareAndSet(false, true)) throw new java.io.IOException(s"HTTP 401 for $url")
  }
}
