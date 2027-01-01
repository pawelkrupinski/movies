package clients.indy

import java.nio.file.{Files, Path}
import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{IndyClient, IndyShowingsParser, IndySiteId}
import services.identity.vocabulary.CatalogueSources
import clients.tools.PostedWithHeadersHttpFetch
import tools.HttpFetch

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of the Indy Systems API (2026-12-03, nothing altered): Market Pavilion Blyth (site 107,
 * a programme to 2027-12-12) and Jam Jar Cinema Whitley Bay (site 10). Each venue is its two answers, `datesWithShowing`
 * and one `showingsForDate` query for those days. NEVER hits the network.
 */
class IndyClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-03T10:00:00Z")
  private val today = LocalDate.of(2026, 12, 3)
  private val tree  = Path.of("test/resources/fixtures/indy/api-uk.indy.systems")

  /** One request the client made: where, what it asked and the headers it sent. */
  private final case class Ask(url: String, query: String, headers: Map[String, String])

  /** The captured answers of `venue`, whichever of the two questions is asked; every request is kept. */
  private final class IndyApi(venue: String, asked: ConcurrentLinkedQueue[Ask] = new ConcurrentLinkedQueue[Ask])
      extends PostedWithHeadersHttpFetch((url, body, headers) => {
        val query = (Json.parse(body) \ "query").as[String]
        asked.add(Ask(url, query, headers))
        Files.readString(tree.resolve(s"$venue.${if query.contains("datesWithShowing") then "days" else "showings"}.json"))
      }) {
    def requests: Seq[Ask] = asked.asScala.toSeq
  }

  private def blyth(api: HttpFetch) = new IndyClient(api, IndySiteId("107"), "https://www.marketpavilion.co.uk/", UkRoster("MarketPavilionCinemaBlyth"), () => at)
  private def whitleyBay(api: HttpFetch) = new IndyClient(api, IndySiteId("10"), "https://www.jamjarcinema.com", UkRoster("JamJarCinema"), () => at)

  private val blythApi = new IndyApi("market-pavilion-blyth")
  private val pavilion = blyth(blythApi).fetch()
  private val jamJarApi = new IndyApi("jam-jar-whitley-bay")
  private val jamJar   = whitleyBay(jamJarApi).fetch()

  private def film(films: Seq[CinemaMovie], title: String) = films.find(_.movie.title == title).value

  "a venue's scrape" should "fetch from the venue's own site and the platform's API" in {
    blyth(blythApi).scrapeHosts shouldBe Set("www.marketpavilion.co.uk", "api-uk.indy.systems")
  }

  it should "be two requests, the second asking every day the first listed, and name the venue's site" in {
    blythApi.requests should have size 2
    blythApi.requests.foreach { ask =>
      ask.url shouldBe "https://api-uk.indy.systems/graphql"
      ask.headers shouldBe Map("site-id" -> "107", "client-type" -> "consumer")
    }
    val days = IndyShowingsParser.days(Files.readString(tree.resolve("market-pavilion-blyth.days.json")))
    days should have size 33
    blythApi.requests(1).query shouldBe IndyShowingsParser.showingsQuery(days)
    days.foreach(day => blythApi.requests(1).query should include (s"""showingsForDate(date: "$day")"""))
    jamJarApi.requests.map(_.headers("site-id")).distinct shouldBe Seq("10")
  }

  it should "reach the programme months ahead that the venue sells (event cinema), to the last listed day" in {
    val last = pavilion.flatMap(_.showtimes).map(_.dateTime).max
    last shouldBe LocalDateTime.of(2027, 12, 12, 18, 30)
    pavilion.flatMap(_.showtimes) should have size 178
    pavilion should have size 24
    jamJar.flatMap(_.showtimes) should have size 160
    jamJar.flatMap(_.showtimes).map(_.dateTime).max shouldBe LocalDateTime.of(2027, 1, 20, 19, 0)
  }

  it should "read a showing's UTC instant as the venue's wall clock in the UK" in {
    film(pavilion, "Hexed").showtimes.map(_.dateTime).head shouldBe LocalDateTime.of(2026, 12, 3, 11, 30)
    IndyShowingsParser.films(
      """{"data":{"d0":{"data":[{"id":"9","time":"2027-06-09T17:30:00Z","published":true,"screen":{"name":"Screen 1"},"showingBadges":[],
        |"movie":{"id":"1","name":"Summer Film","urlSlug":"summer-film"}}]}}}""".stripMargin,
      "https://x", UkRoster("MarketPavilionCinemaBlyth"), today).head.showtimes.head.dateTime shouldBe LocalDateTime.of(2027, 6, 9, 18, 30)
  }

  it should "take the film's releaseDate as the latest year it can be from, never its year: a venue dates a re-release by its own showing" in {
    film(pavilion, "Die Hard").movie.releaseYearUpperBound shouldBe Some(1988)   // 1988-07-15
    film(jamJar, "Die Hard").movie.releaseYearUpperBound shouldBe Some(2026)     // 2026-12-12, the Whitley Bay screening's date
    (pavilion ++ jamJar).flatMap(_.movie.releaseYear) shouldBe empty
  }

  it should "carry the film's facts the venue prints, and link its page and checkout" in {
    val hexed = film(pavilion, "Hexed")
    hexed.movie.runtimeMinutes shouldBe Some(109)
    hexed.movie.releaseYear shouldBe None
    hexed.movie.releaseYearUpperBound shouldBe Some(2026)
    hexed.movie.genres shouldBe Seq("Adventure")
    hexed.movie.countries shouldBe Seq("US")
    hexed.ageRating shouldBe Some("PG")
    hexed.director shouldBe Seq("Fawn Veerasunthorn", "Jason Hand")
    hexed.cast shouldBe Seq("Hailee Steinfeld", "Rashida Jones", "Jodie Foster")
    hexed.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=UzCSjtS8RgU")
    hexed.posterUrl.value should startWith ("https://indy-systems.imgix.net/")
    hexed.synopsis.value should not include "<"
    hexed.filmUrl shouldBe Some("https://www.marketpavilion.co.uk/movie/hexed")
    hexed.showtimes.head.bookingUrl.value should startWith ("https://www.marketpavilion.co.uk/checkout/showing/hexed/")
    hexed.showtimes.head.room shouldBe Some("Screen 2")
  }

  it should "tag the accessibility badges ScreeningTokens keeps, and no venue strand" in {
    val formats = (pavilion ++ jamJar).flatMap(_.showtimes).flatMap(_.format).distinct
    formats should contain ("Subtitled")
    IndyShowingsParser.films(
      """{"data":{"d0":{"data":[{"id":"9","time":"2026-12-04T19:00:00Z","published":true,"screen":{"name":"Screen 1"},
        |"showingBadges":[{"title":"Audio Described"},{"title":"Audio Description Device"},{"title":"Captioned"}],
        |"movie":{"id":"1","name":"Film","urlSlug":"film"}}]}}}""".stripMargin,
      "https://x", UkRoster("JamJarCinema"), today).head.showtimes.head.format shouldBe List("Audio Described", "Subtitled")
    formats should contain noneOf ("Christmas", "Reserved Seating", "Saver Seats From £4.95.")
  }

  // 2026-12-04 captures of seven more venues and (2026-12-05) 131 Grosvenor Picture Theatre, Glasgow,, each matched to its site id by the API's own `currentSite { id name hostname }` (168 Winter Garden Cinema
  // wintergardencinemabute.co.uk, 26 LAS tickets.lasportrigh.co.uk, 135 The Northern Light Cinema Sale, 132 The Scotsman Picturehouse, 148 Rex Cinema Wilmslow,
  // 133 Perth Playhouse, 149 Savoy Cinema Heaton Moor): two requests a venue, every day the platform lists.
  private val more = Seq(
    ("winter-garden-rothesay", "168", "https://www.wintergardencinemabute.co.uk", "DiscoveryCentreCinemaRothesay", LocalDate.of(2027, 1, 14)),
    ("las-port-righ-portree", "26", "https://tickets.lasportrigh.co.uk", "LASPortRighArosCinemaPortree", LocalDate.of(2027, 2, 19)),
    ("northern-light-sale", "135", "https://www.tnlcinemasale.co.uk", "NorthernLightSale", LocalDate.of(2027, 5, 30)),
    ("scotsman-picturehouse-edinburgh", "132", "https://www.scotsmanpicturehouse.co.uk", "ScotsmanPicturehouseEdinburgh", LocalDate.of(2027, 2, 18)),
    ("rex-wilmslow", "148", "https://rexcinemawilmslow.com", "RexWilmslow", LocalDate.of(2027, 5, 30)),
    ("perth-playhouse", "133", "https://www.theperthplayhouse.co.uk", "PlayhouseCinemaPerth", LocalDate.of(2027, 6, 5)),
    ("savoy-heaton-moor", "149", "https://savoycinemaheatonmoor.com", "SavoyHeatonMoor", LocalDate.of(2027, 5, 25)),
    ("grosvenor-glasgow", "131", "https://www.grosvenorpicturetheatre.co.uk", "GrosvenorCinemaGlasgow", LocalDate.of(2027, 5, 30)))

  "the venues wired from their Indy site" should "read two requests and every listed day, to the last day each platform lists" in {
    more.foreach { case (slug, site, origin, venue, last) =>
      val api   = new IndyApi(slug)
      val films = new IndyClient(api, IndySiteId(site), origin, UkRoster(venue), () => at).fetch()
      withClue(slug)(api.requests should have size 2)
      withClue(slug)(films.map(_.cinema).toSet shouldBe Set(UkRoster(venue)))
      withClue(slug)(films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe last)
      withClue(slug)(films.size shouldBe Map("winter-garden-rothesay" -> 10, "las-port-righ-portree" -> 12, "northern-light-sale" -> 47, "scotsman-picturehouse-edinburgh" -> 20, "rex-wilmslow" -> 37, "perth-playhouse" -> 43, "savoy-heaton-moor" -> 34, "grosvenor-glasgow" -> 35)(slug))
    }
  }

  // 2026-12-06 capture of Regal Melton Mowbray (site 97, regalcinemamelton.com), asked with the films' `tmdbId`: its
  // "The Royal Ballet: The Nutcracker" carries 427300, the house's 2015 recording, for the 2025/26 season's relay.
  private val meltonApi = new IndyApi("regal-melton-mowbray")
  private val melton    = new IndyClient(meltonApi, IndySiteId("97"), "https://www.regalcinemamelton.com", UkRoster("RegalMeltonMowbray"), () => at).fetch()

  "a film's tmdbId" should "be the listing's indy catalogue id: the TMDB film the venue's operator picked, a re-release's too" in {
    meltonApi.requests(1).query should include ("tmdbId")
    film(melton, "Home Alone").externalIds shouldBe Map(CatalogueSources.Indy -> "771")
    film(melton, "It's A Wonderful Life").externalIds shouldBe Map(CatalogueSources.Indy -> "1585")
    film(melton, "Hexed").externalIds shouldBe Map(CatalogueSources.Indy -> "1538497")
    melton.filter(_.externalIds.nonEmpty).map(_.movie.title).toSet shouldBe Set("It's A Wonderful Life", "Avengers: Doomsday",
      "Dune: Part Three", "Ebenezer", "Focker In-Law", "Ghosts: The Possession Of Button House", "Hexed", "Home Alone",
      "How To Rob A Bank", "Merry Christmas Aubrey Flint", "Onwards And Sideways", "Pressure", "Prima Facie", "Primetime",
      "The Cat In The Hat", "The Hunger Games: Sunrise On The Reaping")
  }

  it should "be kept off a relay's listing: a ballet, opera or theatre house re-stages a work under one title each season" in {
    Files.readString(tree.resolve("regal-melton-mowbray.showings.json")) should include (""""name":"The Royal Ballet: The Nutcracker"""")
    Files.readString(tree.resolve("regal-melton-mowbray.showings.json")) should include (""""tmdbId":"427300"""")
    film(melton, "The Royal Ballet: The Nutcracker").externalIds shouldBe empty
    melton.filter(_.externalIds.nonEmpty).map(_.movie.title) should contain noneOf ("The Royal Ballet: The Nutcracker",
      "National Theatre Live: Hay Fever", "Exhibition On Screen: Renoir And Love", "The Royal Opera: Tosca")
  }

  // 2026-12-06 captures (Filmhouse Edinburgh site 110, Regent Street Cinema site 85), asked with `tmdbId`: Filmhouse's
  // "The Gruffalo + The Gruffalo's Child" carries 28118 (The Gruffalo, 2009 only); Regent Street's "<film> + Live Organ" carry
  // the one film's own id.
  private val capturedDay = LocalDate.of(2026, 12, 6)
  private def captured(venue: String, cinema: String) = IndyShowingsParser.films(
    Files.readString(tree.resolve(s"$venue.showings.json")), "https://example.test", UkRoster(cinema), capturedDay)

  "a film's tmdbId" should "be dropped from a double bill: the id names one of its films, never the bill" in {
    val filmhouse = captured("filmhouse-edinburgh", "FilmhouseEdinburgh")
    film(filmhouse, "The Gruffalo + The Gruffalo's Child").externalIds shouldBe empty
    filmhouse.filter(_.externalIds.nonEmpty) should not be empty
  }

  it should "be kept on a film billed with an organ, a talk or an introduction: no second film" in {
    val regent = captured("regent-street-london", "RegentStreetCinemaLondon")
    film(regent, "The Lion in Winter + Live Organ").externalIds shouldBe Map(CatalogueSources.Indy -> "18988")
    film(regent, "The Bridge on the River Kwai + Live Organ").externalIds shouldBe Map(CatalogueSources.Indy -> "826")
    film(regent, "What Ever Happened to Baby Jane? + Live Organ").externalIds shouldBe Map(CatalogueSources.Indy -> "10242")
  }

  "the parser" should "drop an unpublished showing, a day past and one beyond the horizon" in {
    def answer(day: String, published: Boolean) =
      s"""{"data":{"d0":{"data":[{"id":"9","time":"${day}T18:00:00Z","published":$published,"screen":{"name":"Screen 1"},"showingBadges":[],
         |"movie":{"id":"1","name":"Film","urlSlug":"film"}}]}}}""".stripMargin
    def read(day: String, published: Boolean) = IndyShowingsParser.films(answer(day, published), "https://x", UkRoster("JamJarCinema"), today)
    read("2026-12-04", published = true) should have size 1
    read("2026-12-04", published = false) shouldBe empty
    read("2026-12-02", published = true) shouldBe empty
    read("2028-12-04", published = true) shouldBe empty
  }

  it should "throw on an error the API answers with a 200, rather than read no programme" in {
    val unknown = """{"data":{},"error":{"message":"Site not found. (Code: 104)","code":104}}"""
    an[IllegalArgumentException] should be thrownBy IndyShowingsParser.days(unknown)
    an[IllegalArgumentException] should be thrownBy IndyShowingsParser.films(unknown, "https://x", UkRoster("JamJarCinema"), today)
    an[IllegalArgumentException] should be thrownBy IndyShowingsParser.days("""{"data":{"currentSite":null}}""")
  }

  it should "say what the API answered when it is an error or holds no data, and what it lacks" in {
    val pad     = "x" * 400
    val error   = the [IllegalArgumentException] thrownBy IndyShowingsParser.days(s"""{"error":"$pad"}""")
    error.getMessage should startWith ("requirement failed: the Indy API answered with an error: {\"error\":\"xxx")
    error.getMessage.length shouldBe "requirement failed: the Indy API answered with an error: ".length + 300
    val noData  = the [IllegalArgumentException] thrownBy IndyShowingsParser.days(s"""{"pad":"$pad"}""")
    noData.getMessage should startWith ("the Indy API answered no data: {\"pad\":\"xxx")
    noData.getMessage.length shouldBe "the Indy API answered no data: ".length + 300
    (the [IllegalArgumentException] thrownBy IndyShowingsParser.days("""{"data":{}}""")).getMessage shouldBe "requirement failed: no 'datesWithShowing' in the Indy answer — the API changed"
    (the [IllegalArgumentException] thrownBy IndyShowingsParser.films("""{"data":"none"}""", "https://x", UkRoster("JamJarCinema"), today)).getMessage shouldBe "the Indy API answered no day fields"
    def showing(film: String) = s"""{"data":{"d0":{"data":[{"id":"9","time":"2026-12-04T18:00:00Z","published":true,"screen":{"name":"Screen 1"},"showingBadges":[]$film}]}}}"""
    (the [IllegalArgumentException] thrownBy IndyShowingsParser.films(showing(""), "https://x", UkRoster("JamJarCinema"), today)).getMessage shouldBe "a showing holds no movie"
    (the [IllegalArgumentException] thrownBy IndyShowingsParser.films(showing(""","movie":{"name":"Film"}"""), "https://x", UkRoster("JamJarCinema"), today)).getMessage shouldBe "a film holds no id"
  }

  it should "join the day aliases of its query with a space, inside braces" in {
    IndyShowingsParser.showingsQuery(Seq(LocalDate.of(2026, 12, 4), LocalDate.of(2026, 12, 5))) shouldBe
      s"""{ d0: showingsForDate(date: "2026-12-04") { data { ${IndyShowingsParser.ShowingFields} } } d1: showingsForDate(date: "2026-12-05") { data { ${IndyShowingsParser.ShowingFields} } } }"""
  }

  it should "read a nameless film as an empty title, a zero runtime as none and a tmdbId only when it is all digits" in {
    def film(fields: String) = IndyShowingsParser.films(
      s"""{"data":{"d0":{"data":[{"id":"9","time":"2026-12-04T18:00:00Z","published":true,"screen":{"name":"Screen 1"},"showingBadges":[],"movie":{"id":"1"$fields}}]}}}""",
      "https://x", UkRoster("JamJarCinema"), today).head
    film("").movie.title shouldBe ""
    film(""","name":"Film","duration":0""").movie.runtimeMinutes shouldBe None
    film(""","name":"Film","duration":1""").movie.runtimeMinutes shouldBe Some(1)
    film(""","name":"Film","tmdbId":"123"""").externalIds shouldBe Map(CatalogueSources.Indy -> "123")
    film(""","name":"Film","tmdbId":"12a"""").externalIds shouldBe empty
  }
}
