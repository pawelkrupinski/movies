package clients.kinoheld

import clients.tools.ListedFilms.*
import clients.tools.{FakeHttpFetch, PatchedHttpFetch, WriteKinoheld}
import models.{CinemaMovie, GermanCinema}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.LoneElement
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{KinoheldClient, ListingReads}
import services.identity.measures.SourceReliability
import tools.{HttpFetch, RequestJournal}

import java.io.IOException
import java.time.{LocalDate, LocalDateTime}

/** Replays seven venues' real kinoheld.de programmes, every `programShows` page,
 *  recorded on 2026-10-11 (Arthaus-Kino Bonn's on 2026-10-12, Filmwerk Gütersloh's on 2026-10-14) by [[WriteKinoheld]]
 *  (see it for why each venue is there). */
class KinoheldClientSpec extends AnyFlatSpec with Matchers with LoneElement {

  private val Today  = LocalDate.of(2026, 10, 11)
  private val venues = WriteKinoheld.Venues.toMap

  private def pageOf(body: String): Int = (play.api.libs.json.Json.parse(body) \ "variables" \ "page").as[Int]

  /** The recorded programmes, every page asked for written down, and page `page` refused. */
  private def refusing(page: Int) = new RequestJournal(new PatchedHttpFetch(new FakeHttpFetch("kinoheld"))(PartialFunction.empty,
    { case (_, body) if pageOf(body) == page => throw new IOException(s"page $page refused") }))

  private def client(name: String, fetch: HttpFetch = new FakeHttpFetch("kinoheld")) =
    new KinoheldClient(fetch, venues(name), new GermanCinema(name, name), today = Today)

  private def scrape(name: String): Seq[CinemaMovie] = client(name).fetch()

  private lazy val capitol    = scrape("Capitol Kino Bochum")
  private lazy val uci        = scrape("UCI Kinowelt Ruhr Park")
  private lazy val casablanca = scrape("Casablanca Filmtheater Bochum")
  private lazy val lumen      = scrape("Das Lumen Filmtheater Solingen")
  private lazy val nestkino   = scrape("nestkino Hamburg")

  "KinoheldClient" should "read a Bochum venue Filmstarts never listed — every film and showtime" in {
    capitol should have size 31
    capitol.flatMap(_.showtimes) should have size 115
    capitol.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 1, 13)
    capitol.map(_.cinema.displayName).distinct shouldBe Seq("Capitol Kino Bochum")
    client("Capitol Kino Bochum").sourceUrl shouldBe Some("https://www.kinoheld.de/kino/bochum/capitol")
  }

  // `shows(limit:)` caps at 500 and a multiplex lists half a year ahead: only walking the
  // paginator reaches the end of the programme, and a horizon cap is what loses films.
  it should "walk every page of a multiplex's programme, not stop at the first" in {
    val fetch = new RequestJournal(new FakeHttpFetch("kinoheld"))
    val movies = client("UCI Kinowelt Ruhr Park", fetch).fetch()
    fetch.postBodies.map(pageOf) shouldBe List(1, 2, 3, 4, 5)
    movies.flatMap(_.showtimes) should have size 427
    movies.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 6, 5)
    uci.flatMap(_.showtimes).count(_.format.contains("IMAX")) shouldBe 72
    uci.flatMap(_.showtimes).count(_.format.contains("3D")) shouldBe 24
  }

  it should "fail the scrape when the first page cannot be read" in {
    val fetch = refusing(1)
    an[IOException] should be thrownBy client("UCI Kinowelt Ruhr Park", fetch).fetch()
  }

  it should "keep the pages before a failed later one, and mark the listing incomplete" in {
    val fetch = refusing(3)
    val (movies, reads) = ListingReads.during(client("UCI Kinowelt Ruhr Park", fetch).fetch())
    fetch.postBodies.map(pageOf) shouldBe List(1, 2, 3)
    movies.flatMap(_.showtimes) should have size 200
    reads.complete shouldBe false
  }

  it should "throw on a GraphQL error rather than read a venue with nothing on" in {
    val errors = """{"errors":[{"message":"Variable \"$cinema\" of required type \"ID!\" was not provided."}]}"""
    an[IllegalStateException] should be thrownBy KinoheldClient.parsePage(errors, latestYear = Today.getYear + 1)
  }

  it should "say at the throw what the answer was, whichever of the programme or its shows it lacked" in {
    val errors  = """{"errors":[{"message":"Variable \"$cinema\" of required type \"ID!\" was not provided."}]}"""
    val noShows = """{"data":{"programShows":{"paginatorInfo":{"hasMorePages":false}}}}"""
    the[IllegalStateException] thrownBy KinoheldClient.parsePage(errors, latestYear = Today.getYear + 1) should
      have message s"kinoheld answered no programShows: $errors"
    the[IllegalStateException] thrownBy KinoheldClient.parsePage(noShows, latestYear = Today.getYear + 1) should
      have message s"kinoheld answered no programShows data: $noShows"
  }

  it should "give each show its start in German wall-clock time, its room and its booking deep-link" in {
    val first = capitol.titled("Spider-Man: Brand New Day").showtimes.head
    first.dateTime shouldBe LocalDateTime.of(2026, 10, 12, 15, 0)   // "2026-10-12T15:00:00+02:00"
    first.room shouldBe Some("Kino 1")
    first.bookingUrl shouldBe Some("https://kinotickets.express/bochum-capitol/booking/62590")
  }

  // A venue that sells through kinoheld itself gets no `deeplink`: its show page books it.
  it should "book a show of a kinoheld-ticketed venue on the show's own kinoheld page" in {
    lumen.titled("Digger").showtimes.flatMap(_.bookingUrl).head should fullyMatch regex
      """https://www\.kinoheld\.de/kino/solingen/das-lumen-filmtheater-solingen/vorstellung/\d+"""
  }

  it should "list a film under kinoheld's German catalogue title, the venue's name being only its spelling" in {
    // The venue lists "Forgotten Island"; Filmstarts and kinoheld both call it "Die vergessene Insel".
    val island = lumen.titled("Die vergessene Insel")
    island.movie.originalTitle shouldBe Some("Forgotten Island")
    // "Der kleine Eisbär MeK" (Mein erster Kinobesuch) is the venue's label for the slot.
    lumen.titled("Der kleine Eisbär").showtimes should have size 3
    lumen.map(_.movie.title) should not contain ("Der kleine Eisbär MeK")
  }

  // Casablanca's travel talk "Nordische Inseln" is linked to "Life Itself": listing it under
  // that title would put a wrong film's card, poster and ratings on the venue's slot.
  it should "keep the venue's own name, and none of the linked film's facts, when the link names another film" in {
    casablanca.map(_.movie.title) should not contain ("Life Itself")
    val talk = casablanca.titled("Nordische Inseln")
    talk.filmUrl shouldBe None
    talk.posterUrl shouldBe None
    talk.director shouldBe empty
    talk.movie.releaseYear shouldBe None
    // A link the venue's name does share a word with stands: "Schottland" is the film's own word.
    casablanca.titled("Mary - Königin von Schottland").movie.originalTitle shouldBe Some("Mary, Queen of Scots")
  }

  it should "carry the linked film's runtime, year, countries, genres, credits, synopsis, poster, trailer and FSK" in {
    val shaun = capitol.titled("Shaun das Schaf – Spuk im Kürbisfeld")
    shaun.movie.runtimeMinutes shouldBe Some(80)
    shaun.movie.releaseYear shouldBe Some(2026)
    shaun.movie.countries shouldBe Seq("United Kingdom")
    shaun.movie.genres should contain ("Animation")
    shaun.movie.originalTitle shouldBe Some("Shaun The Sheep: The Beast Of Mossy Bottom")
    shaun.director shouldBe Seq("Matthew Walker", "Steve Cox")
    shaun.cast should contain ("John Sparkes")
    shaun.synopsis.get should startWith ("Auf der Mossy-Bottom-Farm")
    shaun.posterUrl.get should startWith ("https://static.kinoheld.de/images/film/shaun-das-schaf-spuk-im-kuerbisfeld-96025")
    shaun.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=Ik8diQEcRiI")
    shaun.ageRating shouldBe Some("FSK 0")
  }

  // kinoheld's catalogue files "Hirten" (Bergers, 2025) under productionYear "2040", and other films under 2034 and
  // 2051 (recorded DE corpus, 2026-10-12): a slip no film screened today can have, read as no year rather than one
  // that vetoes every candidate.
  it should "read a catalogue year past next year as unpublished" in {
    val bonn = scrape("Arthaus-Kino Bonn")
    bonn.titled("Hirten").movie.releaseYear shouldBe None
    bonn.titled("Hirten").movie.runtimeMinutes shouldBe Some(113)
    bonn.titled("Spaziergang nach Syrakus").movie.releaseYear shouldBe Some(2026)
  }

  // The linked film's facts are kinoheld's catalogue claim, which the identity resolver must
  // weigh as a feed's, not as the venue's own: a mislinked entry only repeats the wrong film.
  it should "point the film at kinoheld's catalogue page, which the resolver reads as a feed's claim" in {
    val shaun = capitol.titled("Shaun das Schaf – Spuk im Kürbisfeld")
    shaun.filmUrl shouldBe Some("https://www.kinoheld.de/film/shaun-das-schaf-spuk-im-kuerbisfeld-2026")
    SourceReliability.feedStated(Nil, shaun.filmUrl) shouldBe true
  }

  it should "leave out a sneak preview, which names no film" in {
    lumen.map(_.movie.title) should not contain ("Sneak Preview")
    lumen.map(_.movie.title).filter(_.toLowerCase(java.util.Locale.ROOT).contains("sneak")) shouldBe empty
  }

  // Filmwerk Gütersloh bills November's sneak "Sneak_nov", which kinoheld links to an 8-minute short "Sneak Over":
  // the two share only the word "sneak", and a sneak names no film for any link to be right about.
  it should "leave out a sneak billed by its month, whatever film kinoheld linked it to" in {
    val filmwerk = scrape("Filmwerk Gütersloh")
    filmwerk.map(_.movie.title).filter(_.toLowerCase(java.util.Locale.ROOT).contains("sneak")) shouldBe empty
    filmwerk.flatMap(_.showtimes).flatMap(_.bookingUrl).filter(_.contains("1000-57804")) shouldBe empty
  }

  it should "mark the language version as Filmstarts does: OV, OmU, OmeU" in {
    lumen.titled("Avengers: Doomsday").showtimes.count(_.format.contains("OV")) shouldBe 8
    lumen.titled("Avengers: Doomsday").showtimes.count(_.format.contains("DBOX")) should be > 0
    // The subtitle language decides: the venue's "CALL ME QUEEN OmeU" slot carries German subtitles.
    nestkino.titled("Call Me Queen").showtimes.map(_.format).distinct shouldBe Seq(List("OmU"))
    nestkino.titled("Naza").showtimes.count(_.format == List("OmeU")) shouldBe 4
    nestkino.flatMap(_.showtimes).count(_.format == List("OmU")) should be > 20
    capitol.flatMap(_.showtimes).flatMap(_.format) shouldBe empty   // German films and dubs: unmarked
  }

  "KinoheldClient.formatTokens" should "read the subtitle language before the venue's flags" in {
    KinoheldClient.formatTokens(Seq("LANGUAGE" -> "subtitled"), Some("en")) shouldBe List("OmeU")
    KinoheldClient.formatTokens(Nil, Some("de")) shouldBe List("OmU")
    KinoheldClient.formatTokens(Seq("LANGUAGE" -> "omdu"), None) shouldBe List("OmU")
    KinoheldClient.formatTokens(Seq("TECHNOLOGY" -> "imax", "TECHNOLOGY" -> "3d", "LANGUAGE" -> "original"), None) shouldBe
      List("IMAX", "3D", "OV")
    KinoheldClient.formatTokens(Seq("EVENT" -> "sneak-preview", "MISCELLANEOUS" -> "kids"), None) shouldBe Nil
  }

  "KinoheldClient.linkTrusted" should "trust a link the venue's name shares a word with, or a placeholder name" in {
    KinoheldClient.linkTrusted("Forgotten Island", "Die vergessene Insel", Some("Forgotten Island")) shouldBe true
    KinoheldClient.linkTrusted("KINOHELD_DUMMY_BUEHNEMITKLEINKUNST", "Dan Popek - The joy of piano", None) shouldBe true
    KinoheldClient.linkTrusted("Nordische Inseln", "Life Itself", None) shouldBe false
    // A shared article is not a shared film.
    KinoheldClient.linkTrusted("Die Assistentin", "Die Mutter", None) shouldBe false
    // A mystery screening names no film, so no film linked to it is the venue's.
    KinoheldClient.linkTrusted("Sneak_nov", "Sneak Over", Some("Sneak Over")) shouldBe false
  }

  "KinoheldClient.parsePage" should "keep the venue's own name, and none of a renamed entry's facts" in {
    val body =
      """{"data":{"programShows":{"paginatorInfo":{"hasMorePages":false},"data":[{
        |"name":"Tyketto + Special Guest","beginning":"2026-11-07T20:00:00+01:00","urlSlug":"1","deeplink":null,
        |"flags":[],"subtitleLanguage":null,"auditorium":null,"cinema":null,
        |"movie":{"id":"74283","title":"Tyketto + Special Guest","titleOriginal":"Rock Around the Clock",
        |"urlSlug":"ausser-rand-und-band-rock-around-the-clock","duration":76,"productionYear":null,
        |"description":"In der Provinz entdeckt der Bandmanager Steve Hollis eine Rock-'n'-Roll-Band",
        |"directors":[{"name":"Fred F. Sears"}],"actors":[{"name":"Bill Haley"}],
        |"thumbnailImage":{"url":"https://static.kinoheld.de/images/film/ausser-rand-und-band-74283.v17459015592183.jpg"}}}]}}}""".stripMargin
    val show = KinoheldClient.parsePage(body, latestYear = Today.getYear + 1).shows.loneElement
    show.film shouldBe KinoheldClient.Film(id = None, title = "Tyketto + Special Guest")
    show.renamedEntry shouldBe Some("74283")
  }

  private def poster(stem: String) = Some(s"https://static.kinoheld.de/images/film/$stem.v17483032301696.jpg")

  // kinoheld's entries are reused: a venue renames an old film's entry for its next event, and the entry keeps the old
  // film's slug, poster, original title, credit, runtime and synopsis (prod 2026-10-21: entry 60643, made for "Hodder
  // rettet die Welt", titled "Über Unterbiberger - Vom Woid in die Welt" at Filmforum Landsberg; 74283, made for "Rock
  // Around the Clock", titled "Tyketto + Special Guest" at Kaminwerk).
  "KinoheldClient.entryRenamed" should "name an entry its title shares no word of the original title with, nor half its slug and poster" in {
    KinoheldClient.entryRenamed("Über Unterbiberger - Vom Woid in die Welt", Some("En som Hodder"),
      Some("hodder-rettet-die-welt"), poster("hodder-rettet-die-welt-60643")) shouldBe true
    KinoheldClient.entryRenamed("Tyketto + Special Guest", Some("Rock Around the Clock"),
      Some("ausser-rand-und-band-rock-around-the-clock"), poster("ausser-rand-und-band-74283")) shouldBe true
    KinoheldClient.entryRenamed("Guido Cantz - Komische Zeiten", Some("The Love Punch"),
      Some("wie-in-alten-zeiten"), poster("wie-in-alten-zeiten-931")) shouldBe true
    KinoheldClient.entryRenamed("Über Unterbiberger - Vom Woid in die Welt", Some("Октябрь"), Some("der-7-oktober-die-stadt-und-das-leben"),
      poster("oktober-oktober-1917-zehn-tage-die-die-welt-erschuetterten-71321")) shouldBe true
  }

  it should "still name an entry whose poster is named for no counted word at all" in {
    KinoheldClient.entryRenamed("Über Unterbiberger - Vom Woid in die Welt", Some("En som Hodder"),
      Some("hodder-rettet-die-welt"), poster("der-die-das-60643")) shouldBe true
  }

  it should "not name an entry one of whose names spells its title, nor one stating no original title" in {
    // a German title beside a foreign original, the poster named for the German title
    KinoheldClient.entryRenamed("Mit leiser Stimme", Some("À voix basse"), Some("in-a-whisper"), poster("mit-leiser-stimme-94793")) shouldBe false
    // a slug left from the entry's first title, the poster and the credit the film's
    KinoheldClient.entryRenamed("Der Leopard", Some("Il gattopardo"), Some("rampart"), poster("der-leopard-36349")) shouldBe false
    KinoheldClient.entryRenamed("Regio Tales", Some("Heads and Tales"), Some("regio-tales"), None) shouldBe false
    KinoheldClient.entryRenamed("Die vergessene Insel", Some("Forgotten Island"), Some("die-vergessene-insel"), None) shouldBe false
    // a German title translating the original, which it shares a word with
    KinoheldClient.entryRenamed("Festtagsspaß mit Peppa - Das Kinoerlebnis", Some("Festive Fun with Peppa"),
      Some("festive-fun-with-peppa-cinema-experience"), None) shouldBe false
    // an entry made under its original title, then given its German one
    KinoheldClient.entryRenamed("Schach dem Teufel", Some("Beat the Devil"), Some("beat-the-devil"), None) shouldBe false
    KinoheldClient.entryRenamed("Nur geträumt", Some("Juste une illusion"), Some("juste-une-illusion"), None) shouldBe false
    // the Filmmuseum bills Fellini by his own title: no original title says which film the entry was made for
    KinoheldClient.entryRenamed("E la nave va", None, Some("fellinis-schiff-der-traeume"), poster("fellinis-schiff-der-traeume-1")) shouldBe false
    // a venue's own entry, named by a hash: nothing to compare
    KinoheldClient.entryRenamed("Alte Liebe", Some("Old Love"), Some("6a879d07bd18315fab310531"), None) shouldBe false
  }

  "KinoheldClient.parsePage" should "keep the venue's own name, and none of the facts kinoheld guessed for an event's entry" in {
    val body =
      """{"data":{"programShows":{"paginatorInfo":{"hasMorePages":false},"data":[{
        |"name":"Ping Pong Session","beginning":"2026-11-07T20:00:00+01:00","urlSlug":"1","deeplink":null,
        |"flags":[],"subtitleLanguage":null,"auditorium":null,"cinema":null,
        |"movie":{"id":"88823","title":"Ping Pong Session","titleOriginal":"Ping Pong","urlSlug":"ping-pong-session",
        |"duration":null,"productionYear":null,"description":null,"genres":[{"name":"Animation"}],
        |"directors":[{"name":"Yu Tianji"}],"actors":[],"thumbnailImage":null}}]}}}""".stripMargin
    val show = KinoheldClient.parsePage(body, latestYear = Today.getYear + 1).shows.loneElement
    show.film shouldBe KinoheldClient.Film(id = None, title = "Ping Pong Session")
    show.guessedEntry shouldBe Some("88823")
  }

  // A venue's event gets a catalogue entry of its own name, which kinoheld fills from a film database by that name: no
  // year, no runtime, and the original title, credit and cast of a film titled with part of it (prod 2026-10-22:
  // "Ping Pong Session" -> Ping Pong (2025), "Helmut Schleich" -> Helmut, "Sunday Night Jazz" -> Sunday Night).
  "KinoheldClient.entryGuessed" should "name a yearless, runtimeless entry whose original title is part of its title" in {
    KinoheldClient.entryGuessed("Ping Pong Session", Some("Ping Pong"), year = None, runtime = None) shouldBe true
    KinoheldClient.entryGuessed("Helmut Schleich", Some("Helmut"), None, None) shouldBe true
    KinoheldClient.entryGuessed("ICONIC MOVIE", Some("ICONIC"), None, None) shouldBe true
    KinoheldClient.entryGuessed("Regio Tales", Some("Heads and Tales"), None, None) shouldBe true
    KinoheldClient.entryGuessed("Christmas Time Machine", Some("Time Machine"), None, None) shouldBe true
  }

  it should "not name an entry with a year or a runtime, a translated title, or a title the original title spells out" in {
    // a catalogue film: its year and runtime are the distributor's
    KinoheldClient.entryGuessed("Ping Pong Session", Some("Ping Pong"), year = Some(2025), runtime = None) shouldBe false
    KinoheldClient.entryGuessed("Ping Pong Session", Some("Ping Pong"), year = None, runtime = Some(15)) shouldBe false
    // a festival film's own title, or none beside it
    KinoheldClient.entryGuessed("Nuisance Bear", None, None, None) shouldBe false
    KinoheldClient.entryGuessed("Falcon Lake", Some("Falcon Lake"), None, None) shouldBe false
    // a German title translating the original
    KinoheldClient.entryGuessed("Red Rocks", Some("Les Roches Rouges"), None, None) shouldBe false
    KinoheldClient.entryGuessed("Festtagsspaß mit Peppa - Das Kinoerlebnis", Some("Festive Fun with Peppa"), None, None) shouldBe false
    // the venue's title is the original's, shortened
    KinoheldClient.entryGuessed("Cloud", Some("Cloud クラウド"), None, None) shouldBe false
    KinoheldClient.entryGuessed("Ghost in the Cell", Some("Ghost in the Cell 2"), None, None) shouldBe false
    // a strand's or a translation's billing, one part of which is the film's original title
    KinoheldClient.entryGuessed("FRAUENWELTEN 2026: KILLING ANNA", Some("Killing Anna"), None, None) shouldBe false
    KinoheldClient.entryGuessed("Viva a Vida - Auf das Leben", Some("Viva a Vida"), None, None) shouldBe false
    KinoheldClient.entryGuessed("Bratři | Brüder", Some("Bratři"), None, None) shouldBe false
    // a distributor's entry, its year and runtime not yet known
    KinoheldClient.entryGuessed("MINIONS & MONSTER", Some("Minions 3"), None, None, countries = Seq("Vereinigte Staaten")) shouldBe false
  }

  "KinoheldClient.morePages" should "go on while the last page says so and lists a show, never past an empty one" in {
    val show = KinoheldClient.Show(KinoheldClient.Film(id = None, title = "Film"), LocalDateTime.of(2026, 11, 5, 20, 0), None, None, Nil)
    KinoheldClient.morePages(Seq(KinoheldClient.Page(Seq(show), hasMorePages = true))) shouldBe true
    KinoheldClient.morePages(Seq(KinoheldClient.Page(Seq(show), hasMorePages = true), KinoheldClient.Page(Nil, hasMorePages = true))) shouldBe false
    KinoheldClient.morePages(Seq(KinoheldClient.Page(Seq(show), hasMorePages = false))) shouldBe false
  }

  "KinoheldClient.morePages" should "not go on from an empty programme" in {
    KinoheldClient.morePages(Nil) shouldBe false
  }

  "KinoheldClient.formatTokens" should "read each language flag a venue sets without a subtitle language" in {
    KinoheldClient.formatTokens(Seq("LANGUAGE" -> "omeu"), None)      shouldBe List("OmeU")
    KinoheldClient.formatTokens(Seq("LANGUAGE" -> "omu"), None)       shouldBe List("OmU")
    KinoheldClient.formatTokens(Seq("LANGUAGE" -> "subtitled"), None) shouldBe List("OmU")
    KinoheldClient.formatTokens(Seq("LANGUAGE" -> "ov"), None)        shouldBe List("OV")
  }

  "KinoheldClient.linkTrusted" should "count a three-letter word as a shared word" in {
    KinoheldClient.linkTrusted("Ben", "Ben", None) shouldBe true
  }

  // A renamed entry: the title shares no word with the original title, and neither the slug nor the poster is named
  // from the title. Each case below changes one input so that the entry is NOT renamed, or is, for one reason only.
  "KinoheldClient.entryRenamed" should "count the transliterated spelling of a title word when the slug shares it" in {
    // "über" is slugged "ueber", "käse" "kaese", "köln" "koeln", "fuß" "fuss"
    for (word, slugged) <- Seq("Über" -> "ueber", "Käse" -> "kaese", "Köln" -> "koeln", "Fuß" -> "fuss") do
      withClue(word) {
        KinoheldClient.entryRenamed(s"$word Xylo", Some("Completely Different"), Some(s"$slugged-qqqq"), None) shouldBe false
      }
  }

  it should "take one spelling of the title word as shared when the slug has it, not all of them" in {
    KinoheldClient.entryRenamed("Über Hund", Some("Completely Different"), Some("ueber-katze"), None) shouldBe false
  }

  it should "need the slug to share half of the SHORTER of the two names" in {
    KinoheldClient.entryRenamed("Hund", Some("Completely Different"), Some("hund-katze-maus-vogel"), None) shouldBe false
  }

  it should "name the poster by its file, not by the directories of its URL" in {
    KinoheldClient.entryRenamed("Hund", Some("Completely Different"), Some("zeta-omega"),
      Some("https://hund.example.com/posters/gamma-delta-1.v2.jpg")) shouldBe true
  }

  it should "not call an entry renamed when its slug names the original title in another spelling" in {
    KinoheldClient.entryRenamed("Hund Katze", Some("Ueber Alles"), Some("über-alles"), None) shouldBe false
  }

  it should "count words of three letters, and hash-like words of ten or more letters and digits as none" in {
    // "ben" is a counted word: shared with the slug, the entry is not renamed
    KinoheldClient.entryRenamed("Ben Xylophon", Some("Completely Different"), Some("ben-qwerty"), None) shouldBe false
    // a title that is only a hash names no word, so there is nothing a renaming could contradict
    KinoheldClient.entryRenamed("3f2a9b1c8d", Some("Completely Different"), Some("other-thing"), None)     shouldBe false
    KinoheldClient.entryRenamed("3f2a9b1c8d7e", Some("Completely Different"), Some("other-thing"), None)   shouldBe false
    // a long word with a letter past f, a short word with a digit, and a long word of letters only are words
    KinoheldClient.entryRenamed("abcdefghij1", Some("Completely Different"), Some("other-thing"), None) shouldBe true
    KinoheldClient.entryRenamed("Abc1", Some("Completely Different"), Some("other-thing"), None)        shouldBe true
    KinoheldClient.entryRenamed("Abcdef", Some("Completely Different"), Some("other-thing"), None)       shouldBe true
  }

  private def programOf(movie: String, name: String): KinoheldClient.Show = {
    val body =
      s"""{"data":{"programShows":{"paginatorInfo":{"hasMorePages":false},"data":[{
         |"name":"$name","beginning":"2026-11-07T20:00:00+01:00","urlSlug":"1","deeplink":null,
         |"flags":[],"subtitleLanguage":null,"auditorium":null,"cinema":null,"movie":$movie}]}}}""".stripMargin
    KinoheldClient.parsePage(body, latestYear = 2026).shows.loneElement
  }

  private def movieJson(title: String, original: String, duration: Int, year: String): String =
    s"""{"id":"9","title":"$title","titleOriginal":"$original","urlSlug":"slug","duration":$duration,
       |"productionYear":"$year","description":null}""".stripMargin

  "KinoheldClient.parsePage" should "keep a linked film's year up to the latest year, from the first four characters of its date" in {
    val film = programOf(movieJson("Gamma Film", "Gamma Film", 90, "2026-05-01"), "Gamma Film").film
    film.year           shouldBe Some(2026)
    film.runtimeMinutes shouldBe Some(90)
    programOf(movieJson("Gamma Film", "Gamma Film", 90, "2027-05-01"), "Gamma Film").film.year shouldBe None
  }

  it should "read a runtime of zero as none" in {
    programOf(movieJson("Gamma Film", "Gamma Film", 0, "2025"), "Gamma Film").film.runtimeMinutes shouldBe None
  }

  it should "trust an entry stating a runtime or a year, and doubt an event's entry stating neither" in {
    // "Ping Pong Session" on the entry made for "Ping Pong": guessed facts only when it states no year and no runtime
    val withRuntime = programOf(movieJson("Ping Pong Session", "Ping Pong", 90, ""), "Ping Pong Session")
    withRuntime.film.id           shouldBe Some("9")
    withRuntime.guessedEntry      shouldBe None
    val withYear = programOf(movieJson("Ping Pong Session", "Ping Pong", 0, "2025-01-01"), "Ping Pong Session")
    withYear.film.id              shouldBe Some("9")
    withYear.guessedEntry         shouldBe None
    val neither = programOf(movieJson("Ping Pong Session", "Ping Pong", 0, ""), "Ping Pong Session")
    neither.film.id               shouldBe None
    neither.guessedEntry          shouldBe Some("9")
  }
}
