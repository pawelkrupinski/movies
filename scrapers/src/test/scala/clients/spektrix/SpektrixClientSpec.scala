package clients.spektrix

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import models.UkRoster
import play.api.libs.json.{JsObject, Json}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.SpektrixClient

import java.time.{LocalDate, LocalDateTime}

/** Replays 2026-10-12 captures of the ICA's public Spektrix v3 API (`WriteSpektrix`):
 *  `system.spektrix.com/ica/api/v3/events?instanceStart_from=2026-10-12` and
 *  `…/instances?startFrom=2026-10-12`.
 *
 *  The ICA had never had a showtime from Flicks, its only source, though its own box
 *  office sells the cinema two months ahead beside gigs, talks and exhibitions. */
class SpektrixClientSpec extends AnyFlatSpec with Matchers with OptionValues with _root_.clients.tools.ResultsByTitle {

  private val today   = LocalDate.of(2026, 10, 12)
  protected val results = new SpektrixClient(new FakeHttpFetch("spektrix"), "ica", UkRoster("InstituteOfContemporaryArts"), today).fetch()

  "SpektrixClient.fetch" should "read the ICA's cinema programme Flicks never listed" in {
    results.size shouldBe 122
    results.flatMap(_.showtimes).size shouldBe 209
    results.map(_.cinema).toSet shouldBe Set(UkRoster("InstituteOfContemporaryArts"))
    results.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 17)
  }

  it should "join each performance to its event, with the screen the box office names" in {
    val film = byTitle("Case 137")
    film.movie.runtimeMinutes shouldBe Some(115)
    film.showtimes.map(s => (s.dateTime, s.room.value)) shouldBe Seq(
      LocalDateTime.of(2026, 10, 16, 20, 30) -> "Cinema 2",
      LocalDateTime.of(2026, 10, 17, 18, 30) -> "Cinema 2",
      LocalDateTime.of(2026, 10, 18, 18, 0)  -> "Cinema 2",
      LocalDateTime.of(2026, 10, 20, 18, 30) -> "Cinema 1",
      LocalDateTime.of(2026, 10, 21, 17, 30) -> "Cinema 1",
      LocalDateTime.of(2026, 10, 22, 20, 20) -> "Cinema 2")
    film.externalIds shouldBe Map("spektrix" -> "787201AVMBLKGGCTLQMLSMRGKKRJGKMGS")
  }

  it should "keep only what the box office files as film, not its gigs, talks or exhibition slots" in {
    // ICA files them under `attribute_Category`: Films / Live / Talks & Engagement / Exhibitions.
    byTitle.keySet should contain ("Barrio Triste")
    byTitle.keySet should not contain "Zukovstheworld"
    byTitle.keySet should not contain "Alabaster dePlume"
    byTitle.keySet.filter(_.startsWith("Autumn Knight")) shouldBe empty
    byTitle.keySet.filter(_.startsWith("Book Launch + Talk")) shouldBe empty
  }

  // 2026-10-12 capture of `galadurham`, which sells the Gala in Durham, the Consett
  // Empire and Bishop Auckland Town Hall through one client.
  private def gala(venue: String) =
    new SpektrixClient(new FakeHttpFetch("spektrix"), "galadurham", UkRoster("GalaCinemaDurham"), today, Some(venue)).fetch()

  "A multi-venue Spektrix client" should "list only the building the venue names" in {
    gala("Gala Theatre & Cinema").flatMap(_.showtimes) should have size 33
    gala("Consett Empire").flatMap(_.showtimes) should have size 23
  }

  it should "take the box office's building tag off the title, where it read as a gala night" in {
    // "Verity (15) (Gala)" with `attribute_Sitename: "Gala"`: the live-event filter's
    // `gala` marker dropped every film billed so until the tag came off.
    val films = gala("Gala Theatre & Cinema").map(cm => cm.movie.title -> cm).toMap
    films("Verity (15)").showtimes should have size 5
    films("Verity (15)").movie.rawTitle shouldBe Some("Verity (15) (Gala)")
    films.keySet.filter(_.contains("(Gala)")) shouldBe empty
  }

  "SpektrixClient on Broadway Nottingham" should "read a boolean film filing and the film's credits off its attributes" in {
    // 2026-10-12 capture of `broadwaynottingham`: films carry `attribute_Film: true`, the
    // opera and ballet relays `attribute_EventCinema: true`, and no category text at all.
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "broadwaynottingham", UkRoster("BroadwayCinemaNottingham"), today)
      .fetch().map(cm => cm.movie.title -> cm).toMap
    // 299, not 305: the four `Film Course` events (the venue's "Weekly Film Courses" and "One-Day Courses & Workshops", 6 sessions) teach film, they screen none.
    films.values.flatMap(_.showtimes) should have size 299
    films.keySet should contain ("Met Opera: Macbeth")
    films.keySet.filter(t => t.contains("Film School") || t.contains("Rocky: The Roots") || t.startsWith("Monsters ")) shouldBe empty
    val arrietty = films("Arrietty (Dubbed)")
    arrietty.director shouldBe Seq("Hiromasa Yonebayashi")
    arrietty.cast shouldBe Seq("Saoirse Ronan", "Tom Holland", "Olivia Colman")
    arrietty.movie.releaseYear shouldBe Some(2011)
    arrietty.ageRating shouldBe Some("U")
    arrietty.showtimes.map(s => (s.dateTime, s.room)) shouldBe Seq(
      LocalDateTime.of(2026, 10, 17, 14, 15) -> Some("4"),
      LocalDateTime.of(2026, 10, 18, 14, 15) -> Some("4"))
  }

  it should "read the production countries a box office files, one each" in {
    // Broadway files `attribute_CountryOfOrigin: "Poland/Germany"`; Derby QUAD `attribute_FilmCountryOfOrigin`.
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "broadwaynottingham", UkRoster("BroadwayCinemaNottingham"), today)
      .fetch().map(cm => cm.movie.title -> cm).toMap
    films("Fatherland").movie.countries shouldBe Seq("Poland", "Germany")
    films("Arrietty (Dubbed)").movie.countries shouldBe Seq("Japan")
  }

  "SpektrixClient on Old Market Hall" should "drop the ticket products and test events filed among the films" in {
    // 2026-10-12 capture of `theatresevern` (Theatre Severn + Old Market Hall).
    val titles = new SpektrixClient(new FakeHttpFetch("spektrix"), "theatresevern", UkRoster("OldMarketHallShrewsbury"), today, Some("Old Market Hall"))
      .fetch().map(_.movie.title).toSet
    titles should contain ("The Incomer (12A)")
    titles should not contain "WatchWord Glasses"   // captioning-glasses hire, 48 "performances"
    titles should not contain "Name a Seat"
    titles should not contain "Test Walker Cinema"
    titles should not contain "NATIONAL THEATRE LIVE: GOLDEN BOY" // Theatre Severn's, not this building's
  }

  "SpektrixClient.filmsOf" should "list nothing for a box office that files nothing as film" in {
    // OnFife sells four halls' gigs, panto and films with no film filing a rule can read;
    // a guess would list its concerts, so the venue keeps its Flicks fallback instead.
    val events = objects("""[{"id":"1","name":"Hamnet","attribute_Genre":"Drama"},
                             {"id":"2","name":"Wicked","attribute_Genre":""}]""")
    SpektrixClient.filmsOf(events) shouldBe empty
  }

  it should "read the film filing off whichever attribute the client named, word-bounded" in {
    val events = objects("""[{"id":"1","name":"Hamnet","attribute_EventType":"Cinema"},
                             {"id":"2","name":"Filmmaker talk","attribute_EventType":"Filmmaker Talks"},
                             {"id":"3","name":"Jazz Night","attribute_EventType":"Music"},
                             {"id":"4","name":"Nosferatu","attribute_Genre1":"Screen"},
                             {"id":"5","name":"Tosca","attribute_EventCinema":true},
                             {"id":"6","name":"Stand-up","attribute_Comedy":true}]""")
    SpektrixClient.filmsOf(events).map(e => (e \ "id").as[String]) shouldBe Seq("1", "4", "5")
  }

  // Replays a 2026-10-16 capture of Leeds Heritage Theatres' Spektrix events and instances (`WriteSpektrix --record
  // leedsheritagetheatres`), trimmed to its films: the only Spektrix client billing `attribute_Website` ("HPPH", the
  // Hyde Park Picture House) beside `attribute_TheatreWebsiteGenre` and `attribute_TheatreWebsiteCommission`.
  "SpektrixClient.fetch (Leeds Heritage)" should "read the building off its site and venue attributes, not a website's" in {
    // each carries "site" inside another word: read as the building, they put the performance elsewhere and their value
    // came off the title as a building tag
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "leedsheritagetheatres", UkRoster("HydeParkPictureHouse"),
      LocalDate.of(2026, 10, 16), Some("Hyde Park Picture House")).fetch().map(cm => cm.movie.title -> cm).toMap
    films.keySet.filter(_.contains("HPPH")) shouldBe empty
    films("Blue Velvet").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 10, 24, 22, 30))
  }

  // Replays a 2026-10-13 capture of DCA's Spektrix events and instances (`WriteSpektrix --record dundeeca`): its
  // festival films open the description with a facts sheet, one "Label: value" line each, which the recording of run
  // 38326582997 carried as The Everest Dream's synopsis.
  "SpektrixClient.fetch (DCA)" should "read a synopsis past the facts sheet heading the description" in {
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "dundeeca", UkRoster("DundeeContemporaryArtsDCA"), LocalDate.of(2026, 10, 13))
      .fetch().map(cm => cm.movie.title -> cm).toMap
    val everest = films("The Everest Dream + Q&A").synopsis.value
    everest should not startWith "Director:"
    everest should include ("inspiring mountaineering documentary")
    films.values.flatMap(_.synopsis).filter(_.matches("""(?s)(?i)\s*(director|country|year|duration)\s*:.*""")) shouldBe empty
  }

  // Replays a 2026-10-13 capture of Taunton Brewhouse's Spektrix events and instances (`WriteSpektrix --record
  // brewhousetaunton`): its Royal Ballet & Opera relays list "Cast:" and "Creatives:" first and head the story
  // "Synopsis:", which the recording of run 38326582997 carried whole as five relays' synopsis.
  "SpektrixClient.fetch (Taunton Brewhouse)" should "read a synopsis from its heading on, past the cast and creatives" in {
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "brewhousetaunton", UkRoster("TauntonBrewhouse"), LocalDate.of(2026, 10, 13))
      .fetch().map(cm => cm.movie.title -> cm).toMap
    val carmen = films("RBO Live - Carmen").synopsis.value
    carmen should startWith ("Under the oppressive heat of the Spanish sun")
    carmen should not include "Creatives:"
    films.values.flatMap(_.synopsis).filter(_.matches("""(?s)(?i)[\s ]*cast\s*:.*""")) shouldBe empty
  }

  private def objects(json: String): Seq[JsObject] = Json.parse(json).as[Seq[JsObject]]

  // 2026-11-03 captures of `lighthousepoole` (`duration: 0` on every event, the film's running time as text in
  // `attribute_RunningTime`) and `dukeslancaster` (`attribute_AgeCertificate`).
  private val november = LocalDate.of(2026, 11, 3)
  private lazy val lighthouse =
    new SpektrixClient(new FakeHttpFetch("spektrix"), "lighthousepoole", UkRoster("LighthousePoole"), november).fetch()
  private def lighthouseFilm(prefix: String) = lighthouse.find(_.movie.title.startsWith(prefix)).value

  "SpektrixClient.fetch (Lighthouse Poole)" should "read the film's running time off the text the box office states it in" in {
    lighthouseFilm("Anna & The Apocalypse").movie.runtimeMinutes shouldBe Some(93)  // "1h 33m (+short film, Q+A)"
    lighthouseFilm("Fjord").movie.runtimeMinutes shouldBe Some(146)                 // "2h 26m (plus ads and trailers)"
    lighthouseFilm("Dementia Friendly: White Christmas").movie.runtimeMinutes shouldBe Some(120) // "2h (plus 15m interval)"
    lighthouse.count(_.movie.runtimeMinutes.isDefined) should be > 20
  }

  it should "state no running time where the figure includes an interval or is not settled" in {
    lighthouseFilm("NT Live: Golden Boy").movie.runtimeMinutes shouldBe None    // "3h TBC (no ads or trailers)"
    lighthouseFilm("RBO: Romeo & Juliet").movie.runtimeMinutes shouldBe None    // "2h 50m (… incl two intervals)"
  }

  "SpektrixClient.fetch (Broadway)" should "take the film's own duration over the slot it is booked into" in {
    // Broadway's `duration` is the slot, ads and trailers included: Die Hard (132 min) is booked for 152.
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "broadwaynottingham", UkRoster("BroadwayCinemaNottingham"), today)
      .fetch().map(cm => cm.movie.title -> cm).toMap
    films("Die Hard").movie.runtimeMinutes shouldBe Some(132)
    films("Elf").movie.runtimeMinutes shouldBe Some(97)
    // "99min / 87", a double bill's two films, states no one runtime: the slot stands, as before.
    films("Double-bill: Candyman (1992 & 2021)").movie.runtimeMinutes shouldBe Some(236)
  }

  "SpektrixClient.fetch (Leeds Heritage)" should "read the original title a box office files" in {
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "leedsheritagetheatres", UkRoster("HydeParkPictureHouse"),
      LocalDate.of(2026, 10, 16), Some("Hyde Park Picture House")).fetch().map(cm => cm.movie.title -> cm).toMap
    films("The Secret World of Arrietty").movie.originalTitle shouldBe Some("Karigurashi no Arietti")
    films("Case 137").movie.originalTitle shouldBe Some("Ddossier 137")
    films("Blue Velvet").movie.originalTitle shouldBe None
  }

  "SpektrixClient.fetch (The Dukes)" should "read the certificate off `attribute_AgeCertificate`" in {
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "dukeslancaster", UkRoster("TheDukesLancaster"), november)
      .fetch().map(cm => cm.movie.title -> cm).toMap
    films("Fjord (15)").ageRating shouldBe Some("15")
    films("Wildwood (12A)").ageRating shouldBe Some("12A")
  }

  "SpektrixClient.fetch (Brewery Arts Centre Kendal)" should "take the certificate from the attribute that holds one, not from `attribute_Classification: Cinema`" in {
    // 2026-11-05 capture of `breweryarts`: every event files `attribute_Classification: "Cinema"` (a category) before
    // `attribute_FilmCertificate: "12A"`.
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "breweryarts", UkRoster("BreweryArtsCentreKendal"), LocalDate.of(2026, 11, 5))
      .fetch().map(cm => cm.movie.title -> cm).toMap
    films("3000 Feet +Live Q&A").ageRating shouldBe Some("12A")
    films("Die Hard").ageRating shouldBe Some("15")
    films.values.count(_.ageRating.isDefined) should be > 60
  }

  // Replays a 2026-11-16 capture of BEAM Hertford's Spektrix events and instances (`beamhertford`): its Dune (2021)
  // is typed a field over — `attribute_Director: "2021"`, `attribute_YearOfRelease: "Denis Villeneuve"` — which the
  // UK recording of run 43776576498 carried as the film's director.
  "SpektrixClient.fetch (BEAM Hertford)" should "read a director and year the box office typed into each other's field" in {
    val films = new SpektrixClient(new FakeHttpFetch("spektrix"), "beamhertford", UkRoster("BEAMHertfordTheatre"),
      LocalDate.of(2026, 11, 16)).fetch().map(cm => cm.movie.title -> cm).toMap
    films("Dune").director shouldBe Seq("Denis Villeneuve")
    films("Dune").movie.releaseYear shouldBe Some(2021)
    films("Dune: Part Two").director shouldBe Seq("Denis Villeneuve")
    films("Dune: Part Two").movie.releaseYear shouldBe Some(2024)
    films.values.flatMap(_.director).filter(_.matches("""[\d\s./:-]+""")) shouldBe empty
  }

  "SpektrixClient.parse" should "read the production country a box office files as `attribute_Country`" in {
    // MAC Birmingham files `attribute_Country: "Switzerland"`.
    val events    = Json.arr(Json.obj("id" -> "1", "name" -> "A Talent For Murder", "duration" -> 121,
      "attribute_Category" -> "Film", "attribute_Country" -> "Switzerland"))
    val instances = Json.arr(Json.obj("start" -> "2026-11-04T18:00:00", "event" -> Json.obj("id" -> "1")))
    SpektrixClient.parse(events, instances, UkRoster("LighthousePoole"), november).map(_.movie.countries) shouldBe Seq(Seq("Switzerland"))
  }

  "SpektrixClient.runtimeIn" should "read the minutes a running-time attribute states for the film alone" in {
    Seq("106" -> Some(106), "140 minutes" -> Some(140), "1h" -> Some(60), "1h 33m" -> Some(93),
      "1hr 50 mins" -> Some(110), "2hrs 15mins (plus ads and trailers)" -> Some(135),
      "1h 39m (no ads and trailers, plus Q&A)" -> Some(99)).foreach { case (text, minutes) =>
      withClue(text)(SpektrixClient.runtimeIn(text) shouldBe minutes)
    }
  }

  it should "read nothing from a figure that is not the film's alone, not settled or not a time" in {
    Seq("2h (including interval)", "1hr 31mins (incl interval)", "3h TBC (no ads or trailers)", "TBC", "0",
      "99min / 87", "approx 2h", "2h (approx)", "", "Ninety minutes", "1h 30m (a) (b)").foreach { text =>
      withClue(text)(SpektrixClient.runtimeIn(text) shouldBe None)
    }
  }

  // 2026-12-03 captures of two more rostered clients (whole events, and the performances of the events removed, nothing else altered):
  // MacRobert Stirling files films as `attribute_EventType: "Film"` beside its theatre and music, the Marina Theatre Lowestoft as
  // `attribute_EventGenre: "Screenings"`.
  private val onDec3 = LocalDate.of(2026, 12, 3)
  private def scrape(client: String, venue: String) = new SpektrixClient(new FakeHttpFetch("spektrix"), client, UkRoster(venue), onDec3).fetch()

  "The venues wired from their own Spektrix client" should "keep each client's own film filing and drop its live shows" in {
    val macrobert = scrape("macrobert", "MacrobertArtCentreStirling")
    macrobert should have size 8
    macrobert.flatMap(_.showtimes) should have size 65
    val marina = scrape("marinatheatre", "MarinaTheatreLowestoft")
    marina should have size 6
    marina.flatMap(_.showtimes) should have size 10
  }

  it should "read the trailer a box office links, off whichever attribute the client named" in {
    val macrobert = scrape("macrobert", "MacrobertArtCentreStirling").map(cm => cm.movie.title -> cm).toMap   // attribute_TrailerLink
    macrobert("A Talent for Murder").trailerUrl shouldBe Some("https://www.youtube.com/watch?v=ZNHny9QvydQ")
    val brewery = new SpektrixClient(new FakeHttpFetch("spektrix"), "breweryarts", UkRoster("BreweryArtsCentreKendal"), LocalDate.of(2026, 11, 5))
      .fetch().map(cm => cm.movie.title -> cm).toMap                                                          // attribute_VideoURL
    brewery("A Talent For Murder").trailerUrl shouldBe Some("https://www.youtube.com/watch?v=IzFgGhFrx0o")
    brewery("A Judgement in Stone (La Cérémonie)").trailerUrl.value should startWith ("https://www.criterionchannel.com/")
  }

  it should "read the genres a box office files, never the film filing itself (\"Event Cinema\", \"Screen\")" in {
    val brewery = new SpektrixClient(new FakeHttpFetch("spektrix"), "breweryarts", UkRoster("BreweryArtsCentreKendal"), LocalDate.of(2026, 11, 5))
      .fetch().map(cm => cm.movie.title -> cm).toMap
    brewery("A Talent For Murder").movie.genres shouldBe Seq("CRIME")                                          // attribute_FilmGenre
    val leeds = new SpektrixClient(new FakeHttpFetch("spektrix"), "leedsheritagetheatres", UkRoster("HydeParkPictureHouse"),
      LocalDate.of(2026, 10, 16), Some("Hyde Park Picture House")).fetch().map(cm => cm.movie.title -> cm).toMap
    leeds("Blue Velvet").movie.genres shouldBe Seq("Mystery", "Thriller")                                      // attribute_Genre1 + 2
    val broadway = new SpektrixClient(new FakeHttpFetch("spektrix"), "broadwaynottingham", UkRoster("BroadwayCinemaNottingham"), today)
      .fetch().map(cm => cm.movie.title -> cm).toMap
    broadway("Met Opera: Macbeth").movie.genres shouldBe empty                                                 // Genre1 "Event Cinema"
  }

  it should "read every performance from today on, to the last one the box office sells" in {
    val marina = scrape("marinatheatre", "MarinaTheatreLowestoft")
    marina.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min should be >= onDec3
    marina.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max should be > LocalDate.of(2027, 6, 1)   // no near-term-only cut
  }

  // 2026-12-03 captures of Courtyard Hereford (`courtyardhereford`: genre "Cinema" / "Live Screenings" and a film sub-genre beside classes, music and comedy) and of
  // Selladoor's client, which sells Key Theatre Peterborough, the New Theatre Peterborough and North Devon Theatres (films filed "Film and Cinema"): events and
  // instances of the films kept, three other events each.
  it should "read the Courtyard's films, and only the Key Theatre's films of the client that sells three buildings" in {
    val courtyard = scrape("courtyardhereford", "CourtyardHereford")
    courtyard should have size 54
    courtyard.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max should be > LocalDate.of(2027, 5, 1)
    val key = new SpektrixClient(new FakeHttpFetch("spektrix"), "selladoor", UkRoster("KeyTheatrePeterborough"), onDec3, Some("Key Theatre Peterborough")).fetch()
    key should have size 12
    key.flatMap(_.showtimes) should have size 12
  }

  // 2026-12-05 captures of two clients that file their films less obviously than the rest (events and instances of the events kept):
  // Tyneside Cinema's `tynesidecinema` sells one cinema and files no event as "film" (its `attribute_Medium` is "Live Action"), and
  // Storyhouse Chester's `storyhousechester` sells the theatre, the library and the cinema, filing the cinema under `attribute_EventType`.
  private val onDec5 = LocalDate.of(2026, 12, 5)

  "A Spektrix client that is itself a cinema" should "take every event for a film, less the ticket products it sells beside them" in {
    val tyneside = new SpektrixClient(new FakeHttpFetch("spektrix"), "tynesidecinema", UkRoster("TynesideNewcastle"), onDec5, programme = SpektrixClient.Programme.EveryEventAFilm)
      .fetch().map(cm => cm.movie.title -> cm).toMap
    tyneside.keySet shouldBe Set("Akira [2026]", "Die Hard [2026]", "Festive Afternoon Tea + Elf [2026]", "Hundreds of Beavers", "Met Opera: Samson et Dalila")
    tyneside.keySet should not contain "Name a Seat: Classic"
    val dieHard = tyneside("Die Hard [2026]")
    dieHard.showtimes should have size 3
    dieHard.movie.runtimeMinutes shouldBe Some(132)
    dieHard.director shouldBe Seq("John McTiernan")
    dieHard.movie.countries shouldBe Seq("United States of America")
    dieHard.movie.genres shouldBe Seq("Action")
    dieHard.ageRating shouldBe Some("15")
    dieHard.synopsis.value should startWith ("The definitive alternative Christmas favourite")
    tyneside("Akira [2026]").movie.genres shouldBe Seq("Animation", "Sci-fi", "Action")
    tyneside("Met Opera: Samson et Dalila").ageRating shouldBe None   // "Certificate TBC"
  }

  it should "leave a client that sells other things to its own film filing" in {
    // the same client read as a theatre would list nothing: no attribute names a film
    new SpektrixClient(new FakeHttpFetch("spektrix"), "tynesidecinema", UkRoster("TynesideNewcastle"), onDec5).fetch()
      .map(_.movie.title).toSet should not contain "Die Hard [2026]"
  }

  "Storyhouse's client" should "list the cinema events its EventType and ShowType file, never its touring theatre" in {
    val storyhouse = new SpektrixClient(new FakeHttpFetch("spektrix"), "storyhousechester", UkRoster("StoryhouseChester"), onDec5)
      .fetch().map(cm => cm.movie.title -> cm).toMap
    storyhouse.keySet shouldBe Set("A Talent for Murder", "Andrew Lloyd Webber's Starlight Express", "Arthur Christmas")
    storyhouse("A Talent for Murder").showtimes should have size 5
    storyhouse("A Talent for Murder").ageRating shouldBe Some("15")
    storyhouse("A Talent for Murder").movie.runtimeMinutes shouldBe Some(106)
  }

  // 2026-12-05 captures of two clients that were awaiting a source on retired flicks.co.uk (events and instances of the films kept, three
  // other events beside them, empty attributes and the fields the client never reads dropped).
  private def clientOf(client: String, venue: String) =
    new SpektrixClient(new FakeHttpFetch("spektrix"), client, UkRoster(venue), onDec5).fetch().map(cm => cm.movie.title -> cm).toMap

  "The Connaught Worthing's client" should "list the films its Film flag files, never the theatre's stage shows" in {
    // `worthingtheatres` sells the Connaught, the Pavilion Theatre, the Assembly Hall and a museum; a film's event carries `attribute_FilmFilm: true`.
    val worthing = clientOf("worthingtheatres", "ConnaughtTheatreStudioWorthing")
    worthing should have size 62
    worthing.values.flatMap(_.showtimes) should have size 149
    worthing.keySet should contain allOf ("Die Hard", "Dune: Part Three", "Zulu")
    worthing.keySet should not contain "A Christmas Carol"
    worthing.keySet should not contain "Ticket Refund Protection"
  }

  it should "read a film's director, cast, certificate, runtime, poster and screen" in {
    val dieHard = clientOf("worthingtheatres", "ConnaughtTheatreStudioWorthing")("Die Hard")
    dieHard.director shouldBe Seq("John McTiernan")
    dieHard.cast shouldBe Seq("Bruce Willis", "Alan Rickman", "Bonnie Bedelia")
    dieHard.ageRating shouldBe Some("15")
    dieHard.movie.runtimeMinutes shouldBe Some(152)
    dieHard.posterUrl.value should startWith ("https://system.spektrix.com/worthingtheatres/files/")
    val dune = clientOf("worthingtheatres", "ConnaughtTheatreStudioWorthing")("Dune: Part Three")
    dune.showtimes should have size 22
    dune.showtimes.flatMap(_.room).toSet shouldBe Set("1", "2")
  }

  it should "leave out the booking sheet its descriptions hold in place of a synopsis" in {
    // "15 - 2h32m\r\nWW - No." is the box office's note on certificate, running time and worldwide release
    val worthing = clientOf("worthingtheatres", "ConnaughtTheatreStudioWorthing")
    worthing("Die Hard").synopsis shouldBe None
    worthing.values.flatMap(_.synopsis).filter(s => s.contains("WW") || s.matches("""(?s).*\\dh\\d*m? - .*""")) shouldBe empty
    worthing.values.flatMap(_.synopsis).toSet shouldBe Set("French with English Subtitles", "(Contains interval and sneak peak of Dune Part Three)")
  }

  "Newbury Corn Exchange's client" should "list what carries a film number or is filed as Film, never its theatre, workshops or programmes" in {
    // `attribute_EventType` is Film, Alternative Content (the relays, which carry the film number the box office reports admissions under),
    // Live Event, Workshop or Other.
    val newbury = clientOf("newburycornexchange", "CornExchangeNewburyScreenOne")
    newbury should have size 33
    newbury.values.flatMap(_.showtimes) should have size 70
    newbury.keySet should contain allOf ("Ebenezer (12A)", "RBO: Swan Lake")
    newbury.keySet.filter(_.contains("Carols")) shouldBe empty
    newbury("Ebenezer (12A)").showtimes should have size 8
    newbury("Ebenezer (12A)").ageRating shouldBe Some("12A")
    newbury("Ebenezer (12A)").showtimes.flatMap(_.room).toSet shouldBe Set("1")
  }
}
