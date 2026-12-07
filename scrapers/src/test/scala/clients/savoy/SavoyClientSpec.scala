package clients.savoy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import models.UkRoster
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.SavoyClient

import java.time.{LocalDate, LocalDateTime}

/** Replays a 2026-10-12 capture of
 *  https://www.phoenixcinema.co.uk/PhoenixCinemaLondon.dll/WhatsOn (`WriteSavoy`).
 *
 *  Phoenix East Finchley had never had a single showtime from Flicks, its only source,
 *  though its own Savoy Systems site sells eight months ahead. */
class SavoyClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val Base    = "https://www.phoenixcinema.co.uk/PhoenixCinemaLondon.dll/"
  private val today   = LocalDate.of(2026, 10, 12)
  private def scrape(on: LocalDate) =
    new SavoyClient(new FakeHttpFetch("savoy"), Base, UkRoster("PhoenixCinemaEastFinchley"), on).fetch()
  private val results = scrape(today)
  private val byTitle = results.map(cm => cm.movie.title -> cm).toMap

  "SavoyClient.fetch" should "read the whole programme Flicks never listed off the page's Events literal" in {
    results.size shouldBe 38
    results.flatMap(_.showtimes).size shouldBe 52
    results.map(_.cinema).toSet shouldBe Set(UkRoster("PhoenixCinemaEastFinchley"))
    results.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 6, 5)
  }

  it should "read time, screen, booking link and subtitles off each performance" in {
    val film = byTitle("The Yellow Tie")
    film.showtimes.map(s => (s.dateTime, s.room)) shouldBe Seq(
      LocalDateTime.of(2026, 10, 12, 19, 30) -> Some("Screen 1"),
      LocalDateTime.of(2026, 10, 15, 17, 0)  -> Some("Screen 2"))
    film.showtimes.head.bookingUrl.value shouldBe
      s"${Base}Booking?Booking=TSelectItems.waSelectItemsPrompt.TcsWebMenuItem_0.TcsWebTab_0.TcsPerformance_759865.TcsSection_543"
    // "SU":"Y" — Comédie-Française's one screening is subtitled.
    byTitle("Comédie-Française").showtimes.map(_.format) shouldBe Seq(List("SUB"))
    film.showtimes.map(_.format).distinct shouldBe Seq(Nil)
  }

  it should "carry the film's own record: runtime, year, credits, certificate, poster and page" in {
    val film = byTitle("Pressure")
    film.movie.runtimeMinutes shouldBe Some(101)
    film.movie.releaseYear shouldBe Some(2026)
    film.director shouldBe Seq("Anthony Maras")
    film.cast should contain ("Brendan Fraser")
    film.ageRating shouldBe Some("15")
    film.posterUrl shouldBe Some("https://images.savoysystems.co.uk/PXL/635675.jpg")
    film.filmUrl shouldBe Some(s"${Base}WhatsOn?f=635683")
    film.externalIds shouldBe Map("savoy" -> "635683")
  }

  it should "unescape the HTML entities Savoy leaves in its JSON text" in {
    byTitle.keySet should contain ("Royal Ballet & Opera 2026/27: Carmen")
    byTitle.keySet.filter(_.contains("&amp;")) shouldBe empty
    // A doubled space in the source title is one space on the card.
    byTitle.keySet should contain ("The People's Emergency Briefing")
  }

  it should "keep the screened stage relays a cinema sells — they are what the venue shows" in {
    byTitle.keySet should contain allOf ("Met Opera 2026-27: Macbeth", "National Theatre Live: Golden Boy", "Hadestown: The Musical")
  }

  it should "drop performances before today" in {
    val later = scrape(LocalDate.of(2026, 10, 16))
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 10, 17)
    later.map(_.movie.title) should not contain "The Yellow Tie"
  }

  "SavoyClient.parse" should "refuse a page without the Events literal rather than call it an empty programme" in {
    an[IllegalArgumentException] should be thrownBy
      SavoyClient.parse("<html><body>Maintenance</body></html>", Base, UkRoster("PhoenixCinemaEastFinchley"), today)
  }

  // Replays a 2026-10-12 capture of https://savoycorby.co.uk/SavoyCorby.dll/WhatsOn (`WriteSavoy`): the venue types
  // its credits a field over — "Cast":"USA", "Country":"Bette Midler, …", "Year":"Kenny Ortega" — so the recording
  // of run 38251516862 carried "USA" as the cast of Hocus Pocus and three more films.
  private lazy val corby = new SavoyClient(new FakeHttpFetch("savoy"), "https://savoycorby.co.uk/SavoyCorby.dll/",
    UkRoster("SavoyCinemaCorby"), today).fetch().map(cm => cm.movie.title -> cm).toMap

  "SavoyClient.fetch (Savoy Corby)" should "read each credit by what it holds when the venue types them a field over" in {
    val hocusPocus = corby("Hocus Pocus")
    hocusPocus.cast shouldBe Seq("Bette Midler", "Sarah Jessica Parker", "Kathy Najimy")
    hocusPocus.movie.countries shouldBe Seq("USA")
    hocusPocus.director shouldBe Seq("Kenny Ortega")
    corby("The Polar Express (Pyjama Party)").cast should contain ("Tom Hanks (voice)")
    corby("Bad Moms X-mas (Mums Night Off)").cast shouldBe empty
    corby("Bad Moms X-mas (Mums Night Off)").movie.countries shouldBe Seq("USA")
    corby("Home Alone").cast should contain ("Joe Pesci")
    corby("Home Alone").movie.countries shouldBe empty
  }

  // A 2026-10-13 capture of the same Phoenix East Finchley page (curl, kept beside the replayed one so that one's
  // dated assertions hold): Tenzing's "Cast" is "2026" beside an empty "Year", which run 38326582997's UK recording
  // carried as the film's cast.
  "SavoyClient.parse (Phoenix East Finchley, 2026-10-13)" should "read a bare year typed into a person's field as the film's year" in {
    val page = new String(java.nio.file.Files.readAllBytes(
      java.nio.file.Paths.get("test/resources/fixtures/savoy-captures/phoenixcinema-whatson-2026-10-13.html")), "UTF-8")
    val films   = SavoyClient.parse(page, Base, UkRoster("PhoenixCinemaEastFinchley"), LocalDate.of(2026, 10, 13))
    val tenzing = films.find(_.movie.title == "Tenzing").value
    tenzing.cast shouldBe empty
    tenzing.director shouldBe Seq("Jennifer Peedom")
    tenzing.movie.releaseYear shouldBe Some(2026)
    films.flatMap(f => f.cast ++ f.director).filter(_.matches("""\d{4}""")) shouldBe empty
  }

  // Replays a 2026-11-16 capture of https://theritzcinema.co.uk/TheRitzWorkington.dll/WhatsOn: Cinemini: Home Alone's
  // "Synopsis" opens with an IMDb-style credits line, "Director : Chris Columbus    Writer: John Hughes    Stars: …"
  // (a space before the first colon), which the UK recording of run 43776576498 carried as the synopsis.
  "SavoyClient.fetch (The Ritz Workington)" should "read the synopsis past the credits line heading it" in {
    val ritz = new SavoyClient(new FakeHttpFetch("savoy"), "https://theritzcinema.co.uk/TheRitzWorkington.dll/",
      UkRoster("TheRitzCinemaWorkington"), LocalDate.of(2026, 11, 16)).fetch().map(cm => cm.movie.title -> cm).toMap
    val homeAlone = ritz("Cinemini: Home Alone")
    homeAlone.synopsis.value should startWith ("An eight-year-old troublemaker must protect his house")
    homeAlone.director shouldBe Seq("Chris Columbus")
    ritz.values.flatMap(_.synopsis).filter(_.matches("""(?s)(?i)\s*(director|writers?|stars|cast)\s*:.*""")) shouldBe empty
  }

  "SavoyClient.fetch (Phoenix East Finchley)" should "leave the credits of a venue that keys them right where they are" in {
    val pressure = byTitle("Pressure")
    pressure.director shouldBe Seq("Anthony Maras")
    byTitle("The Social Reckoning").movie.countries shouldBe Seq("USA")
    byTitle("The Social Reckoning").cast should contain ("Jeremy Allen White")
  }
}

/** Replays 2026-10-12 captures of three booking-only Savoy hosts' root pages
 *  (`WriteSavoy`): Ilkley Cinema's `book.ilkleycinema.co.uk/IlkleyCinema.dll/`, the
 *  Phoenix Leicester's `tickets.phoenix.org.uk/PhoenixCinemaLeicester.dll/` and Wetherby
 *  Film Theatre's `book.wetherbycinema.com/WetherbyFilmTheatre.dll/`.
 *
 *  Ilkley and Wetherby had no showtime from Flicks at all; their `WhatsOn` is an empty
 *  shell, the programme lives on the box office's root page. */
class SavoyBoxOfficeSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today = LocalDate.of(2026, 10, 12)
  private def scrape(dllBase: String, cinema: models.Cinema, on: LocalDate = today) =
    new SavoyClient(new FakeHttpFetch("savoy"), dllBase, cinema, on, SavoyClient.BoxOffice).fetch()

  private val IlkleyBase = "https://book.ilkleycinema.co.uk/IlkleyCinema.dll/"
  private val ilkley     = scrape(IlkleyBase, UkRoster("IlkleyCinema"))
  private val ilkleyBy   = ilkley.map(cm => cm.movie.title -> cm).toMap

  "SavoyClient on a booking-only host" should "read Ilkley's whole programme off the box office's root page" in {
    ilkley.size shouldBe 39
    ilkley.flatMap(_.showtimes).size shouldBe 166
    ilkley.map(_.cinema).toSet shouldBe Set(UkRoster("IlkleyCinema"))
    ilkley.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 5, 30)
  }

  it should "put each dated row's times under the film heading above it, with its booking link" in {
    val film = ilkleyBy("Sense and Sensibility")
    film.showtimes.take(3).map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 10, 12, 16, 0), LocalDateTime.of(2026, 10, 12, 16, 50), LocalDateTime.of(2026, 10, 12, 20, 0))
    film.showtimes.head.bookingUrl.value shouldBe
      s"${IlkleyBase}TSelectItems.waSelectItemsPrompt.TcsWebMenuItem_1030.TcsWebTab_1031.TcsPerformance_12626215.TcsSection_523880"
    film.filmUrl.value shouldBe s"${IlkleyBase}TSelectItems.waSelectItemsPrompt.TcsWebMenuItem_1030.TcsWebTab_1031.TcsProgramme_12591345"
    film.externalIds shouldBe Map("savoy" -> "12591345")
    // Ilkley's synopsis placeholder is "tbc": no synopsis rather than that word.
    film.synopsis shouldBe None
  }

  it should "read a film's image as its poster, and a blank image as no poster rather than the page itself" in {
    ilkleyBy("Pressure").posterUrl.value shouldBe "https://images.savoysystems.co.uk/ICI/12545316.jpeg"
    // `<img src="" alt="Sense and Sensibility"/>`: jsoup's abs:src made that the box office's own URL.
    ilkleyBy("Sense and Sensibility").posterUrl shouldBe None
    ilkley.flatMap(_.posterUrl).filter(_.startsWith(IlkleyBase)) shouldBe empty
  }

  // A 2026-11-11 capture of https://silverscreenfolkestone.savoysystems.co.uk/SilverScreenFolkestone.dll/
  it should "not read the certificate badge beside a film's title as its poster" in {
    val folkestone = scrape("https://silverscreenfolkestone.savoysystems.co.uk/SilverScreenFolkestone.dll/",
      UkRoster("SilverScreenFolkestone"), LocalDate.of(2026, 11, 11))
    folkestone.map(_.movie.title) should contain ("Ken Russell's The Devils")
    folkestone.flatMap(_.posterUrl) shouldBe empty
  }

  it should "drop performances before today" in {
    val later = scrape(IlkleyBase, UkRoster("IlkleyCinema"), LocalDate.of(2026, 10, 14))
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 10, 14)
  }

  it should "read a time printed before the booking button, the certificate and the subtitled note" in {
    val leicester = scrape("https://tickets.phoenix.org.uk/PhoenixCinemaLeicester.dll/", UkRoster("PhoenixCinemaAndArtCentreLeicester"))
    leicester.flatMap(_.showtimes) should have size 175
    val pressure = leicester.find(_.movie.title == "Pressure").value
    pressure.showtimes.take(2).map(s => (s.dateTime, s.format)) shouldBe Seq(
      LocalDateTime.of(2026, 10, 12, 15, 30) -> Nil,
      LocalDateTime.of(2026, 10, 15, 15, 30) -> List("SUB"))
    pressure.ageRating shouldBe Some("12A")
    pressure.posterUrl shouldBe Some("https://images.savoysystems.co.uk/PHL/13765630.jpg")
  }

  it should "take the film from the block's title heading where the template links none" in {
    val wetherby = scrape("https://book.wetherbycinema.com/WetherbyFilmTheatre.dll/", UkRoster("WetherbyFilmTheatre"))
    wetherby.flatMap(_.showtimes) should have size 149
    val film = wetherby.find(_.movie.title == "Sense and Sensibility").value
    film.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 10, 12, 16, 0)
    film.posterUrl shouldBe Some("https://images.savoysystems.co.uk/WFT/3801100.jpeg")
    film.synopsis.value should startWith ("An irresistible new take on Jane Austen")
    wetherby.map(_.movie.title) should contain ("National Theatre Live: The Misanthrope")
    wetherby.map(_.movie.title).filter(_.endsWith("/")) shouldBe empty
  }

  // Replays a 2026-10-13 capture of Theatr Gwaun's box office (`WriteSavoy --record "Theatr Gwaun Fishguard"`): each
  // synopsis opens on a credit line, "Director: James Dawson/UK/2026/88’ Two farmers…", which the recording of run
  // 38326582997 carried as the synopsis.
  it should "read the credit line heading a synopsis into the film's own record" in {
    val gwaun = scrape("https://theatrgwaun.savoysystems.co.uk/TheatrGwaun.dll/", UkRoster("TheatrGwaunFishguard"), LocalDate.of(2026, 10, 13))
    val pressure = gwaun.find(_.movie.title == "Pressure").value
    pressure.director shouldBe Seq("Anthony Maras")
    pressure.movie.releaseYear shouldBe Some(2026)
    pressure.movie.runtimeMinutes shouldBe Some(100)
    pressure.movie.countries should contain ("UK")
    pressure.synopsis.value should startWith ("In the tense 72 hours before D-Day")
    gwaun.flatMap(_.synopsis).filter(_.startsWith("Director:")) shouldBe empty
  }

  "SavoyClient.BoxOffice" should "refuse a page that is no Savoy performance list rather than call it an empty programme" in {
    an[IllegalArgumentException] should be thrownBy
      SavoyClient.BoxOffice.parse("<html><body>Maintenance</body></html>", IlkleyBase, UkRoster("IlkleyCinema"), today)
  }

  // 2026-12-03 captures of two booking-only Savoy hosts' root pages (`palacecinemafelixstowe.savoysystems.co.uk`,
  // `palacecinemabroadstairs.savoysystems.co.uk`): their `WhatsOn` page is an empty shell, the box office's root lists every film.
  private def boxOffice(base: String, venue: String) =
    new SavoyClient(new FakeHttpFetch("savoy"), base, UkRoster(venue), LocalDate.of(2026, 12, 3), SavoyClient.BoxOffice).fetch()

  "The booking-only Savoy hosts" should "read each film's dated rows off the box office's root page, to the last day it sells" in {
    val felixstowe = boxOffice("https://palacecinemafelixstowe.savoysystems.co.uk/PalaceCinemaFelixstowe.dll/", "PalaceCinemaFelixstowe")
    felixstowe should have size 18
    felixstowe.flatMap(_.showtimes) should have size 118
    felixstowe.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max should be > LocalDate.of(2027, 5, 1)
    val kent = boxOffice("https://palacecinemabroadstairs.savoysystems.co.uk/PalaceCinemaBroadstairs.dll/", "PalaceCinemaKent")
    kent should have size 10
    kent.flatMap(_.showtimes) should have size 40
    all(kent.flatMap(_.showtimes).map(_.bookingUrl.value)) should include("TcsPerformance_")
  }

  // 2026-12-03 captures of the Corn Exchange Wallingford's (`cornexchangewallingford.savoysystems.co.uk`) and the Palace Malton's (`book.palacemalton.info`) box offices:
  // booking-only hosts again, the root page lists every film.
  it should "read the Wallingford and Malton box offices' root pages to the last day each sells" in {
    val wallingford = boxOffice("https://cornexchangewallingford.savoysystems.co.uk/CornExchangeWallingford.dll/", "CornExchangeCinemaWallingford")
    wallingford should have size 21
    wallingford.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max should be > LocalDate.of(2027, 5, 1)
    val malton = boxOffice("https://book.palacemalton.info/PalaceMalton.dll/", "PalaceCinemaMalton")
    malton should have size 13
    all(malton.flatMap(_.showtimes).map(_.bookingUrl.value)) should include("TcsPerformance_")
  }

  // A trimmed 2026-12-04 capture of Forum Hexham's WhatsOn (four of its 47 events, the Events literal only): the
  // venue fills in each film's `Genre`, which the other captured venues leave empty.
  it should "read the genres a venue fills in, whichever way it separates them" in {
    val hexham = new SavoyClient(new FakeHttpFetch("savoy"), "https://forumhexham.com/ForumHexham.dll/", UkRoster("ForumCinemaHexham"),
      LocalDate.of(2026, 12, 4)).fetch().map(cm => cm.movie.title -> cm.movie.genres).toMap
    hexham("Spider-Man: 'BRAND NEW' Brand New Day") shouldBe Seq("Action", "Adventure")
    hexham("Arthur Christmas (15th Anniversary)") shouldBe Seq("Animation", "Comedy")
    hexham("A Talent for Murder") shouldBe Seq("Thriller")
  }
}
