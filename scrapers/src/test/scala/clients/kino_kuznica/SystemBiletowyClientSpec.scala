package clients.kino_kuznica

import clients.tools.ListedFilms.*
import org.scalatest.OptionValues
import org.scalatest.matchers.should.Matchers
import org.scalatest.prop.TableDrivenPropertyChecks
import clients.tools.FakeHttpFetch
import models._
import org.scalatest.flatspec.AnyFlatSpec
import play.api.libs.json.JsString
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.{EventCategory, Institution, SystemBiletowyClient, VisualSoftPortal}

import java.time.LocalDateTime
import scala.collection.concurrent.TrieMap
import services.movies.SingleCountryNormalizer.titleNormalizer

/** Replays every VisualSoft instance's `service.php/repertoire/list.json` feed,
 *  captured live 2026-09-26 into `fixtures/visualsoft/`, through the one generic
 *  client.
 *
 *  The client used to scrape each instance's `index.php` in one of four HTML
 *  skins, which drifted independently (Bochnia's titles moved from `h3` to `h2`
 *  on ~2026-09-21 and the venue read empty for five days). Against these
 *  fixtures the HTML client fails outright: it asks for `index.php`, which is
 *  not recorded here. */
class SystemBiletowyClientSpec extends AnyFlatSpec with Matchers with OptionValues with TableDrivenPropertyChecks {

  private val http = new FakeHttpFetch("visualsoft")

  private def client(base: String, cinema: Cinema, filmGroups: Set[EventCategory] = Set.empty,
                     institution: Option[Institution]) =
    new SystemBiletowyClient(http, VisualSoftPortal(base), cinema, titles = titleNormalizer, filmGroups = filmGroups,
      institution = institution)

  // Every case only reads what a fetch returns, so each instance's recorded feed is
  // replayed once per suite rather than once per case.
  private val fetched = TrieMap.empty[(String, Cinema, Set[EventCategory], Option[Institution]), Seq[CinemaMovie]]

  private def moviesOf(base: String, cinema: Cinema, filmGroups: Set[EventCategory] = Set.empty,
                       institution: Option[Institution] = None): Seq[CinemaMovie] =
    fetched.getOrElseUpdate((base, cinema, filmGroups, institution), client(base, cinema, filmGroups, institution).fetch())

  // (instance, cinema, title fragment, screening, exact booking link)
  private val venues = Table(
    ("base", "cinema", "title", "when", "booking"),
    ("https://kgl.systembiletowy.pl", KinoKawiarnia, "zapomniana wyspa", LocalDateTime.of(2026, 10, 8, 16, 30),
      "https://kgl.systembiletowy.pl/kup-bilet/zapomniana-wyspa-2026-10-08-16-30"),
    ("https://shd.systembiletowy.pl", KinoKuznica, "lalka", LocalDateTime.of(2026, 10, 2, 19, 0),
      "https://shd.systembiletowy.pl/kup-bilet/lalka-premiera-2026-10-02-16-00-1"),
    ("https://bilety.pckul.pl", KinoPckulKino, "marsupilami", LocalDateTime.of(2026, 10, 10, 14, 0),
      "https://bilety.pckul.pl/kup-bilet/marsupilami-2026-10-09-14-00-2"),
    ("https://bilety.mok.zory.pl", KinoNaStarowce, "misja zeus", LocalDateTime.of(2026, 10, 1, 14, 0),
      "https://bilety.mok.zory.pl/kup-bilet/100-dni-misja-zeus-2026-10-01-14-00"),
    ("https://kck.systembiletowy.pl", KinoCentrum3D, "lalka", LocalDateTime.of(2026, 10, 3, 15, 45),
      "https://kck.systembiletowy.pl/kup-bilet/lalka-2026-10-03-15-45"),
    ("https://bilety.kino.bochnia.pl", KinoRegis, "dzień dziecka", LocalDateTime.of(2026, 10, 3, 17, 30),
      "https://bilety.kino.bochnia.pl/kup-bilet/dzien-dziecka-ksiedza-jana-kaczkowskiego-2026-10-03-17-30"),
    ("https://ckp.systembiletowy.pl", KinoKalejdoskop, "zapomniana wyspa", LocalDateTime.of(2026, 10, 3, 12, 0),
      "https://ckp.systembiletowy.pl/kup-bilet/zapomniana-wyspa-2026-10-03-12-00"),
    ("https://sta.systembiletowy.pl", KinoKadrStaszow, "lalka", LocalDateTime.of(2026, 10, 2, 20, 20),
      "https://sta.systembiletowy.pl/kup-bilet/lalka-2026-10-02-20-20"),
    ("https://bdk.systembiletowy.pl", KinoBieszczadzkiDK, "obcy", LocalDateTime.of(2026, 10, 9, 18, 0),
      "https://bdk.systembiletowy.pl/kup-bilet/obcy-2d-napisy-pl-2026-10-09-18-00"),
    ("https://kht.systembiletowy.pl", Kino1410, "vivaldi i ja", LocalDateTime.of(2026, 10, 10, 19, 0),
      "https://kht.systembiletowy.pl/kup-bilet/vivaldi-i-ja-2026-10-10-19-00"),
    ("https://oks.systembiletowy.pl", KinoCKiBNowaSarzyna, "lalka", LocalDateTime.of(2026, 10, 16, 18, 30),
      "https://oks.systembiletowy.pl/kup-bilet/lalka-2026-10-16-15-30-1"),
    // The two instances without the advanced template: the plain feed, with the
    // booking link built from the screening id.
    ("https://kfb.systembiletowy.pl", KinoFarys, "misja zeus", LocalDateTime.of(2026, 9, 27, 17, 0),
      "https://kfb.systembiletowy.pl/index.php/repertoire.html?id=7599"),
    ("https://udk.systembiletowy.pl", KinoOrzelUstrzyki, "podręcznik dla suprbohaterów", LocalDateTime.of(2026, 10, 2, 17, 0),
      "https://udk.systembiletowy.pl/index.php/repertoire.html?id=1128"),
  )

  forAll(venues) { (base, cinema, title, when, booking) =>
    it should s"read a real screening off the feed — ${cinema.displayName}" in {
      val movies = moviesOf(base, cinema)
      movies.map(_.cinema).toSet shouldBe Set(cinema)
      // Every row carrying the title: a programme suffix ("… Tani Poniedziałek")
      // keeps a film's screening on a row of its own.
      val showtimes = movies.filter(_.movie.title.toLowerCase(java.util.Locale.ROOT).contains(title)).flatMap(_.showtimes)
      showtimes.find(_.dateTime == when).value.bookingUrl.value shouldBe booking
    }
  }

  "SystemBiletowyClient" should "merge a film's dubbed and subtitled screenings into one row carrying each format" in {
    // "OBCY (2D, NAPISY PL)" and its dubbed twin fold onto one "Obcy".
    val obcy = moviesOf("https://bdk.systembiletowy.pl", KinoBieszczadzkiDK)
      .filter(_.movie.title.toLowerCase(java.util.Locale.ROOT).startsWith("obcy"))
    obcy.map(_.movie.title) shouldBe Seq("Obcy")
    obcy.head.showtimes.map(_.format).toSet should contain(List("2D", "NAP"))
  }

  it should "peel Kino Orzeł's '-Film 2D dubbing' boilerplate into the format" in {
    val film = moviesOf("https://udk.systembiletowy.pl", KinoOrzelUstrzyki)
      .find(_.movie.title.toLowerCase(java.util.Locale.ROOT).startsWith("podręcznik")).value
    film.movie.title shouldBe "Podręcznik dla suprbohaterów"
    film.showtimes.head.format should contain allOf ("2D", "DUB")
  }

  it should "carry the poster the advanced feed names" in {
    moviesOf("https://bilety.kino.bochnia.pl", KinoRegis).flatMap(_.posterUrl).head should
      startWith("https://bilety.kino.bochnia.pl/uploads/")
  }

  // ── Scopes: instances selling more than one venue's events ─────────────────

  it should "keep only BCKino's film events, peeling their 'BCKino – ' prefix" in {
    val movies = moviesOf("https://bck.systembiletowy.pl", KinoBCKBytom, filmGroups = Set(EventCategory("BCKino")))
    movies.map(_.movie.title) should contain("Koniec imprezy")
    all(movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT))) should not include "bckino"
    // The instance's 47 other events — "BECEK CZYTA" readings, workshops — stay out.
    movies.flatMap(_.showtimes).size shouldBe 6
  }

  it should "keep only Kino Frajda's Imprezy SDK events, dropping Chorzów's own" in {
    val movies = moviesOf("https://bilety.chck.pl", KinoFrajda, filmGroups = Set(EventCategory("Imprezy SDK")))
    movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)).exists(_.contains("zagadka klary muu")) shouldBe true
    // "KOSZMAREK" screens at both: 10-20 as "Imprezy ChCK", 10-24 as "Imprezy SDK".
    val koszmarek = movies.titledLike("koszmarek").showtimes.map(_.dateTime)
    koszmarek should contain(LocalDateTime.of(2026, 10, 24, 15, 0))
    koszmarek should not contain LocalDateTime.of(2026, 10, 20, 17, 0)
  }

  it should "scope Oświęcim's instance to Nasze Kino, dropping the culture centre's concerts and plays" in {
    val movies = moviesOf("https://ock.systembiletowy.pl", KinoNaszeKino, institution = Some(Institution("Nasze Kino")))
    movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)).exists(_.contains("mistyczka")) shouldBe true
    // A comedy play and a concert sold by the centre on the same instance; the
    // old HTML scrape let "Ale kino, czyli muzyka filmowa…" through as a film.
    movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)).exists(_.contains("dobrze się kłamie")) shouldBe false
    movies.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)).exists(_.contains("ale kino, czyli muzyka filmowa")) shouldBe false
  }

  it should "split the one Mikro instance between its two screens" in {
    val mikro     = moviesOf("https://bilety.kinomikro.pl", KinoMikro, institution = Some(Institution("Kino Mikro")))
    val bronowice = moviesOf("https://bilety.kinomikro.pl", MikroBronowice, institution = Some(Institution("Mikro Bronowice")))
    mikro.map(_.cinema).toSet shouldBe Set(KinoMikro)
    bronowice.map(_.cinema).toSet shouldBe Set(MikroBronowice)
    mikro.find(_.movie.title == "Orlando").value.showtimes.map(_.dateTime) should
      contain(LocalDateTime.of(2026, 9, 28, 16, 45))
    // "Marsupilami- dubbing" is Bronowice-only, folded onto its film with DUB.
    val marsupilami = bronowice.find(_.movie.title == "Marsupilami").value
    all(marsupilami.showtimes.map(_.format)) should contain("DUB")
    mikro.map(_.movie.title) should not contain "Marsupilami"
  }

  it should "give the two Mikro screens distinct source keys" in {
    val mikro     = client("https://bilety.kinomikro.pl", KinoMikro, institution = Some(Institution("Kino Mikro")))
    val bronowice = client("https://bilety.kinomikro.pl", MikroBronowice, institution = Some(Institution("Mikro Bronowice")))
    mikro.sourceKey should not be bronowice.sourceKey
  }

  it should "keep a screening's wall-clock time across the CEST→CET switch" in {
    // "2026-10-29T21:00:00+01:00" on the Mikro feed.
    moviesOf("https://bilety.kinomikro.pl", KinoMikro, institution = Some(Institution("Kino Mikro")))
      .flatMap(_.showtimes).map(_.dateTime) should contain(LocalDateTime.of(2026, 10, 29, 21, 0))
  }

  it should "parse the director out of the event description, stopping at the next label" in {
    val mikro = moviesOf("https://bilety.kinomikro.pl", KinoMikro, institution = Some(Institution("Kino Mikro")))
    // `Reżyseria: François Ozon  Występują: Benjamin Voisin, …`
    mikro.find(_.movie.title == "Obcy").value.director shouldBe Seq("François Ozon")
    // `Reżyseria: Louis Malle  Muzyka: Miles Davis  Scenariusz: …`
    mikro.find(_.movie.title == "Windą na szafot").value.director shouldBe Seq("Louis Malle")
    // `Reżyseria: Sam Raimi | Produkcja: USA, 1987 | …`
    mikro.find(_.movie.title == "Martwe zło 2").value.director shouldBe Seq("Sam Raimi")
  }

  // Director layouts not showing in the recorded weeks, through the public parser.
  private def directorOf(description: String): Seq[String] = {
    val json =
      s"""{"repertoires":{"1":{"id":1,"title":"Probe","date":"2026-10-15T18:00:00+02:00",
         |"event":{"description":${JsString(description)}}}}}""".stripMargin
    SystemBiletowyClient.parse(json, KinoMikro, VisualSoftPortal("https://x.example"), titleNormalizer).head.director
  }

  // An instance's error answer is `{"error":"<message>","code":<n>}` (this one recorded off
  // kfb.systembiletowy.pl, 2026-09). BCKino Bytom's and Mikro Bronowice's feeds answered that
  // shape for a scrape on 2026-11-07 and 11-11, and parse read it as a missing `repertoires`
  // (`JsResultException`), losing the instance's own message.
  "SystemBiletowyClient.parse" should "read an error answer as the feed failing, with the instance's message" in {
    val errorAnswer = http.get(SystemBiletowyClient.advancedFeedUrl(VisualSoftPortal("https://kfb.systembiletowy.pl")))
    val failure = intercept[tools.UnexpectedBodyException](
      SystemBiletowyClient.parse(errorAnswer, KinoFarys, VisualSoftPortal("https://kfb.systembiletowy.pl"), titleNormalizer))
    failure.why shouldBe "the feed answered an error (code 200): The template \"listAdvancedSuccess.json.php\" does not exist or is unreadable in \"\"."
  }

  it should "read a no-colon director terminated by the next label" in {
    directorOf("<div>Reżyseria George Sluizer</div><div>Obsada Bernard-Pierre Donnadieu</div>") shouldBe
      Seq("George Sluizer")
  }

  it should "split co-directors and return no director when the Reżyseria marker is absent" in {
    directorOf("<div>Reżyseria: Joel Coen, Ethan Coen</div><div>Gatunek dramat</div>") shouldBe
      Seq("Joel Coen", "Ethan Coen")
    directorOf("<div>Gatunek: dramat</div>") shouldBe empty
  }

  // Kino Mikro's credits (recorded corpus, 2026-10-04): the cast is labelled "aktorzy:", and with no label to stop
  // at the director took the cast, the country, the year and the runtime ("Maria Dębska Polska 2026", "162'").
  it should "stop the director at Kino Mikro's 'aktorzy:' cast label" in {
    directorOf("<div>reżyseria: Maciej Kawalski</div><div>aktorzy: Marcin Dorociński, Kamila Urzędowska</div>" +
      "<div>Polska 2026, 162'</div>") shouldBe Seq("Maciej Kawalski")
  }

  // Casing is repaired only where the source shouts: a mixed-case title is the
  // venue's own spelling and stays as given.
  it should "down-case a shouted title but keep a mixed-case one as given" in {
    moviesOf("https://bilety.kino.bochnia.pl", KinoRegis).map(_.movie.title) should contain("Marsupilami")
    moviesOf("https://bilety.kinomikro.pl", KinoMikro, institution = Some(Institution("Kino Mikro"))).map(_.movie.title) should
      contain("Birthday Party")
    // A short initialism doesn't make a title shout: "DKF Pełna Sala: Diabły"
    // keeps its casing (a blanket re-case gave "Dkf pełna sala: diabły").
    moviesOf("https://bilety.kinomikro.pl", KinoMikro, institution = Some(Institution("Kino Mikro")))
      .map(_.movie.title).exists(_.contains("Dkf")) shouldBe false
  }

  // The advanced feed's `event` carries the film's identity as its own fields —
  // `director`, `oryginal_title`, `year`, `country`, `duration` — which TMDB
  // resolution needs once a venue leaves Filmweb. Captured live 2026-09-27.
  private val switched = new FakeHttpFetch("filmweb-only-switch")
  private val switchedFetched = TrieMap.empty[(String, Cinema), Seq[CinemaMovie]]
  private def film(base: String, cinema: Cinema, titleFragment: String) =
    switchedFetched.getOrElseUpdate((base, cinema),
      new SystemBiletowyClient(switched, VisualSoftPortal(base), cinema, titles = titleNormalizer).fetch()).titledLike(titleFragment)

  it should "carry the feed's director, original title, year, country and runtime onto the film" in {
    val auta = film("https://bilety.kino.myslenice.pl", KinoMuzaMyslenice, "auta")
    auta.director shouldBe Seq("John Lasseter")
    auta.movie.originalTitle shouldBe Some("Cars")
    auta.movie.releaseYear shouldBe Some(2006)
    auta.movie.countries shouldBe Seq("USA")
    auta.movie.runtimeMinutes shouldBe Some(122)
  }

  // The advanced feed's event also states the film's genres (`movieType`), its description and the hall (`location.name`).
  it should "carry the feed's genres, description and hall onto the film" in {
    val marsupilami = moviesOf("https://bilety.kino.bochnia.pl", KinoRegis).find(_.movie.title == "Marsupilami").value
    marsupilami.movie.genres shouldBe Seq("Przygodowy", "Familijny", "Komedia")
    marsupilami.synopsis.value should startWith("Komedia dla całej rodziny")
    marsupilami.showtimes.flatMap(_.room).distinct should contain("Duża Sala")
  }

  it should "split a multi-country field, trim padded values and treat a zero runtime as unknown" in {
    val marsupilami = film("https://grl.systembiletowy.pl", KinoWilga, "marsupilami")
    marsupilami.movie.countries shouldBe Seq("Belgia", "Francja")
    marsupilami.movie.releaseYear shouldBe Some(2025)
    marsupilami.movie.runtimeMinutes shouldBe None
    val bogaci = film("https://bilety.ckis.miechow.eu", KinoGryf, "bogaci i martwi")
    bogaci.movie.countries shouldBe Seq("Grecja", "USA", "Wielka Brytania")
    bogaci.movie.originalTitle shouldBe Some("Sacrifice")
  }

  it should "not echo an original title that only repeats the listing's own" in {
    film("https://bilety.kino.myslenice.pl", KinoMuzaMyslenice, "odzyskany").movie.originalTitle shouldBe None
    film("https://grl.systembiletowy.pl", KinoWilga, "marsupilami").movie.originalTitle shouldBe None
  }
}
