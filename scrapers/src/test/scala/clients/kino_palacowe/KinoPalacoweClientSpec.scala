package clients.kino_palacowe

import tools.RoutingHttpFetch
import clients.tools.FakeHttpFetch
import models.{KinoPalacowe, Showtime}
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.FilmDetail
import services.cinemas.pl.KinoPalacoweClient

import java.time.LocalDateTime
import services.movies.SingleCountryNormalizer.titleNormalizer

class KinoPalacoweClientSpec extends AnyFlatSpec with Matchers {

  private val client  = new KinoPalacoweClient(new FakeHttpFetch("kino-palacowe"), titles = titleNormalizer)
  private val results = client.fetch()
  private val byTitle = results.map(cm => cm.movie.title -> cm).toMap

  private def detailFor(title: String): FilmDetail =
    client.fetchFilmDetail(byTitle(title).filmUrl.getOrElse(fail(s"no filmUrl for $title")))
      .getOrElse(fail(s"no detail for $title"))

  // ── Totals ────────────────────────────────────────────────────────────────

  "KinoPalacoweClient.fetch" should "return exactly 5 movies from fixture" in {
    results.size shouldBe 5
  }

  it should "return 6 showtimes in total" in {
    results.flatMap(_.showtimes).size shouldBe 6
  }

  it should "assign KinoPalacowe cinema to all entries" in {
    results.map(_.cinema).toSet shouldBe Set(KinoPalacowe)
  }

  // ── Complete title set ────────────────────────────────────────────────────

  it should "return exactly the expected set of movie titles" in {
    results.map(_.movie.title).toSet shouldBe Set(
      "Poranek dla dzieci: Chłopiec na krańcach świata",
      "Giulietta i duchy",
      "Głos z księżyca",
      "Osiem i pół",
      "Słodkie życie",
    )
  }

  it should "keep what the venue bills after its title's pipe as the raw title" in {
    // the cycle after the pipe here; for an "Akademia Polskiego Filmu: Gatunki międzywojnia: Melodramat | Znachor" the FILM
    results.find(_.movie.title == "Słodkie życie").flatMap(_.movie.rawTitle) shouldBe Some("Słodkie życie | Federico Fellini: ciao a tutti!")
  }

  // ── Runtime (all movies) ──────────────────────────────────────────────────

  it should "return correct runtime for every movie" in {
    val runtimes = results.map(m => m.movie.title -> detailFor(m.movie.title).runtimeMinutes).toMap
    runtimes("Poranek dla dzieci: Chłopiec na krańcach świata") shouldBe Some(88)
    runtimes("Giulietta i duchy")           shouldBe Some(139)
    runtimes("Głos z księżyca")             shouldBe Some(121)
    runtimes("Osiem i pół")                 shouldBe Some(138)
    runtimes("Słodkie życie")               shouldBe Some(176)
  }

  // The bare fetch() must already carry a runtime so a deferred-detail cinema's
  // listing isn't runtime-less: take the JSON `duration` when present, else parse
  // the `lead` prose ("Czas trwania: …") — accessibility screenings omit duration.
  it should "carry runtime on the bare fetch(), from JSON duration or the lead prose" in {
    val json =
      """{"next":false,"results":[{"subsections":[{"entries":[
        |  {"url":"/filmy/1-z-czasem","ticket_type":2,"title":"Z czasem",
        |   "start_date":"2026-06-16","start_time":"18:00","duration":120,"lead":"Krótki opis."},
        |  {"url":"/filmy/2-bez-duration","ticket_type":2,"title":"Bez duration",
        |   "start_date":"2026-06-16","start_time":"11:00",
        |   "lead":"Film. Czas trwania: 1 godzina i 56 minut. Kraj produkcji: Polska."}
        |]}]}]}""".stripMargin
    val movies = new KinoPalacoweClient(new RoutingHttpFetch(Map("calendar" -> json)), titles = titleNormalizer).fetch()
    movies.size                               shouldBe 2
    movies.flatMap(_.movie.runtimeMinutes).toSet shouldBe Set(120, 116)  // 120 from `duration`; 116 = 1h56 from prose
  }

  // ── Director / country / year (parsed from "reż. … COUNTRY YEAR, NN'" meta line) ──

  it should "extract director from each film page's meta line" in {
    val directors = results.map(m => m.movie.title -> detailFor(m.movie.title).director).toMap
    // Multiple co-directors before the country are captured together.
    directors("Poranek dla dzieci: Chłopiec na krańcach świata") shouldBe Seq("Grzegorz Wacławek", "Marta Szymańska")
    directors("Giulietta i duchy")           shouldBe Seq("Federico Fellini")
    directors("Głos z księżyca")             shouldBe Seq("Federico Fellini")
    directors("Osiem i pół")                 shouldBe Seq("Federico Fellini")
    directors("Słodkie życie")               shouldBe Seq("Federico Fellini")
  }

  it should "extract countries (one or many) from each film page" in {
    val countries = results.map(m => m.movie.title -> detailFor(m.movie.title).countries).toMap
    countries("Poranek dla dzieci: Chłopiec na krańcach świata") shouldBe Seq("Polska")
    countries("Giulietta i duchy")           shouldBe Seq("Włochy", "Francja")
    countries("Głos z księżyca")             shouldBe Seq("Włochy")
    countries("Osiem i pół")                 shouldBe Seq("Włochy", "Francja")
    countries("Słodkie życie")               shouldBe Seq("Włochy", "Francja")
  }

  it should "extract release year from each film page" in {
    val years = results.map(m => m.movie.title -> detailFor(m.movie.title).releaseYear).toMap
    years("Poranek dla dzieci: Chłopiec na krańcach świata") shouldBe Some(2025)
    years("Giulietta i duchy")           shouldBe Some(1965)
    years("Głos z księżyca")             shouldBe Some(1990)
    years("Osiem i pół")                 shouldBe Some(1963)
    years("Słodkie życie")               shouldBe Some(1960)
  }

  // ── Poster URLs ───────────────────────────────────────────────────────────

  it should "return correct poster URL for every movie" in {
    val posters = results.map(m => m.movie.title -> m.posterUrl).toMap
    posters("Poranek dla dzieci: Chłopiec na krańcach świata") shouldBe Some("https://kinopalacowe.pl/media/gallery/lg/Chopiec_na_krancach_swiata_PLAKAT_teaser.jpg")
    posters("Giulietta i duchy")           shouldBe Some("https://kinopalacowe.pl/media/gallery/lg/Giulietta_degli_2.jpg")
    posters("Głos z księżyca")             shouldBe Some("https://kinopalacowe.pl/media/gallery/lg/La_voce_della_lunba_3.jpg")
    posters("Osiem i pół")                 shouldBe Some("https://kinopalacowe.pl/media/gallery/lg/still2_zqnlD61.jpg")
    posters("Słodkie życie")               shouldBe Some("https://kinopalacowe.pl/media/gallery/lg/still_4_PbgzW23.jpg")
  }

  // ── Film URLs ─────────────────────────────────────────────────────────────

  it should "return correct film URL for every movie" in {
    val filmUrls = results.map(m => m.movie.title -> m.filmUrl).toMap
    filmUrls("Poranek dla dzieci: Chłopiec na krańcach świata") shouldBe Some("http://kinopalacowe.pl/filmy/14435-poranek-dla-dzieci-chopiec-na-krancach-swiata/")
    filmUrls("Giulietta i duchy")           shouldBe Some("http://kinopalacowe.pl/filmy/14403-giulietta-i-duchy-federico-fellini-ciao-a-tutti/")
    filmUrls("Głos z księżyca")             shouldBe Some("http://kinopalacowe.pl/filmy/14404-gos-z-ksiezyca-federico-fellini-ciao-a-tutti/")
    filmUrls("Osiem i pół")                 shouldBe Some("http://kinopalacowe.pl/filmy/14402-osiem-i-po-federico-fellini-ciao-a-tutti/")
    filmUrls("Słodkie życie")               shouldBe Some("http://kinopalacowe.pl/filmy/14401-sodkie-zycie-federico-fellini-ciao-a-tutti/")
  }

  // ── Synopses ──────────────────────────────────────────────────────────────

  // The listing JSON's `lead` is a teaser the site always cuts at ~120 characters with "..." (every lead in every
  // captured calendar page): matching-only, like MSI's cut Description, never the synopsis shown.
  it should "keep the listing's cut lead as a matching-only excerpt, never as the synopsis" in {
    results.foreach { cm =>
      withClue(s"${cm.movie.title}: ") {
        cm.synopsis shouldBe None
        cm.synopsisExcerpt should not be empty
      }
    }
    byTitle("Poranek dla dzieci: Chłopiec na krańcach świata").synopsisExcerpt shouldBe Some(
      "Czy odważyłbyś się wyruszyć tam, gdzie kończy się świat, by uratować kogoś bliskiego? Omul rozumie mowę zwierząt, ale"
    )
  }

  it should "read a non-empty synopsis from every movie's film page" in {
    results.foreach { cm =>
      withClue(s"${cm.movie.title}: ")(detailFor(cm.movie.title).synopsis should not be empty)
    }
  }

  it should "read the whole synopsis from the film page, up to its credits line" in {
    detailFor("Poranek dla dzieci: Chłopiec na krańcach świata").synopsis shouldBe Some(
      "Czy odważyłbyś się wyruszyć tam, gdzie kończy się świat, by uratować kogoś bliskiego? Omul rozumie mowę zwierząt, " +
        "ale nie potrafi dogadać się z własnym bratem. Los zmusi ich jednak do współpracy, gdy mityczna istota odbierze duszę " +
        "ich siostrze.\n" +
        "Omul jest jedenastoletnim chłopcem, żyjącym z rodzicami, bratem Mikro i siostrą Kimi w wiosce nad morzem. Nie jest " +
        "jednak zwyczajnym jedenastolatkiem. Gdy morska bestia, mityczna Sadumea, wykrada duszę jego młodszej siostry, Omul " +
        "wie, że jedynym ratunkiem jest wyprawa na mroźny koniec świata. Dzięki niezwykłemu amuletowi zdobędzie dar " +
        "rozmawiania ze zwierzętami. Razem z psem Telą i starszym bratem Omul przemierzy Archipelag Ognia, pokona zdradliwe " +
        "bagna i zmierzy się z zaklętymi potworami.To nie będzie jednak tylko walka z czasem i magią, ale przede wszystkim " +
        "próba braterskiej więzi. Czy bracia zdołają wybaczyć sobie błędy z przeszłości i odzyskać siostrę, zanim będzie za " +
        "późno?\n" +
        "**„Chłopiec na krańcach świata”** to zapierająca dech w piersiach polska animacja o odwadze, która drzemie w każdym " +
        "z nas, i empatii, która potrafi kruszyć lody."
    )
  }

  // Live captures, 2026-11-20 (https://kinopalacowe.pl/filmy/<slug>/).
  private def pageSynopsis(slug: String): String =
    client.fetchFilmDetail(s"https://kinopalacowe.pl/filmy/$slug/").flatMap(_.synopsis)
      .getOrElse(fail(s"no synopsis for $slug"))

  // The owner's report: the page opened "Seans w sobotę o g. 18 WYPRZEDANY. Bilety dostępne na seanse w piątek o
  // g. 15.15 oraz niedzielę o g. 18.15. NOWE KINO..." -- a box-office notice and a festival strand, cut by the lead.
  it should "leave a festival page's box-office notice, strand heading and trigger-warning link out of its synopsis" in {
    pageSynopsis("15295-festiwal-piec-smakow-memorizu") shouldBe
      "Yuta opuszcza Tokio i jedzie do niewielkiego miasta na Kyushu, by pomóc teściowi, fotografowi prowadzącemu " +
        "tradycyjne studio, który dochodzi do siebie po wypadku. Zostaje tam na dłużej, z dala od żony i córki, " +
        "dopasowując się do rytmu lokalnego życia, które płynie inaczej – wolniej, w otoczeniu ciszy przerywanej " +
        "przypadkowymi spotkaniami i niezobowiązującymi rozmowami. Po jakimś czasie odnajduje w nim własne miejsce. Z " +
        "rodziną Yuta kontaktuje się poprzez zdjęcia i krótkie nagrania przesyłane smartfonem, tworzące osobliwą mozaikę " +
        "codzienności i tęsknoty."
  }

  it should "leave an accessible screening's fact lines out of its synopsis" in {
    val synopsis = pageSynopsis("15102-kino-bez-barier-lalka-ad-cc-pjm")
    synopsis should include("Warszawa, koniec dziewiętnastego wieku. Bogaty kupiec Stanisław Wokulski wraca do Polski.")
    Seq("Czas trwania", "Film dla osób", "Kraj produkcji", "Treści wrażliwe", "Język", "reż.", "bilety", "[")
      .foreach(fact => withClue(s"$fact in: $synopsis")(synopsis should not include fact))
  }

  // Captured 2026-06-08: an accessible screening's page that states only facts ("Film "Pieśni lasu" Vincenta Muniera.",
  // "Gatunek: dokumentalny.") -- no synopsis, so TMDB's stands rather than a 63-character header.
  it should "read no synopsis from a page that states only an accessible screening's facts" in {
    client.fetchFilmDetail("https://kinopalacowe.pl/filmy/14486-kino-bez-barier-piesni-lasu-ad-cc-pjm/").map(_.synopsis) shouldBe
      Some(None)
  }

  it should "end the synopsis at the credits line, before the event notes that follow it" in {
    val tierraViva = pageSynopsis("15362-tierra-viva-premiera-i-spotkanie-z-tworcami")
    tierraViva should startWith("Marta, niegdyś sławna polska piosenkarka, przyjeżdża do Gwatemali")
    Seq("reż.", "Język", "Pokaz premierowy", "Bilety").foreach(note => withClue(tierraViva)(tierraViva should not include note))
    // a credits line with no year, the page's "--" rule glued onto it
    pageSynopsis("10593-opetanie-pokazy-specjalne-w-4k") should not include "reż."
  }

  // ── Showtime counts ───────────────────────────────────────────────────────

  it should "return correct showtime count for every movie" in {
    val counts = results.map(m => m.movie.title -> m.showtimes.size).toMap
    counts("Poranek dla dzieci: Chłopiec na krańcach świata") shouldBe 2
    counts("Giulietta i duchy")           shouldBe 1
    counts("Głos z księżyca")             shouldBe 1
    counts("Osiem i pół")                 shouldBe 1
    counts("Słodkie życie")               shouldBe 1
  }

  // ── Full showtime details ─────────────────────────────────────────────────

  it should "return exact showtimes for Chłopiec na krańcach świata" in {
    val st = byTitle("Poranek dla dzieci: Chłopiec na krańcach świata").showtimes
    st.size shouldBe 2
    st shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 6, 27, 11, 0), Some("https://ckzamek.bilety24.pl/kup-bilety/?id=925494"), Some("Sala 1 - Kinowa"), Nil),
      Showtime(LocalDateTime.of(2026, 6, 28, 11, 0), Some("https://ckzamek.bilety24.pl/kup-bilety/?id=925496"), Some("Sala 1 - Kinowa"), Nil),
    )
  }

  it should "return exact showtime for Głos z księżyca" in {
    val st = byTitle("Głos z księżyca").showtimes
    st.size shouldBe 1
    st shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 7, 17, 18, 0), Some("https://ckzamek.bilety24.pl/kup-bilety/?id=924779"), Some("Sala 1 - Kinowa"), Nil),
    )
  }

  // ── Trailers ──────────────────────────────────────────────────────────────
  //
  // Pałacowe embeds the YouTube watch URL in a `<a class="gallery__movie …">`
  // anchor on the film page. Among the 5 fixture films, only Chłopiec na
  // krańcach świata's page carries that anchor; the four Fellini-cycle pages
  // don't.

  it should "extract a canonical youtube watch URL from the film page" in {
    detailFor("Poranek dla dzieci: Chłopiec na krańcach świata").trailerUrl shouldBe
      Some("https://www.youtube.com/watch?v=MNwsZzIFF3s")
  }

  it should "leave trailerUrl None when the film page has no trailer anchor" in {
    detailFor("Słodkie życie").trailerUrl   shouldBe None
    detailFor("Osiem i pół").trailerUrl     shouldBe None
    detailFor("Giulietta i duchy").trailerUrl shouldBe None
    detailFor("Głos z księżyca").trailerUrl shouldBe None
  }

  // ── cleanTitle: strip cycle decoration ────────────────────────────────────
  //
  // Each strip lets a decorated screening merge onto — and enrich off — the
  // same canonical row as the regular run. Drop any one strip and the matching
  // assertion fails, exactly as it would have before the strip was added.

  // The "Poranek dla dzieci: " and "DKF Zamek: " banners are no longer stripped at
  // the client level — they're covered GLOBALLY now (the seed ProgrammePrefixPattern
  // 'Poranek dla dzieci' + ExtraTitleRules xtra-pp-dkf-named), query-only, so the
  // decorated screening keeps its own row. cleanTitle leaves them intact.
  "KinoPalacoweClient.cleanTitle" should "leave the now-global Poranek / DKF Zamek banners intact" in {
    KinoPalacoweClient.cleanTitle("Poranek dla dzieci: Pucio", titleNormalizer) shouldBe "Poranek dla dzieci: Pucio"
    KinoPalacoweClient.cleanTitle("DKF Zamek: Belle", titleNormalizer) shouldBe "DKF Zamek: Belle"
  }

  it should "strip the 'WAJDA: re-wizje. ' retrospective prefix" in {
    KinoPalacoweClient.cleanTitle("WAJDA: re-wizje. Człowiek z marmuru", titleNormalizer) shouldBe "Człowiek z marmuru"
  }

  it should "leave an undecorated title untouched" in {
    KinoPalacoweClient.cleanTitle("Osiem i pół", titleNormalizer) shouldBe "Osiem i pół"
  }

  // ── "Akademia Polskiego Filmu" lecture screenings ─────────────────────────
  // The calendar API page of 2026-11-09 (https://kinopalacowe.pl/public/api/calendar/?widgetHash=widget_17943&page=1,
  // `next` set false so the replay stops at it). After the pipe Pałacowe bills either decoration of the film before it
  // ("Przez ścianę | Przedpremiera", "Po życiu (AD + CC + PJM) | Festiwal Pięć Smaków") or, under the lecture series'
  // banner, the FILM itself: "Akademia Polskiego Filmu: Gatunki międzywojnia: Melodramat | Znachor".
  private val akademia = new KinoPalacoweClient(new FakeHttpFetch("kino-palacowe-akademia"), titles = titleNormalizer).fetch()

  "KinoPalacoweClient.fetch of an Akademia Polskiego Filmu screening" should "keep the film billed after the pipe in its title" in {
    akademia.map(_.movie.title) should contain allOf (
      "Akademia Polskiego Filmu: Gatunki międzywojnia: Melodramat | Znachor",
      "Akademia Polskiego Filmu: Gatunki międzywojnia: Film patriotyczny | Kościuszko pod Racławicami + Ołowiane żołnierzyki",
      "Akademia Polskiego Filmu: Artystyczne poszukiwania kina niemego | Mocny człowiek + Europa",
    )
    akademia.map(_.movie.title) should not contain "Akademia Polskiego Filmu: Gatunki międzywojnia: Melodramat"
  }

  it should "still drop the decoration another title bills after its pipe" in {
    akademia.map(_.movie.title) should contain ("Dzień Kina Polskiego: Przez ścianę")
    akademia.map(_.movie.title).filter(_.contains(" | ")).forall(_.startsWith("Akademia Polskiego Filmu: ")) shouldBe true
  }

}
