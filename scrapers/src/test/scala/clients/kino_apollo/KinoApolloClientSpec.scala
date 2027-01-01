package clients.kino_apollo

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import clients.tools.FakeHttpFetch
import models.{KinoApollo, Showtime}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.FilmDetail
import services.cinemas.pl.KinoApolloClient

import java.time.LocalDateTime
import services.movies.SingleCountryNormalizer.titleNormalizer

class KinoApolloClientSpec extends AnyFlatSpec with Matchers with _root_.clients.tools.ResultsByTitle {

  private val fake    = new FakeHttpFetch("kino-apollo")
  // fetch() returns BARE movies (showtimes + poster + filmUrl); detail is
  // fetched separately via fetchFilmDetail. The structural assertions below run
  // on these bare results.
  private val client  = new KinoApolloClient(fake, titles = titleNormalizer)
  protected val results = client.fetch()

  // ── Totals ────────────────────────────────────────────────────────────────

  "KinoApolloClient.fetch" should "return 14 films from the recorded repertoire page" in {
    // Two "Drzewo Magii - seans przedpremierowy" screenings merge into the plain
    // "Drzewo Magii" entry after the suffix is stripped (15 → 14). The
    // "DZIEŃ DZIECKA W APOLLO - Drzewo Magii" children's-day event is NO LONGER
    // stripped at the client level — it's a GLOBAL query-only banner now, so it
    // keeps its own row (stays at 14 rather than folding to 13).
    results.size shouldBe 14
  }

  it should "return 30 unique screenings in total" in {
    // 60 time-links on the page (mobile + desktop renderings of each event);
    // deduplicated to 30 by booking URL.
    results.flatMap(_.showtimes).size shouldBe 30
  }

  it should "assign KinoApollo cinema to every entry" in {
    results.map(_.cinema).toSet shouldBe Set(KinoApollo)
  }

  it should "sort the result alphabetically by title" in {
    results.map(_.movie.title) shouldBe results.map(_.movie.title).sorted
  }

  // ── Complete title set ────────────────────────────────────────────────────

  it should "return exactly the expected set of titles" in {
    results.map(_.movie.title).toSet shouldBe Set(
      "Cykl \"Kultowa klasyka\" - Zawieście czerwone latarnie",
      "Cykl \"Kultowa klasyka\" - Żywot Briana / Life of Brian (1979)",
      "Cykl \"Zawsze Ósmego\" - Follemente. W tym szaleństwie jest metoda",
      "Cykl „Wajda: re-wizje\" - Bez znieczulenia / Rough Treatment (1978)",
      "Cykl „Wajda: re-wizje\" - Brzezina / The Birch Wood (1970)",
      "Cykl „Wajda: re-wizje\" - Człowiek z marmuru / Man of Marble (1977)",
      "Cykl „Wajda: re-wizje\" - Krajobraz po bitwie / Landscape After the Battle (1970)",
      "Cykl „Wajda: re-wizje\" - Niewinni czarodzieje / Innocent Sorcerers (1960)",
      "DZIEŃ DZIECKA W APOLLO - Drzewo Magii",
      "Drzewo Magii",
      "Milcząca przyjaciółka",
      "Miłość w czasach apokalipsy",
      "Znaki Pana Śliwki",
      "Znaki Pana Śliwki + prelekcja i spotkanie z Damianem Dudkiem",
    )
  }

  // ── Showtime counts ───────────────────────────────────────────────────────

  it should "return correct showtime count per title" in {
    val counts = results.map(cm => cm.movie.title -> cm.showtimes.size).toMap
    counts("Miłość w czasach apokalipsy")                                            shouldBe 4
    counts("Milcząca przyjaciółka")                                                  shouldBe 6
    // 3 plain "Drzewo Magii" + 2 pre-premiere screenings (suffix stripped) = 5.
    // The 2 children's-day screenings keep their own "DZIEŃ DZIECKA…" banner row now.
    counts("Drzewo Magii")                                                           shouldBe 5
    counts("DZIEŃ DZIECKA W APOLLO - Drzewo Magii")                                  shouldBe 2
    counts("Znaki Pana Śliwki")                                                      shouldBe 4
    counts("Znaki Pana Śliwki + prelekcja i spotkanie z Damianem Dudkiem")           shouldBe 1
    counts("Cykl „Wajda: re-wizje\" - Niewinni czarodzieje / Innocent Sorcerers (1960)") shouldBe 1
    counts("Cykl „Wajda: re-wizje\" - Człowiek z marmuru / Man of Marble (1977)")    shouldBe 1
    counts("Cykl „Wajda: re-wizje\" - Brzezina / The Birch Wood (1970)")             shouldBe 1
    counts("Cykl „Wajda: re-wizje\" - Krajobraz po bitwie / Landscape After the Battle (1970)") shouldBe 1
    counts("Cykl „Wajda: re-wizje\" - Bez znieczulenia / Rough Treatment (1978)")    shouldBe 1
    counts("Cykl \"Kultowa klasyka\" - Żywot Briana / Life of Brian (1979)")         shouldBe 1
    counts("Cykl \"Kultowa klasyka\" - Zawieście czerwone latarnie")                 shouldBe 1
    counts("Cykl \"Zawsze Ósmego\" - Follemente. W tym szaleństwie jest metoda")     shouldBe 1
  }

  // ── Full showtime detail for the busiest titles ───────────────────────────

  it should "return exact showtimes for Miłość w czasach apokalipsy" in {
    byTitle("Miłość w czasach apokalipsy").showtimes shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 5, 15, 18,  0), Some("https://bilety.kinoapollo.pl/event/view/id/662072")),
      Showtime(LocalDateTime.of(2026, 5, 15, 20, 15), Some("https://bilety.kinoapollo.pl/event/view/id/662076")),
      Showtime(LocalDateTime.of(2026, 5, 16, 18,  0), Some("https://bilety.kinoapollo.pl/event/view/id/662077")),
      Showtime(LocalDateTime.of(2026, 5, 17, 19,  0), Some("https://bilety.kinoapollo.pl/event/view/id/662078")),
    )
  }

  it should "return exact showtimes for Milcząca przyjaciółka" in {
    byTitle("Milcząca przyjaciółka").showtimes shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 5, 22, 20, 15), Some("https://bilety.kinoapollo.pl/event/view/id/662095")),
      Showtime(LocalDateTime.of(2026, 5, 23, 17, 15), Some("https://bilety.kinoapollo.pl/event/view/id/662097")),
      Showtime(LocalDateTime.of(2026, 5, 24, 17, 30), Some("https://bilety.kinoapollo.pl/event/view/id/662098")),
      Showtime(LocalDateTime.of(2026, 5, 29, 17, 30), Some("https://bilety.kinoapollo.pl/event/view/id/662099")),
      Showtime(LocalDateTime.of(2026, 5, 30, 19,  0), Some("https://bilety.kinoapollo.pl/event/view/id/662100")),
      Showtime(LocalDateTime.of(2026, 5, 31, 18,  0), Some("https://bilety.kinoapollo.pl/event/view/id/662101")),
    )
  }

  it should "return exact showtimes for Znaki Pana Śliwki" in {
    byTitle("Znaki Pana Śliwki").showtimes shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 5, 17, 17, 15), Some("https://bilety.kinoapollo.pl/event/view/id/662088")),
      Showtime(LocalDateTime.of(2026, 5, 22, 18, 30), Some("https://bilety.kinoapollo.pl/event/view/id/662089")),
      Showtime(LocalDateTime.of(2026, 5, 24, 20, 30), Some("https://bilety.kinoapollo.pl/event/view/id/662090")),
      Showtime(LocalDateTime.of(2026, 5, 29, 20, 30), Some("https://bilety.kinoapollo.pl/event/view/id/662091")),
    )
  }

  // Children's-day banner — "DZIEŃ DZIECKA W APOLLO - Drzewo Magii" is now a GLOBAL,
  // query-only strip (ExtraTitleRules xtra-pp-dzien-dziecka-w-kinie): enrichment still
  // resolves the base film's ratings, but the screening keeps its own decorated row
  // instead of folding into "Drzewo Magii".
  it should "keep the 'DZIEŃ DZIECKA W APOLLO - ' screening as its own row, not merged into the base" in {
    val drzewoDzien = byTitle("DZIEŃ DZIECKA W APOLLO - Drzewo Magii").showtimes.flatMap(_.bookingUrl)
    drzewoDzien                    should contain ("https://bilety.kinoapollo.pl/event/view/id/662084")
    drzewoDzien                    should contain ("https://bilety.kinoapollo.pl/event/view/id/662085")
    // …and those family showtimes are NOT on the base "Drzewo Magii" row.
    val drzewo = byTitle("Drzewo Magii").showtimes.flatMap(_.bookingUrl)
    drzewo                         should not contain "https://bilety.kinoapollo.pl/event/view/id/662084"
    drzewo                         should not contain "https://bilety.kinoapollo.pl/event/view/id/662085"
  }

  it should "return the single far-future showtime for the Wajda cycle's Krajobraz po bitwie" in {
    byTitle("Cykl „Wajda: re-wizje\" - Krajobraz po bitwie / Landscape After the Battle (1970)").showtimes shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 9, 13, 15, 0), Some("https://bilety.kinoapollo.pl/event/view/id/639183")),
    )
  }

  // ── Title cleanup: strip " - seans przedpremierowy" ─────────────────────

  it should "strip the ' - seans przedpremierowy' suffix and merge with the base title" in {
    val titles = results.map(_.movie.title).toSet
    titles.foreach(t => withClue(s"title: $t") {
      t                                                 should not endWith " - seans przedpremierowy"
    })
    // The two pre-premiere screenings of Drzewo Magii roll into the same entry
    // as the three regular ones — both URLs end up on the merged Movie.
    val drzewo = byTitle("Drzewo Magii").showtimes.flatMap(_.bookingUrl)
    drzewo                       should contain ("https://bilety.kinoapollo.pl/event/view/id/662079")
    drzewo                       should contain ("https://bilety.kinoapollo.pl/event/view/id/662080")
  }

  it should "strip ' - seans przedpremierowy' even with trailing words so it merges with the base film" in {
    // Apollo decorates the pre-premiere screening with extra words after the
    // tag ("Monterey Pop - seans przedpremierowy w rocznicę koncertu"); the
    // exact-end rule missed it, leaving a duplicate row off the canonical
    // "Monterey Pop" (which 5 other cinemas report). See the 08-06-2026 corpus.
    client.cleanTitle("Monterey Pop - seans przedpremierowy w rocznicę koncertu") shouldBe "Monterey Pop"
  }

  // ── Booking URLs ──────────────────────────────────────────────────────────

  it should "use bilety.kinoapollo.pl event URLs for every showtime" in {
    results.flatMap(_.showtimes).foreach { st =>
      withClue(s"booking URL: ${st.bookingUrl}") {
        st.bookingUrl.exists(_.startsWith("https://bilety.kinoapollo.pl/event/view/id/")) shouldBe true
      }
    }
  }

  it should "treat booking URLs as unique screening ids (no duplicates after dedup)" in {
    val urls = results.flatMap(_.showtimes).flatMap(_.bookingUrl)
    urls.distinct.size shouldBe urls.size
  }

  // ── Posters ───────────────────────────────────────────────────────────────

  it should "extract a poster URL for every film" in {
    results.foreach { cm =>
      withClue(s"${cm.movie.title}: ") {
        cm.posterUrl                       should not be empty
        cm.posterUrl.get          should startWith ("https://kinoapollo.pl/wp-content/uploads/")
      }
    }
  }

  it should "prefer the largest poster variant for Miłość w czasach apokalipsy" in {
    // The page also has the "-200x300" thumbnail variant; the parser must pick
    // the un-suffixed full-resolution variant instead.
    val poster = byTitle("Miłość w czasach apokalipsy").posterUrl
    poster                       should not be empty
    poster.get                   should not include "200x300"
    poster.get                   should include ("milosc-w-czasach-apo_plakat")
  }

  it should "pick scaled/full poster for Milcząca przyjaciółka over its size variants" in {
    val poster = byTitle("Milcząca przyjaciółka").posterUrl
    poster                       should not be empty
    poster.get                   should include ("Milczaca-przyjaciolka_plakat")
    poster.get                   should not include "208x300"
  }

  // ── filmUrl + detail-page metadata ────────────────────────────────────────

  it should "pick up the per-film detail-page URL for filmUrl" in {
    byTitle("Znaki Pana Śliwki").filmUrl shouldBe Some("https://kinoapollo.pl/kino/znaki-pana-sliwki/")
    byTitle("Milcząca przyjaciółka").filmUrl shouldBe Some("https://kinoapollo.pl/kino/milczaca-przyjaciolka/")
    byTitle("Miłość w czasach apokalipsy").filmUrl shouldBe Some("https://kinoapollo.pl/kino/milosc-w-czasach-apokalipsy/")
  }

  // "Drzewo Magii" merges two event variants (regular run + pre-premiere
  // screening), each with its own detail-page slug. (The children's-day
  // screening keeps its own "DZIEŃ DZIECKA…" row now — a global query-only
  // banner — so it's no longer one of the merged variants.) The pick should be
  // the canonical `/kino/drzewo-magii/` rather than
  // `/kino/drzewo-magii-seans-przedpremierowy/` — otherwise enrichment chases a
  // sub-page whose Czas-trwania heading is for the *variant* event, not the film.
  it should "prefer the canonical detail-page slug when variants are merged" in {
    byTitle("Drzewo Magii").filmUrl shouldBe Some("https://kinoapollo.pl/kino/drzewo-magii/")
  }

  it should "produce showtimes with no room and no format" in {
    val all = results.flatMap(_.showtimes)
    all.exists(_.room.isDefined)  shouldBe false
    all.exists(_.format.nonEmpty) shouldBe false
  }

  // ── Detail via the deferred fetchFilmDetail ───────────────────────────────
  //
  // fetch() now returns BARE movies (showtimes + poster + filmUrl). The detail —
  // runtime, synopsis, cast, director, genres, trailer — is fetched separately by
  // the EnrichDetails task calling fetchFilmDetail(filmUrl), so a scrape pass no
  // longer blocks on N detail-page round-trips. These tests drive that path with
  // the filmUrl the bare scrape produced. (Only some films' detail pages are in
  // the fixtures; an unreachable one yields None — the graceful-degradation
  // contract used in production.)

  private def detailOf(title: String): Option[services.cinemas.common.FilmDetail] =
    byTitle(title).filmUrl.flatMap(client.fetchFilmDetail)

  private val niewinniTitle =
    "Cykl „Wajda: re-wizje\" - Niewinni czarodzieje / Innocent Sorcerers (1960)"

  "KinoApolloClient.fetch" should "return bare movies, with detail deferred" in {
    val drzewo = byTitle("Drzewo Magii")
    drzewo.synopsis             shouldBe None
    drzewo.cast                 shouldBe empty
    drzewo.director             shouldBe empty
    drzewo.movie.runtimeMinutes shouldBe None
    drzewo.movie.genres         shouldBe empty
    drzewo.trailerUrl           shouldBe None
  }

  "fetchFilmDetail" should "extract runtimeMinutes for a film whose detail page is in the fixture" in {
    detailOf("Znaki Pana Śliwki").flatMap(_.runtimeMinutes) shouldBe Some(72)
  }

  it should "return None when the detail-page fetch fails" in {
    detailOf("Milcząca przyjaciółka") shouldBe None
  }

  it should "extract runtime from the Wajda-cycle 'NN minutes' format" in {
    detailOf(niewinniTitle).flatMap(_.runtimeMinutes) shouldBe Some(84)
  }

  it should "extract Reżyseria and Obsada from a modern-layout detail page" in {
    val d = detailOf("Drzewo Magii")
    d.map(_.director) shouldBe Some(Seq("Ben Gregor"))
    d.map(_.cast.mkString(", ")).getOrElse("") should startWith ("Andrew Garfield")
  }

  it should "extract obsada/cast from the Wajda-cycle layout (no director field)" in {
    val d = detailOf(niewinniTitle)
    d.map(_.director) shouldBe Some(Seq.empty)
    d.map(_.cast)     shouldBe Some(Seq("Tadeusz Łomnicki", "Krystyna Stypułkowska", "Roman Polański"))
  }

  it should "extract a synopsis paragraph from the detail page" in {
    val s = detailOf("Drzewo Magii").flatMap(_.synopsis)
    s should not be empty
    s.get should startWith ("Polly i Tim")
    s.get should not include "Reżyseria:"
    s.get should not include "Obsada:"
    s.get should not include "Oryginalny tytuł:"
  }

  it should "extract genres from a `Uwagi: Gatunek: …` line" in {
    detailOf("Drzewo Magii").map(_.genres) shouldBe Some(Seq("Familijny", "Przygodowy"))
  }

  it should "leave genres empty when the detail page has no Gatunek marker" in {
    detailOf(niewinniTitle).map(_.genres) shouldBe Some(Seq.empty)
  }

  // ── Production year + original title (TMDB-identity hints) ─────────────────

  it should "extract the production year from the modern 'Producent: … | YYYY' line" in {
    detailOf("Drzewo Magii").flatMap(_.releaseYear) shouldBe Some(2026)
  }

  // Wajda-cycle pages put a studio + `| Produced by: …` after the bar, not a
  // year. The year pattern must reject that rather than parse a stray number.
  it should "not read a year from the Wajda-cycle 'Producent: … | Produced by:' line" in {
    detailOf(niewinniTitle).flatMap(_.releaseYear) shouldBe None
  }

  // The 08-06 corpus also carries a no-pipe layout
  // (`Producent:</span> reżyseria Paolo Genovese, Włochy 2025`) and a studio
  // layout with no year. parseYear must read the trailing year from the former
  // and stay None on the latter.
  it should "read the trailing year from the no-pipe 'Producent: … Country YYYY' layout" in {
    client.parseYear("""<span>Producent:</span> reżyseria Paolo Genovese, Włochy 2025</div>""") shouldBe Some(2025)
  }

  it should "stay None on a studio 'Producent: … | Produced by:' layout with no year" in {
    client.parseYear("""<span>Producent:</span> Zespół Autorów Filmowych „Kadr” | Produced by: Film Unit</div>""") shouldBe None
  }

  it should "extract the original title from the 'Oryginalny tytuł:' line" in {
    detailOf("Drzewo Magii").flatMap(_.originalTitle) shouldBe Some("THE MAGIC FARAWAY TREE")
  }

  it should "leave originalTitle empty when the detail page has no 'Oryginalny tytuł:' marker" in {
    detailOf(niewinniTitle).flatMap(_.originalTitle) shouldBe None
  }

  it should "extract YouTube trailer URLs from detail-page Elementor blocks" in {
    detailOf("Znaki Pana Śliwki").flatMap(_.trailerUrl) shouldBe Some("https://www.youtube.com/watch?v=VJflATrYhU0")
    detailOf("Drzewo Magii").flatMap(_.trailerUrl)      shouldBe Some("https://www.youtube.com/watch?v=gzRz4XpyKCY")
    detailOf(niewinniTitle).flatMap(_.trailerUrl)       shouldBe Some("https://www.youtube.com/watch?v=RYlitj4DpgE")
  }


  // ── Pattern edges (mutation tests) ────────────────────────────────────────
  // The recorded fixtures format every anchor and label one way; these pages are the same markup written the other
  // ways Elementor emits it (no whitespace after a colon, attributes on a wrapper, whitespace after an anchor's `>`),
  // so each pattern's whitespace and character-class edges are pinned.

  private def editorPage(body: String): String =
    s"""<html><body><div class="elementor-widget-text-editor"><div class="elementor-widget-container">$body</div></div></body></html>"""

  private val bookingUrl = "https://bilety.kinoapollo.pl/event/view/id/"

  private def event(id: Int, time: String, title: String, posters: Seq[String], detailSlug: String): String =
    s"""<div class="jet-listing-dynamic-field__content" >15.05.2026</div>
       |<a href="$bookingUrl$id" class="l">
       |  <span class="jet-listing-dynamic-link__label">$time</span></a>
       |<div itemprop="name" class="t"><div class="jet-listing-dynamic-field__content">$title</div></div>
       |${posters.map(u => s"""<img src="$u"/>""").mkString("\n")}
       |<a href="$bookingUrl$id" class="l">
       |  <span class="jet-listing-dynamic-link__label">Kup bilet</span></a>
       |<a href="https://kinoapollo.pl/kino/$detailSlug/" class="l">
       |  <span class="jet-listing-dynamic-link__label">Czytaj opis</span></a>""".stripMargin

  private def posterOf(urls: String*): Option[String] =
    client.parseHtml(event(1, "18:00", "Film", urls, "film")).flatMap(_.posterUrl).headOption

  private val base = "https://kinoapollo.pl/wp-content/uploads/2026/04/p"

  "KinoApolloClient.parseHtml" should "read an event whose anchors are followed by whitespace and whose title wrapper has attributes" in {
    val movie = client.parseHtml(event(7, "18:00", "Film", Nil, "film")).head
    movie.movie.title shouldBe "Film"
    movie.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 5, 15, 18, 0))
    movie.filmUrl shouldBe Some("https://kinoapollo.pl/kino/film/")
  }

  it should "rank the -scaled original above an unsuffixed original above a sized variant" in {
    posterOf(s"$base-683x1024.jpg", s"$base.jpg", s"$base-scaled.jpg") shouldBe Some(s"$base-scaled.jpg")
    posterOf(s"$base-683x1024.jpg", s"$base.jpg") shouldBe Some(s"$base.jpg")
    posterOf(s"$base-200x300.jpg", s"$base-683x1024.jpg") shouldBe Some(s"$base-683x1024.jpg")
  }

  it should "expose the scrape host and detail group" in {
    client.scrapeHosts shouldBe Set("kinoapollo.pl", "bilety.kinoapollo.pl")
    client.detailGroup shouldBe "kino-apollo"
  }

  "KinoApolloClient.parseCountries" should "read the countries however the Producent label is spaced" in {
    client.parseCountries("""<span>Producent:</span>Francja | 2026</div>""")            shouldBe Seq("Francja")
    client.parseCountries("""<span>Producent: </span> Francja, Włochy | 2026</div>""")  shouldBe Seq("Francja", "Włochy")
    client.parseCountries("""<span>Producent:</span>Francja, Włochy</div>""")            shouldBe Seq("Francja", "Włochy")
  }

  it should "leave countries empty when any part is not a country" in {
    client.parseCountries("""<span>Producent:</span> Francja, Zespół Filmowy „Kadr” | 2026</div>""") shouldBe empty
  }

  "KinoApolloClient.parseYear" should "read the year however the Producent label is spaced" in {
    client.parseYear("""<span>Producent:</span>2025</div>""")   shouldBe Some(2025)
    client.parseYear("""<span>Producent: </span> 2025</div>""") shouldBe Some(2025)
  }

  "KinoApolloClient.parseGenres" should "read the genre list with or without a space after the label" in {
    client.parseGenres("Uwagi:</span> Gatunek:Familijny, Przygodowy <br>") shouldBe Seq("Familijny", "Przygodowy")
    client.parseGenres("Uwagi:</span> gatunek: Dramat | 2026")              shouldBe Seq("Dramat")
  }

  "client.posterRank" should "rank a sized variant by its height, and the original above every sized one" in {
    val base = "https://kinoapollo.pl/wp-content/uploads/2026/11/film_plakat"
    client.posterRank(s"$base-200x300.jpg") shouldBe 300
    client.posterRank(s"$base-683x1024.png") shouldBe 1024
    client.posterRank(s"$base-scaled.jpg") shouldBe 99999
    client.posterRank(s"$base.jpg") shouldBe 99998
    client.posterRank(s"$base-200x300.jpg.jpg") shouldBe 99998   // a size in the name, not at its end
  }

  "KinoApolloClient.parseRuntime" should "read the runtime when whitespace sits between the label and its span" in {
    client.parseRuntime("""Czas trwania: </span> 95 min.""") shouldBe Some(95)
  }

  "KinoApolloClient.parseDetail" should "read director, cast and original title when the labels carry no space or the links carry attributes" in {
    val d = client.parseDetail(editorPage(
      """<p>Reżyseria:<a href="/r">Ben Gregor</a><br>Obsada:<a href="/c">Andrew Garfield, Claire Foy</a><br>Oryginalny tytuł:THE MAGIC TREE<br></p>"""))
    d.director      shouldBe Seq("Ben Gregor")
    d.cast          shouldBe Seq("Andrew Garfield", "Claire Foy")
    d.originalTitle shouldBe Some("THE MAGIC TREE")
  }

  it should "read director, cast and original title when the labels are followed by spaces" in {
    val d = client.parseDetail(editorPage(
      """<p><b>Reżyseria: <a>Ben Gregor</a></b><br><b> Obsada: <a>Andrew Garfield</a></b><br>Oryginalny tytuł: THE MAGIC TREE<br></p>"""))
    d.director      shouldBe Seq("Ben Gregor")
    d.cast          shouldBe Seq("Andrew Garfield")
    d.originalTitle shouldBe Some("THE MAGIC TREE")
  }

  it should "read the Wajda-layout cast with and without a space after its label" in {
    client.parseDetail(editorPage("<p><strong>obsada/cast:</strong>Anna Nowak, Jan Kowalski<br></p>")).cast shouldBe Seq("Anna Nowak", "Jan Kowalski")
    client.parseDetail(editorPage("<p><strong>obsada/cast:</strong> Anna Nowak<br></p>")).cast               shouldBe Seq("Anna Nowak")
  }

  it should "join the synopsis paragraphs with a blank line and leave out the credits paragraphs" in {
    client.parseDetail(editorPage("<p>First paragraph.</p><p>Reżyseria:<a>X</a></p><p>Second paragraph.</p>")).synopsis shouldBe
      Some("First paragraph.\n\nSecond paragraph.")
  }

}
