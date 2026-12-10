package clients.cinema_city

import clients.tools.{FailingHttpFetch, FakeHttpFetch}
import org.scalatest.OptionValues._
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import models.{CinemaCityKinepolis, CinemaCityPoznanPlaza, Showtime}
import services.cinemas.common.{DetailFetchOutcome, FilmDetail}
import services.cinemas.pl.{CinemaCityClient, CinemaCityId, CinemaCityScraper}
import tools.HttpStatusException

import java.time.LocalDateTime
import services.movies.SingleCountryNormalizer.titleNormalizer

class CinemaCityClientSpec extends AnyFlatSpec with Matchers {

  private val kinepolisClient = new CinemaCityClient(new FakeHttpFetch("cinema-city-kinepolis"), titles = titleNormalizer)
  private val kinepolis   = kinepolisClient.fetch(CinemaCityId("1081"), CinemaCityKinepolis)
  private val byKinepolis = kinepolis.map(cm => cm.movie.title -> cm).toMap

  /** The per-film detail (countries/cast/director/synopsis/genres/trailer) is
   *  deferred out of `fetch()` and fetched from the film page by
   *  `fetchFilmDetail(filmUrl)`. None when the film's detail-page fixture isn't
   *  captured — the prod behaviour when a detail fetch fails. */
  private def detailFor(title: String): Option[FilmDetail] =
    byKinepolis(title).filmUrl.flatMap(kinepolisClient.fetchFilmDetail)

  private val plaza   = new CinemaCityClient(new FakeHttpFetch("cinema-city-plaza"), titles = titleNormalizer).fetch(CinemaCityId("1078"), CinemaCityPoznanPlaza)
  private val byPlaza = plaza.map(cm => cm.movie.title -> cm).toMap

  // ─── Kinepolis: totals ────────────────────────────────────────────────────

  "CinemaCityClient.fetch (Kinepolis)" should "return exactly 39 films from fixture" in {
    kinepolis.size shouldBe 39
  }

  it should "return 778 showtimes in total" in {
    kinepolis.flatMap(_.showtimes).size shouldBe 778
  }

  it should "assign CinemaCityKinepolis cinema to all entries" in {
    kinepolis.map(_.cinema).toSet shouldBe Set(CinemaCityKinepolis)
  }

  // ─── Kinepolis: title set ─────────────────────────────────────────────────

  it should "return exactly the expected set of movie titles" in {
    kinepolis.map(_.movie.title).toSet shouldBe Set(
      "2026 TXT MOA CON IN JAPAN: LIVE VIEWING",
      "90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona",
      "Athiradi",
      "Billie Eilish – Hit Me Hard and Soft: The Tour",
      "Diabeł ubiera się u Prady 2",
      "Drama",
      "Drzewo magii",
      "Erupcja",
      "Gwiezdne Wojny: Mandalorian i Grogu",
      "Hopnięci",
      "Iron Maiden: Burning Ambition",
      "Karuppu",
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas",
      "Kurozając i świątynia świstaka",
      "La Traviata Verdiego z Arena di Verona",
      "Liga Mistrzów UEFA - Finał",
      "Michael",
      "Milcząca przyjaciółka",
      "Mortal Kombat II",
      "Mumia: Film Lee Cronina",
      "Ladies Night - Narodziny gwiazdy",
      "Normal",
      "Obsesja",
      "Odrodzony jako galareta. Film: Łzy Morza Lazurowego",
      "Projekt Hail Mary",
      "Przepis na morderstwo",
      "Pucio",
      "Romeria",
      "Sabotażysta 5",
      "Sprawiedliwość owiec",
      "Straszny film",
      "Super Mario Galaxy Film",
      "The Amazing Digital Circus: The Last Act",
      "Top Gun 40th Anniversary",
      "Top Gun Maverick",
      "Wolność po włosku",
      "Władcy Wszechświata",
      "Za duży na bajki 3",
      "Zabawa w pochowanego 2",
    )
  }

  // ─── Kinepolis: runtimes ──────────────────────────────────────────────────

  it should "return correct runtime for every film" in {
    val runtimes = kinepolis.map(m => m.movie.title -> m.movie.runtimeMinutes).toMap
    Seq(
      "2026 TXT MOA CON IN JAPAN: LIVE VIEWING" -> Some(225),
      "90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona" -> Some(92),
      "Athiradi" -> Some(157),
      "Billie Eilish – Hit Me Hard and Soft: The Tour" -> Some(114),
      "Diabeł ubiera się u Prady 2" -> Some(119),
      "Drama" -> Some(106),
      "Drzewo magii" -> Some(110),
      "Erupcja" -> Some(71),
      "Gwiezdne Wojny: Mandalorian i Grogu" -> Some(132),
      "Hopnięci" -> Some(104),
      "Iron Maiden: Burning Ambition" -> Some(105),
      "Karuppu" -> Some(150),
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas" -> Some(98),
      "Kurozając i świątynia świstaka" -> Some(88),
      "La Traviata Verdiego z Arena di Verona" -> Some(160),
      "Liga Mistrzów UEFA - Finał" -> Some(140),
      "Michael" -> Some(127),
      "Milcząca przyjaciółka" -> Some(145),
      "Mortal Kombat II" -> Some(116),
      "Mumia: Film Lee Cronina" -> Some(134),
      "Ladies Night - Narodziny gwiazdy" -> Some(135),
      "Normal" -> Some(90),
      "Obsesja" -> Some(109),
      "Odrodzony jako galareta. Film: Łzy Morza Lazurowego" -> Some(105),
      "Projekt Hail Mary" -> Some(156),
      "Przepis na morderstwo" -> Some(105),
      "Pucio" -> Some(45),
      "Romeria" -> Some(114),
      "Sabotażysta 5" -> None,
      "Sprawiedliwość owiec" -> Some(109),
      "Straszny film" -> Some(94),
      "Super Mario Galaxy Film" -> Some(98),
      "The Amazing Digital Circus: The Last Act" -> Some(93),
      "Top Gun 40th Anniversary" -> Some(110),
      "Top Gun Maverick" -> Some(131),
      "Wolność po włosku" -> Some(115),
      "Władcy Wszechświata" -> Some(141),
      "Za duży na bajki 3" -> Some(90),
      "Zabawa w pochowanego 2" -> Some(104)
    ).foreach { case (title, expected) => withClue(s"$title: ")(runtimes(title) shouldBe expected) }
  }

  // ─── Kinepolis: release years ─────────────────────────────────────────────
  //
  // Regression: the API returns releaseYear as a JSON String
  // (`"releaseYear":"2026"`), so `asOpt[Int]` always failed silently and
  // the field stayed None on every CinemaCity row. After fixing the
  // parser, the merged year flows through to MovieCache and the redirect
  // doesn't have to bridge a year=None onto a year=Some sibling.

  it should "return correct release year for every film" in {
    val years = kinepolis.map(m => m.movie.title -> m.movie.releaseYear).toMap
    years("Kurozając i świątynia świstaka")        shouldBe Some(2026)
    years("Drzewo magii")                          shouldBe Some(2025)
    years("Mortal Kombat II")                      shouldBe Some(2026)
    years("Top Gun Maverick")                      shouldBe Some(2020)
    years("Top Gun 40th Anniversary")              shouldBe Some(1986)
    years("Billie Eilish – Hit Me Hard and Soft: The Tour") shouldBe Some(2026)
    years("Diabeł ubiera się u Prady 2")           shouldBe Some(2026)
  }

  // ─── Kinepolis: country (parsed from per-film details page) ───────────────
  //
  // Country isn't in the film-events JSON. CC's per-film page renders it as
  // `<p>Produkcja: <countries> <year>?</p>`. The client fetches each film's
  // page in parallel, parses the line, and falls back to None when the
  // fixture isn't present or the line isn't there.

  it should "parse the countries from the per-film details page when available" in {
    detailFor("Kurozając i świątynia świstaka").map(_.countries) shouldBe Some(Seq("Belgia", "Francja", "USA"))
    detailFor("Diabeł ubiera się u Prady 2").map(_.countries)    shouldBe Some(Seq("USA"))
    // Films whose details-page fixture isn't captured yield no detail at all —
    // the right behaviour in prod when a detail fetch fails.
    detailFor("Mortal Kombat II")                               shouldBe None
  }

  // ─── Kinepolis: synopsis / cast / director (from filmDetails JS blob) ─────
  //
  // CC's per-film page embeds a `var filmDetails = { ... };` JSON object that
  // carries the cast, directors, and Polish-language synopsis — the same
  // shape the in-page React widget renders. We pull those fields out of the
  // same fetch that supplies countries.

  it should "parse director / cast / synopsis from the per-film details page" in {
    val prada = detailFor("Diabeł ubiera się u Prady 2").value
    prada.director shouldBe Seq("David Frankel")
    prada.cast     shouldBe Seq("Meryl Streep", "Anne Hathaway", "Emily Blunt", "Stanley Tucci")
    prada.synopsis.exists(_.startsWith("Wśród wielu niesamowitych filmów")) shouldBe true
    // Detail-page fixture absent → no detail at all.
    detailFor("Mortal Kombat II") shouldBe None
  }

  // CC's `var filmDetails = {…}` JSON carries a `videoLink` field with the
  // film's YouTube trailer URL (escaped slashes in the JSON). We canonicalise
  // to a `watch?v=…` URL and store that; the view normalises to /embed/ at
  // render time. Detail-page fixture absent ⇒ trailerUrl stays None.

  // CC's `var filmDetails = {…}` JSON carries `categoriesAttributes` —
  // English lowercase genre tokens. The client maps the common ones onto
  // the Polish labels TMDB/Filmweb use so the three sources converge on the
  // same spelling. Diabeł ubiera się u Prady 2's fixture carries
  // `["comedy","drama"]`.

  it should "translate English genre tokens from categoriesAttributes to Polish" in {
    detailFor("Diabeł ubiera się u Prady 2").map(_.genres) shouldBe Some(Seq("Komedia", "Dramat"))
    // Detail-page fixture absent ⇒ no detail (no English bleed-through).
    detailFor("Mortal Kombat II") shouldBe None
  }

  it should "parse trailerUrl from the per-film details page's videoLink" in {
    detailFor("Diabeł ubiera się u Prady 2").flatMap(_.trailerUrl) shouldBe
      Some("https://www.youtube.com/watch?v=aavScEADaDc")
    detailFor("Kurozając i świątynia świstaka").flatMap(_.trailerUrl) shouldBe
      Some("https://www.youtube.com/watch?v=0vkZBpvqh88")
    detailFor("Mortal Kombat II").flatMap(_.trailerUrl) shouldBe None
  }

  // ─── age rating (from filmDetails.ageRestrictionName) ─────────────────────
  //
  // CC's `var filmDetails = {…}` JSON carries `ageRestrictionName`: "na" for an
  // unrestricted film, or "<n>-plus" ("12-plus", "5-plus") for a rated one. The
  // parser drops "na" (unrated stays unbadged) and strips the "-plus" suffix to
  // the bare numeric ("12"). The Kinepolis/Plaza detail fixtures the rest of this
  // spec replays are all "na", so the positive case reads a real non-na film page
  // from the 08-06-2026 corpus (zawodowcy = 12-plus, skarpetek = 5-plus).

  private val agedClient = new CinemaCityClient(new clients.tools.FakeHttpFetch("08-06-2026"), titles = titleNormalizer)

  it should "strip the '-plus' suffix off ageRestrictionName to a bare numeric rating" in {
    agedClient.fetchFilmDetail("https://www.cinema-city.pl/filmy/zawodowcy/8118s2r")
      .flatMap(_.ageRating) shouldBe Some("12")
    agedClient.fetchFilmDetail("https://www.cinema-city.pl/filmy/niesamowite-przygody-skarpetek/7251d2r")
      .flatMap(_.ageRating) shouldBe Some("5")
  }

  // ─── A detail page the chain has taken down ───────────────────────────────
  //
  // Cinema City pulls a film's page once its run ends, and the row survives in
  // the corpus still carrying that `filmUrl`. Folding the 404 into None makes it
  // indistinguishable from a timeout, and an unclassified failure is never
  // stamped fresh — so DetailReaper re-enqueues the film every tick, forever.
  // That is what held the live "Cinema City Enrichment" row at ~90% failures.

  private def failingClient(status: Int) = new CinemaCityClient(new FailingHttpFetch(status), titles = titleNormalizer)

  "a withdrawn detail page" should "surface its 404 rather than collapsing to None" in {
    val client = failingClient(404)
    val thrown = intercept[HttpStatusException](client.fetchFilmDetail("https://www.cinema-city.pl/filmy/tafiti/7541d2r"))
    thrown.code shouldBe 404
    // What the enrichment handler actually sees, via the DetailEnricher seam.
    new CinemaCityScraper(client, CinemaCityId("1081"), CinemaCityKinepolis)
      .fetchDetail("https://www.cinema-city.pl/filmy/tafiti/7541d2r") shouldBe DetailFetchOutcome.Gone(404)
  }

  it should "still swallow a TRANSIENT failure, so the detail is retried next tick" in {
    val client = failingClient(503)
    client.fetchFilmDetail("https://www.cinema-city.pl/filmy/tafiti/7541d2r") shouldBe None
    new CinemaCityScraper(client, CinemaCityId("1081"), CinemaCityKinepolis)
      .fetchDetail("https://www.cinema-city.pl/filmy/tafiti/7541d2r") shouldBe DetailFetchOutcome.Failed
  }

  it should "treat ageRestrictionName 'na' as no age rating" in {
    // Both replayed Kinepolis detail fixtures carry ageRestrictionName="na".
    detailFor("Diabeł ubiera się u Prady 2").flatMap(_.ageRating) shouldBe None
    detailFor("Kurozając i świątynia świstaka").flatMap(_.ageRating) shouldBe None
  }

  // ─── Kinepolis: poster URLs ───────────────────────────────────────────────

  it should "return correct poster URL for every film" in {
    val posters = kinepolis.map(m => m.movie.title -> m.posterUrl).toMap
    Seq(
      "2026 TXT MOA CON IN JAPAN: LIVE VIEWING" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8178O2R.jpg"),
      "90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8131S2R.jpg"),
      "Athiradi" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8204S2R.jpg"),
      "Billie Eilish – Hit Me Hard and Soft: The Tour" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7912S2R.jpg"),
      "Diabeł ubiera się u Prady 2" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7795S2R.jpg"),
      "Drama" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7997S2R.jpg"),
      "Drzewo magii" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8180D2R.jpg"),
      "Erupcja" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8170S2R.jpg"),
      "Gwiezdne Wojny: Mandalorian i Grogu" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7667S2R.jpg"),
      "Hopnięci" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7499D2R.jpg"),
      "Iron Maiden: Burning Ambition" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8078S2R.jpg"),
      "Karuppu" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8203S2R.jpg"),
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8068S2R.jpg"),
      "Kurozając i świątynia świstaka" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7921D2R.jpg"),
      "La Traviata Verdiego z Arena di Verona" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8130S2R.jpg"),
      "Liga Mistrzów UEFA - Finał" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8063O2R.jpg"),
      "Michael" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7785S2R.jpg"),
      "Milcząca przyjaciółka" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8143S2R.jpg"),
      "Mortal Kombat II" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7478S2R.jpg"),
      "Mumia: Film Lee Cronina" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7949S2R.jpg"),
      "Ladies Night - Narodziny gwiazdy" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/3026S2R1.jpg"),
      "Normal" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8129S2R.jpg"),
      "Obsesja" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8134S2R.jpg"),
      "Odrodzony jako galareta. Film: Łzy Morza Lazurowego" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8076S2R.jpg"),
      "Projekt Hail Mary" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7449S2R.jpg"),
      "Przepis na morderstwo" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7933S2R.jpg"),
      "Pucio" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8099D2R.jpg"),
      "Romeria" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7807S2R.jpg"),
      "Sabotażysta 5" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8186O2R.jpg"),
      "Sprawiedliwość owiec" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7956D2R.jpg"),
      "Straszny film" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8117S2R.jpg"),
      "Super Mario Galaxy Film" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7999D2R.jpg"),
      "The Amazing Digital Circus: The Last Act" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8150O2R.jpg"),
      "Top Gun 40th Anniversary" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8091S2R.jpg"),
      "Top Gun Maverick" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/3639S2R.jpg"),
      "Wolność po włosku" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8002S2R.jpg"),
      "Władcy Wszechświata" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7992S2R.jpg"),
      "Za duży na bajki 3" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7982O2R.jpg"),
      "Zabawa w pochowanego 2" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7998S2R.jpg")
    ).foreach { case (title, expected) => withClue(s"$title: ")(posters(title) shouldBe expected) }
  }

  // ─── Kinepolis: film URLs ─────────────────────────────────────────────────

  it should "return correct film URL for every film" in {
    val filmUrls = kinepolis.map(m => m.movie.title -> m.filmUrl).toMap
    Seq(
      "2026 TXT MOA CON IN JAPAN: LIVE VIEWING" -> Some("https://www.cinema-city.pl/filmy/2026-txt-moa-con-in-japan-live-viewing/8178o2r"),
      "90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona" -> Some("https://www.cinema-city.pl/filmy/90-urodziny-pavarottiego-koncert-gwiazd-z-arena-di-verona/8131s2r"),
      "Athiradi" -> Some("https://www.cinema-city.pl/filmy/athiradi/8204s2r"),
      "Billie Eilish – Hit Me Hard and Soft: The Tour" -> Some("https://www.cinema-city.pl/filmy/billie-eilish-hit-me-hard-and-soft-the-tour/7912s2r"),
      "Diabeł ubiera się u Prady 2" -> Some("https://www.cinema-city.pl/filmy/diabel-ubiera-sie-u-prady-2/7795s2r"),
      "Drama" -> Some("https://www.cinema-city.pl/filmy/drama/7997s2r"),
      "Drzewo magii" -> Some("https://www.cinema-city.pl/filmy/drzewo-magii/8180d2r"),
      "Erupcja" -> Some("https://www.cinema-city.pl/filmy/erupcja/8170s2r"),
      "Gwiezdne Wojny: Mandalorian i Grogu" -> Some("https://www.cinema-city.pl/filmy/gwiezdne-wojny-mandalorian-i-grogu/7667s2r"),
      "Hopnięci" -> Some("https://www.cinema-city.pl/filmy/hopnieci/7499d2r"),
      "Iron Maiden: Burning Ambition" -> Some("https://www.cinema-city.pl/filmy/iron-maiden-burning-ambition/8078s2r"),
      "Karuppu" -> Some("https://www.cinema-city.pl/filmy/karuppu/8203s2r"),
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas" -> Some("https://www.cinema-city.pl/filmy/kolekcja-mamoru-hosody-o-dziewczynie-skaczacej-przez-czas/8068s2r"),
      "Kurozając i świątynia świstaka" -> Some("https://www.cinema-city.pl/filmy/kurozajac-i-swiatynia-swistaka/7921d2r"),
      "La Traviata Verdiego z Arena di Verona" -> Some("https://www.cinema-city.pl/filmy/la-traviata-verdiego-z-arena-di-verona/8130s2r"),
      "Liga Mistrzów UEFA - Finał" -> Some("https://www.cinema-city.pl/filmy/liga-mistrzow-uefa-final/8063o2r"),
      "Michael" -> Some("https://www.cinema-city.pl/filmy/michael/7785s2r"),
      "Milcząca przyjaciółka" -> Some("https://www.cinema-city.pl/filmy/milczaca-przyjaciolka/8143s2r"),
      "Mortal Kombat II" -> Some("https://www.cinema-city.pl/filmy/mortal-kombat-ii/7478s2r"),
      "Mumia: Film Lee Cronina" -> Some("https://www.cinema-city.pl/filmy/mumia-film-lee-cronina/7949s2r"),
      "Ladies Night - Narodziny gwiazdy" -> Some("https://www.cinema-city.pl/filmy/ladies-night-narodziny-gwiazdy/3026s2r1"),
      "Normal" -> Some("https://www.cinema-city.pl/filmy/normal/8129s2r"),
      "Obsesja" -> Some("https://www.cinema-city.pl/filmy/obsesja/8134s2r"),
      "Odrodzony jako galareta. Film: Łzy Morza Lazurowego" -> Some("https://www.cinema-city.pl/filmy/odrodzony-jako-galareta-film-lzy-morza-lazurowego/8076s2r"),
      "Projekt Hail Mary" -> Some("https://www.cinema-city.pl/filmy/projekt-hail-mary/7449s2r"),
      "Przepis na morderstwo" -> Some("https://www.cinema-city.pl/filmy/przepis-na-morderstwo/7933s2r"),
      "Pucio" -> Some("https://www.cinema-city.pl/filmy/pucio/8099d2r"),
      "Romeria" -> Some("https://www.cinema-city.pl/filmy/romeria/7807s2r"),
      "Sabotażysta 5" -> Some("https://www.cinema-city.pl/filmy/sabotazysta-5/8186o2r"),
      "Sprawiedliwość owiec" -> Some("https://www.cinema-city.pl/filmy/sprawiedliwosc-owiec/7956d2r"),
      "Straszny film" -> Some("https://www.cinema-city.pl/filmy/straszny-film/8117s2r"),
      "Super Mario Galaxy Film" -> Some("https://www.cinema-city.pl/filmy/super-mario-galaxy-film/7999d2r"),
      "The Amazing Digital Circus: The Last Act" -> Some("https://www.cinema-city.pl/filmy/the-amazing-digital-circus-the-last-act/8150o2r"),
      "Top Gun 40th Anniversary" -> Some("https://www.cinema-city.pl/filmy/top-gun-40th-anniversary/8091s2r"),
      "Top Gun Maverick" -> Some("https://www.cinema-city.pl/filmy/top-gun-maverick/3639s2r"),
      "Wolność po włosku" -> Some("https://www.cinema-city.pl/filmy/wolnosc-po-wlosku/8002s2r"),
      "Władcy Wszechświata" -> Some("https://www.cinema-city.pl/filmy/wladcy-wszechswiata/7992s2r"),
      "Za duży na bajki 3" -> Some("https://www.cinema-city.pl/filmy/za-duzy-na-bajki-3/7982o2r"),
      "Zabawa w pochowanego 2" -> Some("https://www.cinema-city.pl/filmy/zabawa-w-pochowanego-2/7998s2r")
    ).foreach { case (title, expected) => withClue(s"$title: ")(filmUrls(title) shouldBe expected) }
  }

  // ─── Kinepolis: showtime counts ───────────────────────────────────────────

  it should "return correct showtime count for every film" in {
    val counts = kinepolis.map(m => m.movie.title -> m.showtimes.size).toMap
    counts("2026 TXT MOA CON IN JAPAN: LIVE VIEWING")                      shouldBe 1
    counts("90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona") shouldBe 2
    counts("Athiradi")                                                      shouldBe 3
    counts("Billie Eilish – Hit Me Hard and Soft: The Tour")          shouldBe 55
    counts("Diabeł ubiera się u Prady 2")                                  shouldBe 153
    counts("Drama")                                                         shouldBe 21
    counts("Drzewo magii")                                                  shouldBe 3
    counts("Erupcja")                                                       shouldBe 6
    counts("Gwiezdne Wojny: Mandalorian i Grogu")                           shouldBe 47
    counts("Hopnięci")                                                      shouldBe 5
    counts("Iron Maiden: Burning Ambition")                                 shouldBe 14
    counts("Karuppu")                                                       shouldBe 3
    counts("Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas")    shouldBe 2
    counts("Kurozając i świątynia świstaka")                                shouldBe 30
    counts("La Traviata Verdiego z Arena di Verona")                        shouldBe 2
    counts("Liga Mistrzów UEFA - Finał")                                    shouldBe 1
    counts("Michael")                                                       shouldBe 41
    counts("Milcząca przyjaciółka")                                         shouldBe 11
    counts("Mortal Kombat II")                                              shouldBe 59
    counts("Mumia: Film Lee Cronina")                                       shouldBe 2
    counts("Ladies Night - Narodziny gwiazdy")                                             shouldBe 1
    counts("Normal")                                                        shouldBe 4
    counts("Obsesja")                                                       shouldBe 28
    counts("Odrodzony jako galareta. Film: Łzy Morza Lazurowego")           shouldBe 11
    counts("Projekt Hail Mary")                                             shouldBe 20
    counts("Przepis na morderstwo")                                         shouldBe 11
    counts("Pucio")                                                         shouldBe 7
    counts("Romeria")                                                       shouldBe 7
    counts("Sabotażysta 5")                                                 shouldBe 22
    counts("Sprawiedliwość owiec")                                          shouldBe 31
    counts("Straszny film")                                                 shouldBe 43
    counts("Super Mario Galaxy Film")                                       shouldBe 22
    counts("The Amazing Digital Circus: The Last Act")                      shouldBe 44
    counts("Top Gun 40th Anniversary")                                      shouldBe 24
    counts("Top Gun Maverick")                                              shouldBe 3
    counts("Wolność po włosku")                                             shouldBe 2
    counts("Władcy Wszechświata")                                           shouldBe 21
    counts("Za duży na bajki 3")                                            shouldBe 7
    counts("Zabawa w pochowanego 2")                                        shouldBe 9
  }

  // ─── Kinepolis: full showtime details ────────────────────────────────────

  it should "return exact showtime for Liga Mistrzów UEFA - Finał" in {
    val st = byKinepolis("Liga Mistrzów UEFA - Finał").showtimes
    st.size shouldBe 1
    st shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 5, 30, 17, 45), Some("https://tickets.cinema-city.pl/api/order/1326845?lang=pl"), Some("Sala 6"), List("2D")),
    )
  }

  it should "return exact showtimes for La Traviata Verdiego z Arena di Verona" in {
    val st = byKinepolis("La Traviata Verdiego z Arena di Verona").showtimes
    st.size shouldBe 2
    st shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 5, 13, 18, 0), Some("https://tickets.cinema-city.pl/api/order/1411051?lang=pl"), Some("Sala 3"), List("2D", "NAP")),
      Showtime(LocalDateTime.of(2026, 6,  7, 15, 0), Some("https://tickets.cinema-city.pl/api/order/1411056?lang=pl"), Some("Sala 4"), List("2D", "NAP")),
    )
  }

  it should "extract 2D / 3D / DUB / NAP format tokens on Kinepolis showtimes" in {
    val showtimes = kinepolis.flatMap(_.showtimes)
    showtimes.count(_.format.contains("2D"))  shouldBe 738
    showtimes.count(_.format.contains("3D"))  shouldBe 40
    showtimes.count(_.format.contains("DUB")) shouldBe 166
    showtimes.count(_.format.contains("NAP")) shouldBe 582
  }

  it should "tag Mandalorian i Grogu dubbed and subbed screenings on Kinepolis with DUB / NAP" in {
    // Direct mapping of the cinema-city.pl "FILM Z DUBBINGIEM / FILM Z NAPISAMI" labels:
    // the Mandalorian event has dubbed-lang-pl variants (DUB) and first-subbed-lang-pl variants (NAP).
    val mando = byKinepolis("Gwiezdne Wojny: Mandalorian i Grogu").showtimes
    mando.exists(_.format == List("2D", "DUB")) shouldBe true
    mando.exists(_.format == List("2D", "NAP")) shouldBe true
    mando.exists(_.format == List("3D", "DUB")) shouldBe true
    mando.exists(_.format == List("3D", "NAP")) shouldBe true
    // Every screening carries one of DUB/NAP — Mandalorian is never shown without a language track tag.
    mando.forall(s => s.format.contains("DUB") || s.format.contains("NAP")) shouldBe true
  }

  // ─── Plaza: totals ────────────────────────────────────────────────────────

  "CinemaCityClient.fetch (Plaza)" should "return exactly 35 films from fixture" in {
    plaza.size shouldBe 35
  }

  it should "return 577 showtimes in total" in {
    plaza.flatMap(_.showtimes).size shouldBe 577
  }

  it should "assign CinemaCityPoznanPlaza cinema to all entries" in {
    plaza.map(_.cinema).toSet shouldBe Set(CinemaCityPoznanPlaza)
  }

  // ─── Plaza: title set ─────────────────────────────────────────────────────

  it should "return exactly the expected set of movie titles" in {
    plaza.map(_.movie.title).toSet shouldBe Set(
      "90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona",
      "Billie Eilish – Hit Me Hard and Soft: The Tour",
      "Diabeł ubiera się u Prady 2",
      "Diabeł ubiera się u Prady 2 ukraiński dubbing",
      "Drama",
      "Drzewo magii",
      "Gwiezdne Wojny: Mandalorian i Grogu",
      "Gwiezdne Wojny: Mandalorian i Grogu - ukraiński dubbing",
      "Hopnięci",
      "Iron Maiden: Burning Ambition",
      "Kicia Kocia w podróży",
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas",
      "Kurozając i świątynia świstaka",
      "La Traviata Verdiego z Arena di Verona",
      "Lars jest LOL",
      "Liga Mistrzów UEFA - Finał",
      "Michael",
      "Mortal Kombat II",
      "Mortal Kombat II ukraiński dubbing",
      "Ladies Night - Narodziny gwiazdy",
      "Niesamowite przygody skarpetek 3. Ale ko",
      "Normal",
      "Obsesja",
      "Odrodzony jako galareta. Film: Łzy Morza Lazurowego",
      "Piep*zyć Mickiewicza 3",
      "Projekt Hail Mary",
      "Pucio",
      "Sabotażysta 5",
      "Sprawiedliwość owiec",
      "Straszny film",
      "Super Mario Galaxy Film",
      "The Amazing Digital Circus: The Last Act",
      "Top Gun 40th Anniversary",
      "Top Gun Maverick",
      "Władcy Wszechświata",
    )
  }

  // ─── Plaza: runtimes ──────────────────────────────────────────────────────

  it should "return correct runtime for every film" in {
    val runtimes = plaza.map(m => m.movie.title -> m.movie.runtimeMinutes).toMap
    Seq(
      "90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona" -> Some(92),
      "Billie Eilish – Hit Me Hard and Soft: The Tour" -> Some(114),
      "Diabeł ubiera się u Prady 2" -> Some(119),
      "Diabeł ubiera się u Prady 2 ukraiński dubbing" -> Some(119),
      "Drama" -> Some(106),
      "Drzewo magii" -> Some(110),
      "Gwiezdne Wojny: Mandalorian i Grogu" -> Some(132),
      "Gwiezdne Wojny: Mandalorian i Grogu - ukraiński dubbing" -> Some(132),
      "Hopnięci" -> Some(104),
      "Iron Maiden: Burning Ambition" -> Some(105),
      "Kicia Kocia w podróży" -> Some(45),
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas" -> Some(98),
      "Kurozając i świątynia świstaka" -> Some(88),
      "La Traviata Verdiego z Arena di Verona" -> Some(160),
      "Lars jest LOL" -> Some(89),
      "Liga Mistrzów UEFA - Finał" -> Some(140),
      "Michael" -> Some(127),
      "Mortal Kombat II" -> Some(116),
      "Mortal Kombat II ukraiński dubbing" -> Some(116),
      "Ladies Night - Narodziny gwiazdy" -> Some(135),
      "Niesamowite przygody skarpetek 3. Ale ko" -> Some(55),
      "Normal" -> Some(90),
      "Obsesja" -> Some(109),
      "Odrodzony jako galareta. Film: Łzy Morza Lazurowego" -> Some(105),
      "Piep*zyć Mickiewicza 3" -> Some(89),
      "Projekt Hail Mary" -> Some(156),
      "Pucio" -> Some(45),
      "Sabotażysta 5" -> None,
      "Sprawiedliwość owiec" -> Some(109),
      "Straszny film" -> Some(94),
      "Super Mario Galaxy Film" -> Some(98),
      "The Amazing Digital Circus: The Last Act" -> Some(93),
      "Top Gun 40th Anniversary" -> Some(110),
      "Top Gun Maverick" -> Some(131),
      "Władcy Wszechświata" -> Some(141)
    ).foreach { case (title, expected) => withClue(s"$title: ")(runtimes(title) shouldBe expected) }
  }

  // ─── Plaza: poster URLs ───────────────────────────────────────────────────

  it should "return correct poster URL for every film" in {
    val posters = plaza.map(m => m.movie.title -> m.posterUrl).toMap
    Seq(
      "90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8131S2R.jpg"),
      "Billie Eilish – Hit Me Hard and Soft: The Tour" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7912S2R.jpg"),
      "Diabeł ubiera się u Prady 2" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7795S2R.jpg"),
      "Diabeł ubiera się u Prady 2 ukraiński dubbing" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7795S2R2.jpg"),
      "Drama" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7997S2R.jpg"),
      "Drzewo magii" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8180D2R.jpg"),
      "Gwiezdne Wojny: Mandalorian i Grogu" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7667S2R.jpg"),
      "Gwiezdne Wojny: Mandalorian i Grogu - ukraiński dubbing" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7667S2R3.jpg"),
      "Hopnięci" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7499D2R.jpg"),
      "Iron Maiden: Burning Ambition" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8078S2R.jpg"),
      "Kicia Kocia w podróży" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7975O2R.jpg"),
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8068S2R.jpg"),
      "Kurozając i świątynia świstaka" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7921D2R.jpg"),
      "La Traviata Verdiego z Arena di Verona" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8130S2R.jpg"),
      "Lars jest LOL" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/6547D2R.jpg"),
      "Liga Mistrzów UEFA - Finał" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8063O2R.jpg"),
      "Michael" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7785S2R.jpg"),
      "Mortal Kombat II" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7478S2R.jpg"),
      "Mortal Kombat II ukraiński dubbing" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7478S2R1.jpg"),
      "Ladies Night - Narodziny gwiazdy" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/3026S2R1.jpg"),
      "Niesamowite przygody skarpetek 3. Ale ko" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8188D2R.jpg"),
      "Normal" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8129S2R.jpg"),
      "Obsesja" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8134S2R.jpg"),
      "Odrodzony jako galareta. Film: Łzy Morza Lazurowego" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8076S2R.jpg"),
      "Piep*zyć Mickiewicza 3" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7841O2R.jpg"),
      "Projekt Hail Mary" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7449S2R.jpg"),
      "Pucio" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8099D2R.jpg"),
      "Sabotażysta 5" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8186O2R.jpg"),
      "Sprawiedliwość owiec" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7956D2R.jpg"),
      "Straszny film" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8117S2R.jpg"),
      "Super Mario Galaxy Film" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7999D2R.jpg"),
      "The Amazing Digital Circus: The Last Act" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8150O2R.jpg"),
      "Top Gun 40th Anniversary" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/8091S2R.jpg"),
      "Top Gun Maverick" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/3639S2R.jpg"),
      "Władcy Wszechświata" -> Some("https://www.cinema-city.pl/xmedia-cw/repo/feats/posters/7992S2R.jpg")
    ).foreach { case (title, expected) => withClue(s"$title: ")(posters(title) shouldBe expected) }
  }

  // ─── Plaza: film URLs ─────────────────────────────────────────────────────

  it should "return correct film URL for every film" in {
    val filmUrls = plaza.map(m => m.movie.title -> m.filmUrl).toMap
    Seq(
      "90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona" -> Some("https://www.cinema-city.pl/filmy/90-urodziny-pavarottiego-koncert-gwiazd-z-arena-di-verona/8131s2r"),
      "Billie Eilish – Hit Me Hard and Soft: The Tour" -> Some("https://www.cinema-city.pl/filmy/billie-eilish-hit-me-hard-and-soft-the-tour/7912s2r"),
      "Diabeł ubiera się u Prady 2" -> Some("https://www.cinema-city.pl/filmy/diabel-ubiera-sie-u-prady-2/7795s2r"),
      "Diabeł ubiera się u Prady 2 ukraiński dubbing" -> Some("https://www.cinema-city.pl/filmy/diabel-ubiera-sie-u-prady-2-ukrainski-dubbing/7795s2r2"),
      "Drama" -> Some("https://www.cinema-city.pl/filmy/drama/7997s2r"),
      "Drzewo magii" -> Some("https://www.cinema-city.pl/filmy/drzewo-magii/8180d2r"),
      "Gwiezdne Wojny: Mandalorian i Grogu" -> Some("https://www.cinema-city.pl/filmy/gwiezdne-wojny-mandalorian-i-grogu/7667s2r"),
      "Gwiezdne Wojny: Mandalorian i Grogu - ukraiński dubbing" -> Some("https://www.cinema-city.pl/filmy/gwiezdne-wojny-mandalorian-i-grogu-ukrainski-dubbing/7667s2r3"),
      "Hopnięci" -> Some("https://www.cinema-city.pl/filmy/hopnieci/7499d2r"),
      "Iron Maiden: Burning Ambition" -> Some("https://www.cinema-city.pl/filmy/iron-maiden-burning-ambition/8078s2r"),
      "Kicia Kocia w podróży" -> Some("https://www.cinema-city.pl/filmy/kicia-kocia-w-podrozy/7975o2r"),
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas" -> Some("https://www.cinema-city.pl/filmy/kolekcja-mamoru-hosody-o-dziewczynie-skaczacej-przez-czas/8068s2r"),
      "Kurozając i świątynia świstaka" -> Some("https://www.cinema-city.pl/filmy/kurozajac-i-swiatynia-swistaka/7921d2r"),
      "La Traviata Verdiego z Arena di Verona" -> Some("https://www.cinema-city.pl/filmy/la-traviata-verdiego-z-arena-di-verona/8130s2r"),
      "Lars jest LOL" -> Some("https://www.cinema-city.pl/filmy/lars-jest-lol/6547d2r"),
      "Liga Mistrzów UEFA - Finał" -> Some("https://www.cinema-city.pl/filmy/liga-mistrzow-uefa-final/8063o2r"),
      "Michael" -> Some("https://www.cinema-city.pl/filmy/michael/7785s2r"),
      "Mortal Kombat II" -> Some("https://www.cinema-city.pl/filmy/mortal-kombat-ii/7478s2r"),
      "Mortal Kombat II ukraiński dubbing" -> Some("https://www.cinema-city.pl/filmy/mortal-kombat-ii-ukrainski-dubbing/7478s2r1"),
      "Ladies Night - Narodziny gwiazdy" -> Some("https://www.cinema-city.pl/filmy/ladies-night-narodziny-gwiazdy/3026s2r1"),
      "Niesamowite przygody skarpetek 3. Ale ko" -> Some("https://www.cinema-city.pl/filmy/niesamowite-przygody-skarpetek-3-ale-ko/8188d2r"),
      "Normal" -> Some("https://www.cinema-city.pl/filmy/normal/8129s2r"),
      "Obsesja" -> Some("https://www.cinema-city.pl/filmy/obsesja/8134s2r"),
      "Odrodzony jako galareta. Film: Łzy Morza Lazurowego" -> Some("https://www.cinema-city.pl/filmy/odrodzony-jako-galareta-film-lzy-morza-lazurowego/8076s2r"),
      "Piep*zyć Mickiewicza 3" -> Some("https://www.cinema-city.pl/filmy/piepzyc-mickiewicza-3/7841o2r"),
      "Projekt Hail Mary" -> Some("https://www.cinema-city.pl/filmy/projekt-hail-mary/7449s2r"),
      "Pucio" -> Some("https://www.cinema-city.pl/filmy/pucio/8099d2r"),
      "Sabotażysta 5" -> Some("https://www.cinema-city.pl/filmy/sabotazysta-5/8186o2r"),
      "Sprawiedliwość owiec" -> Some("https://www.cinema-city.pl/filmy/sprawiedliwosc-owiec/7956d2r"),
      "Straszny film" -> Some("https://www.cinema-city.pl/filmy/straszny-film/8117s2r"),
      "Super Mario Galaxy Film" -> Some("https://www.cinema-city.pl/filmy/super-mario-galaxy-film/7999d2r"),
      "The Amazing Digital Circus: The Last Act" -> Some("https://www.cinema-city.pl/filmy/the-amazing-digital-circus-the-last-act/8150o2r"),
      "Top Gun 40th Anniversary" -> Some("https://www.cinema-city.pl/filmy/top-gun-40th-anniversary/8091s2r"),
      "Top Gun Maverick" -> Some("https://www.cinema-city.pl/filmy/top-gun-maverick/3639s2r"),
      "Władcy Wszechświata" -> Some("https://www.cinema-city.pl/filmy/wladcy-wszechswiata/7992s2r")
    ).foreach { case (title, expected) => withClue(s"$title: ")(filmUrls(title) shouldBe expected) }
  }

  // ─── Plaza: showtime counts ───────────────────────────────────────────────

  it should "return correct showtime count for every film" in {
    val counts = plaza.map(m => m.movie.title -> m.showtimes.size).toMap
    counts("90. urodziny Pavarottiego - Koncert gwiazd z Arena di Verona") shouldBe 2
    counts("Billie Eilish – Hit Me Hard and Soft: The Tour")          shouldBe 38
    counts("Diabeł ubiera się u Prady 2")                                  shouldBe 107
    counts("Diabeł ubiera się u Prady 2 ukraiński dubbing")                shouldBe 11
    counts("Drama")                                                         shouldBe 10
    counts("Drzewo magii")                                                  shouldBe 4
    counts("Gwiezdne Wojny: Mandalorian i Grogu")                           shouldBe 50
    counts("Gwiezdne Wojny: Mandalorian i Grogu - ukraiński dubbing")       shouldBe 3
    counts("Hopnięci")                                                      shouldBe 1
    counts("Iron Maiden: Burning Ambition")                                 shouldBe 7
    counts("Kicia Kocia w podróży")                                         shouldBe 2
    counts("Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas")    shouldBe 2
    counts("Kurozając i świątynia świstaka")                                shouldBe 29
    counts("La Traviata Verdiego z Arena di Verona")                        shouldBe 2
    counts("Lars jest LOL")                                                 shouldBe 1
    counts("Liga Mistrzów UEFA - Finał")                                    shouldBe 1
    counts("Michael")                                                       shouldBe 29
    counts("Mortal Kombat II")                                              shouldBe 80
    counts("Mortal Kombat II ukraiński dubbing")                            shouldBe 9
    counts("Ladies Night - Narodziny gwiazdy")                                             shouldBe 1
    counts("Niesamowite przygody skarpetek 3. Ale ko")                      shouldBe 1
    counts("Normal")                                                        shouldBe 9
    counts("Obsesja")                                                       shouldBe 14
    counts("Odrodzony jako galareta. Film: Łzy Morza Lazurowego")           shouldBe 2
    counts("Piep*zyć Mickiewicza 3")                                        shouldBe 1
    counts("Projekt Hail Mary")                                             shouldBe 11
    counts("Pucio")                                                         shouldBe 8
    counts("Sabotażysta 5")                                                 shouldBe 8
    counts("Sprawiedliwość owiec")                                          shouldBe 31
    counts("Straszny film")                                                 shouldBe 20
    counts("Super Mario Galaxy Film")                                       shouldBe 25
    counts("The Amazing Digital Circus: The Last Act")                      shouldBe 22
    counts("Top Gun 40th Anniversary")                                      shouldBe 12
    counts("Top Gun Maverick")                                              shouldBe 6
    counts("Władcy Wszechświata")                                           shouldBe 18
  }

  // ─── Plaza: full showtime details ─────────────────────────────────────────

  it should "return exact showtime for Liga Mistrzów UEFA - Finał" in {
    val st = byPlaza("Liga Mistrzów UEFA - Finał").showtimes
    st.size shouldBe 1
    st shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 5, 30, 17, 45), Some("https://tickets.cinema-city.pl/api/order/1326767?lang=pl"), Some("Sala 3"), List("2D")),
    )
  }

  it should "return exact showtime for Lars jest LOL" in {
    val st = byPlaza("Lars jest LOL").showtimes
    st.size shouldBe 1
    st shouldBe Seq(
      Showtime(LocalDateTime.of(2026, 5, 13, 10, 0), Some("https://tickets.cinema-city.pl/api/order/1437816?lang=pl"), Some("Sala 2"), List("2D", "DUB")),
    )
  }

  it should "extract 2D / 3D / IMAX / DUB / NAP format combinations on Plaza showtimes" in {
    val formats = plaza.flatMap(_.showtimes).groupBy(_.format).view.mapValues(_.size).toMap
    formats(List("2D", "NAP"))         shouldBe 304
    formats(List("2D", "DUB"))         shouldBe 170
    formats(List("IMAX", "2D", "NAP")) shouldBe 49
    formats(List("3D", "NAP"))         shouldBe 24
    formats(List("IMAX", "3D", "NAP")) shouldBe 11
    formats(List("2D"))                shouldBe 10  // original-lang-pl: no DUB/NAP tag
    formats(List("IMAX", "3D", "DUB")) shouldBe 6
    formats(List("3D", "DUB"))         shouldBe 3
  }

  // ─── normalizeAuditorium ──────────────────────────────────────────────────

  "CinemaCityClient.normalizeAuditorium" should "fix Kinepolis-truncated names to 'Sala N'" in {
    // Kinepolis' `auditorium` field gets truncated to 5 chars without a space:
    // `Sala1`..`Sala9` for single-digit, `Sal10`..`Sal18` for two-digit rooms.
    (1 to 9).foreach { n => CinemaCityClient.normalizeAuditorium(s"Sala$n") shouldBe s"Sala $n" }
    (10 to 18).foreach { n => CinemaCityClient.normalizeAuditorium(s"Sal$n") shouldBe s"Sala $n" }
  }

  it should "pass through well-formed Plaza names" in {
    CinemaCityClient.normalizeAuditorium("Sala 1")    shouldBe "Sala 1"
    CinemaCityClient.normalizeAuditorium("Sala 9")    shouldBe "Sala 9"
    CinemaCityClient.normalizeAuditorium("Sala IMAX") shouldBe "Sala IMAX"
  }

  it should "leave unrecognised values alone" in {
    CinemaCityClient.normalizeAuditorium("IMAX")    shouldBe "IMAX"
    CinemaCityClient.normalizeAuditorium("VIP")     shouldBe "VIP"
    CinemaCityClient.normalizeAuditorium("Sala 4D") shouldBe "Sala 4D"
  }

  // ─── cleanTitle: strip event/cycle decoration ─────────────────────────────
  //
  // The strip lets a decorated screening merge onto — and enrich off — the
  // same clean title as the regular run. Drop it and the matching assertion
  // fails, exactly as it would have before the strip was added.

  "CinemaCityClient.cleanTitle" should "strip the ' - powrót do kin' re-release suffix" in {
    CinemaCityClient.cleanTitle("Top Gun - powrót do kin", titleNormalizer) shouldBe "Top Gun"
  }

  // The "Ladies Night - " and "Kolekcja Mamoru Hosody: " banners are no longer
  // stripped at the client level — they're GLOBAL, query-only rules now
  // (ExtraTitleRules xtra-pp-ladies-night / xtra-pp-mamoru-hosody), so the
  // decorated screening keeps its own row instead of folding into the base film.
  // cleanTitle leaves them intact; the query-strip is asserted in ExtraTitleRulesSpec.
  it should "leave the now-global Ladies Night / Mamoru Hosody banners intact" in {
    CinemaCityClient.cleanTitle("Ladies Night - Narodziny gwiazdy", titleNormalizer) shouldBe "Ladies Night - Narodziny gwiazdy"
    CinemaCityClient.cleanTitle("Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas", titleNormalizer) shouldBe
      "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas"
  }

  it should "leave an undecorated title untouched" in {
    CinemaCityClient.cleanTitle("Diabeł ubiera się u Prady 2", titleNormalizer) shouldBe "Diabeł ubiera się u Prady 2"
  }

  // ─── cleanTitle: strip trailing screen-format / version tags ──────────────
  //
  // Cinema City's `film.name` repeats the screening's format/version as a
  // trailing tag even though the same tokens already ride each Showtime.format.
  // Strip them so the format-decorated entry collapses onto the plain film.

  it should "strip a trailing '3D IMAX' screen-format tag" in {
    CinemaCityClient.cleanTitle("Afrykanska Przygoda 3D IMAX", titleNormalizer) shouldBe "Afrykanska Przygoda"
  }

  it should "strip a trailing '(lektor)' version tag" in {
    CinemaCityClient.cleanTitle("500 mil (lektor)", titleNormalizer) shouldBe "500 mil"
  }

  it should "NOT mistake a trailing numeral for a 2D/3D tag" in {
    CinemaCityClient.cleanTitle("Minecraft: Film 2", titleNormalizer) shouldBe "Minecraft: Film 2"
  }

  it should "leave a foreign-language dub variant whole (no dangling 'ukraiński')" in {
    CinemaCityClient.cleanTitle("Odyseja ukraiński dubbing", titleNormalizer) shouldBe "Odyseja ukraiński dubbing"
  }
}
