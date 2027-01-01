package clients.enrichment


import models.{ImdbId, TmdbId}
import clients.HttpTmdbClient
import org.scalatest.flatspec.AnyFlatSpec
import clients.tools.{FixtureFile, PatchedHttpFetch}
import org.scalatest.matchers.should.Matchers
import services.corpus.MovieService
import services.enrichment.SiteRatingsOf
import services.movies.SingleCountryNormalizer.titleNormalizer
import ratchets.testsupport.ThePoint.thePoint

class MovieServiceSpec extends AnyFlatSpec with Matchers {

  // `normalize` is the stable documentId rule — it delegates to
  // `TitleNormalizer.sanitize`, which applies Arabic→Roman, strips display
  // decoration (anniversary, Cykl, wersja), folds " & " → " i " and the
  // "Gwiezdne Wojny:" prefix, then collapses every non-alphanumeric char.
  // Output is lowercased, diacritic-stripped, Polish ł → l, and contains no
  // whitespace or punctuation.

  /** A movie service over an empty cache, reading TMDB through `fetch`. */
  private def serviceOver(fetch: tools.HttpFetch): MovieService =
    new MovieService(services.movies.HydratedMovieCache.over(new services.movies.InMemoryMovieRepository(normalizer = titleNormalizer)), new services.events.InProcessEventBus(),
      new HttpTmdbClient(fetch, apiKey = Some(settings.TmdbApiKey("test-key")), bodies = new _root_.tools.JsonBodies), freshness = new services.freshness.InMemoryFreshnessStore, clock = _root_.tools.SpecClock.Pinned)

  "normalize" should "lowercase the input and remove whitespace/punctuation" in {
    titleNormalizer.sanitize("Drzewo Magii") shouldBe "drzewomagii"
  }

  it should "strip Polish diacritics so two spellings hit the same key" in {
    titleNormalizer.sanitize("Łzy Morza")    shouldBe "lzymorza"
    titleNormalizer.sanitize("Łzy Morza")    shouldBe titleNormalizer.sanitize("lzy morza")
    titleNormalizer.sanitize("Diabeł")       shouldBe "diabel"
    titleNormalizer.sanitize("Sprawiedliwość owiec") shouldBe "sprawiedliwoscowiec"
  }

  it should "collapse runs of whitespace and trim" in {
    titleNormalizer.sanitize("  Drzewo   Magii  ") shouldBe "drzewomagii"
  }

  it should "preserve Cyrillic letters but drop the Cyrillic-side whitespace, keying the numeral in Arabic" in {
    // Non-Latin scripts keep their letters (so the row's documentId isn't empty);
    // the Arabic '2' is kept as Arabic (Roman folds onto it, not the reverse).
    titleNormalizer.sanitize("ДИЯВОЛ НОСИТЬ ПРАДА 2") shouldBe "дияволноситьпрада2"
  }

  it should "fold colon/space punctuation differences to the same key" in {
    // This is what gives "Prady 2" and "Prady II" the same documentId: the Roman
    // form folds onto the Arabic one, so the key matches the spelling cinemas use.
    titleNormalizer.sanitize("Top Gun Maverick")  shouldBe "topgunmaverick"
    titleNormalizer.sanitize("Top Gun: Maverick") shouldBe "topgunmaverick"
    titleNormalizer.sanitize("Mortal Kombat 2")   shouldBe "mortalkombat2"
    titleNormalizer.sanitize("Mortal Kombat II")  shouldBe "mortalkombat2"
  }

  it should "fold the '& vs i' / 'Gwiezdne Wojny:' display-merge rules into the key" in {
    val k1 = titleNormalizer.sanitize("Mandalorian & Grogu")
    val k2 = titleNormalizer.sanitize("Mandalorian i Grogu")
    val k3 = titleNormalizer.sanitize("Gwiezdne Wojny: Mandalorian i Grogu")
    k1 shouldBe k2
    k2 shouldBe k3
  }

  // ── Cross-variant lookups via the stable documentId ──────────────────────────
  //
  // Phase 2.3 made the documentId corpus-independent and aggressive enough that
  // every variant of a film resolves to the same key. The variant-tolerant
  // `getForMerge` fallback that existed in phase 1 is no longer necessary —
  // a plain `get` with any variant finds the row.

  import services.movies.{InMemoryMovieRepository, HydratedMovieCache}
  import services.events.InProcessEventBus
  import models.{MovieRecord, Source, SourceData, Tmdb}

  private def service(seed: (String, Option[Int], MovieRecord)*): MovieService = {
    val cache = HydratedMovieCache.over(new InMemoryMovieRepository(seed, normalizer = titleNormalizer))
    new MovieService(cache, new InProcessEventBus(), SiteRatingsOf.noTmdb, freshness = new services.freshness.InMemoryFreshnessStore, clock = _root_.tools.SpecClock.Pinned)
  }

  // The debug tooling reads the corpus through the service: a lookup by title and year, the whole snapshot, and a
  // reload from the repository that reports how many rows it loaded.
  "a service over a corpus" should "look a film up, snapshot every row, and reload them all" in {
    val dune   = MovieRecord(tmdbId = Some(TmdbId(438631)))
    val wicked = MovieRecord(tmdbId = Some(TmdbId(402431)))
    val svc    = service(("Dune", Some(2021), dune), ("Wicked", Some(2024), wicked))
    svc.get("Dune", Some(2021)) shouldBe Some(dune)
    svc.get("Dune", Some(1984)) shouldBe None
    svc.snapshot().map(_.record.tmdbId) should contain theSameElementsAs Seq(dune.tmdbId, wicked.tmdbId)
    svc.rehydrate() shouldBe 2
  }

  // The projection fetches a film's TMDB details once — while its record lacks them. A 5xx on the
  // film's `external_ids` used to be read as "no IMDb id": the details landed without one, so the
  // record never lacked them again, and the film stayed unrated after any TMDB blip.
  "withFilmDetails" should "apply nothing while TMDB fails to answer the film's ids, so the next projection asks again" in {
    val failing = new java.util.concurrent.atomic.AtomicBoolean(true)
    val fixture = new clients.tools.FakeHttpFetch("08-06-2026")
    val fetch = new PatchedHttpFetch(fixture)({
      case url if failing.get && url.contains("/external_ids") => throw new tools.HttpStatusException(503, "GET", url, retryAfter = None)
    })
    val svc = serviceOver(fetch)
    svc.withFilmDetails(MovieRecord(), TmdbId(1018)) shouldBe None
    failing.set(false)
    thePoint {
      svc.withFilmDetails(MovieRecord(), TmdbId(1018)).flatMap(_.imdbId) shouldBe Some(ImdbId("tt0166924"))
    }
  }

  // TMDB keeps a runtime per translation: "Once Upon a Time in America" is 229 minutes in pl-PL — the cut Polish cinemas
  // screen — and 139 (the US theatrical cut) in en-US. A Polish deployment's TMDB slot shows its own market's.
  it should "carry the runtime of the deployment language's translation, not English's" in {
    def recorded(name: String) = FixtureFile.resource(s"fixtures/tmdb/$name")
    val fetch = tools.RoutingHttpFetch.getOnly(Map(
      "/movie/311/external_ids"     -> """{"imdb_id":"tt0087843"}""",
      "/movie/311/images"           -> """{"posters":[]}""",
      "/movie/311?language=pl-PL"   -> recorded("movie_311_pl.json"),
      "/movie/311?language=en-US"   -> recorded("movie_311_en.json")))
    val svc = serviceOver(fetch)
    svc.withFilmDetails(MovieRecord(), TmdbId(311)).flatMap(_.runtimeMinutes) shouldBe Some(229)
  }

  // A re-resolve whose answer lacks a field keeps the slot's own -- but its LOCALIZED text (title, synopsis, countries,
  // genres, poster) only when the slot was fetched in the language asked now: a slot in another language is the very
  // text the re-resolve came to replace. Language-neutral fields carry over either way.
  it should "carry the slot's localized text over an answer lacking it only when the slot is in the language asked now" in {
    val fetch = tools.RoutingHttpFetch.getOnly(Map(
      "/movie/311/external_ids"   -> """{"imdb_id":"tt0087843"}""",
      "/movie/311/images"         -> """{"posters":[]}""",
      "/movie/311?language=pl-PL" -> """{"id":311}""",
      "/movie/311?language=en-US" -> """{"id":311}"""))
    val svc = serviceOver(fetch)
    def slotIn(language: String) = SourceData(title = Some("Dawno temu w Ameryce"), originalTitle = Some("Once Upon a Time in America"),
      synopsis = Some("Opis"), cast = Seq("Robert De Niro"), director = Seq("Sergio Leone"), runtimeMinutes = Some(229),
      releaseYear = Some(1984), countries = Seq("USA"), genres = Seq("Dramat"), posterUrl = Some("https://img/p.jpg"),
      ageRating = Some("16"), language = Some(language))
    def resolvedOver(language: String) =
      svc.withFilmDetails(MovieRecord(tmdbId = Some(TmdbId(311)), data = Map[Source, SourceData](Tmdb -> slotIn(language))), TmdbId(311)).get.data(Tmdb)
    resolvedOver("pl-PL").copy(englishTitle = None, titleSearches = Nil) shouldBe slotIn("pl-PL")
    resolvedOver("en-US").copy(englishTitle = None, titleSearches = Nil) shouldBe
      slotIn("pl-PL").copy(title = None, synopsis = None, countries = Nil, genres = Nil, posterUrl = None)
  }

  private val pradyEnrichment = MovieRecord(
    imdbId        = Some(ImdbId("tt33612209")),
    imdbRating    = Some(6.7),
    metascore     = Some(62),
    tmdbId        = Some(TmdbId(1314481)),
    data          = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("The Devil Wears Prada 2")))
  )

  // Regression: cinemas report "Diabeł ubiera się u Prady 2" with an Arabic
  // numeral; merged display title goes through Arabic→Roman → "Prady II".
  // Under the new documentId rule both produce the same key, so `get` works
  // regardless of which form is asked for.
  "get" should "find a row regardless of Arabic vs Roman variant of the title" in {
    val s = service(("Diabeł ubiera się u Prady 2", Some(2026), pradyEnrichment))
    s.get("Diabeł ubiera się u Prady II", Some(2026)).flatMap(_.imdbId) shouldBe Some(ImdbId("tt33612209"))
    s.get("Diabeł ubiera się u Prady 2",  Some(2026)).flatMap(_.imdbId) shouldBe Some(ImdbId("tt33612209"))
  }

  it should "find a row regardless of colon-or-not punctuation" in {
    val s = service(("Top Gun Maverick", Some(2022), pradyEnrichment.copy(imdbId = Some(ImdbId("tt1745960")))))
    s.get("Top Gun: Maverick", Some(2022)).flatMap(_.imdbId) shouldBe Some(ImdbId("tt1745960"))
    s.get("Top Gun Maverick",  Some(2022)).flatMap(_.imdbId) shouldBe Some(ImdbId("tt1745960"))
  }

  "apiQuery" should "strip a Kino Apollo Cykl prefix with straight quotes" in {
    titleNormalizer.apiQuery("""Cykl "Kultowa klasyka" - Zawieście czerwone latarnie""") shouldBe
      "Zawieście czerwone latarnie"
  }

  it should "strip a Cykl prefix with Polish curly quotes" in {
    titleNormalizer.apiQuery("""Cykl „Wajda: re-wizje" - Człowiek z marmuru / Man of Marble (1977)""") shouldBe
      "Człowiek z marmuru"
  }

  it should "strip a bilingual ' / English Title (year)' suffix" in {
    titleNormalizer.apiQuery("Bez znieczulenia / Rough Treatment (1978)") shouldBe "Bez znieczulenia"
  }

  it should "strip a 'z autorską narracją <person>' narration-event suffix (en-dash or bare)" in {
    // A live-narrated special screening: the suffix must not reach TMDB, or the row
    // resolves order-dependently (only when a sibling cinema's bare-title hint had
    // already merged in) — the Klątwa doliny węży split.
    titleNormalizer.apiQuery("Klątwa doliny węży – z autorską narracją Łony") shouldBe "Klątwa doliny węży"
    titleNormalizer.apiQuery("\"Klątwa doliny węży\" z autorską narracją Łony") shouldBe "\"Klątwa doliny węży\""
  }

  it should "strip a 'z prelekcją' lecture-event suffix" in {
    titleNormalizer.apiQuery("Człowiek z marmuru z prelekcją filmoznawcy") shouldBe "Człowiek z marmuru"
  }

  it should "strip a ' + prelekcja…' event suffix for upstream lookups" in {
    // The "+ <event>" suffix marks a screening with an associated event (a
    // lecture + meeting). The display row keeps it (sanitize keeps the suffix)
    // so it stays its own card, but the external-API query drops it so both
    // rows enrich off the same base title. See TitleNormalizerSpec for the rationale.
    titleNormalizer.apiQuery("Znaki Pana Śliwki + prelekcja i spotkanie z Damianem Dudkiem") shouldBe
      "Znaki Pana Śliwki"
  }

  // Regression: the previous `\s+\+\s+.+$` pattern truncated mathematical
  // titles to before the first `+`, so "Orwell: 2 + 2 = 5" became "Orwell: 2"
  // and TMDB found a different film. Require a letter after the `+`.
  it should "leave 'Orwell: 2 + 2 = 5' intact (the + is part of the title, not an event suffix)" in {
    titleNormalizer.apiQuery("Orwell: 2 + 2 = 5") shouldBe "Orwell: 2 + 2 = 5"
  }

  it should "leave clean titles untouched" in {
    titleNormalizer.apiQuery("Drzewo Magii") shouldBe "Drzewo Magii"
    titleNormalizer.apiQuery("Mortal Kombat II") shouldBe "Mortal Kombat II"
  }

  it should "leave dashes inside the title alone (e.g. 're-wizje' inside the cycle name)" in {
    // The Cykl regex requires spaces around the dash separator, so a dash
    // inside the cycle name's quoted text doesn't trigger an early cut.
    titleNormalizer.apiQuery("""Cykl „Wajda: re-wizje" - Brzezina / The Birch Wood (1970)""") shouldBe
      "Brzezina"
  }

  // ── Anniversary / rerelease decoration ───────────────────────────────────
  //
  // Cinemas dress up rereleases with anniversary markers ("Top Gun 40th
  // Anniversary", "Kosmiczny mecz. 30. Rocznica"). TMDB only indexes them
  // under the original film, so we strip the decoration for the lookup key.

  it should "strip an English anniversary suffix" in {
    titleNormalizer.apiQuery("Top Gun 40th Anniversary") shouldBe "Top Gun"
  }

  it should "strip a Polish 'rocznica' suffix with a pipe separator" in {
    titleNormalizer.apiQuery("Top gun | 40 rocznica") shouldBe "Top gun"
  }

  it should "strip a Polish 'Rocznica' suffix with dot separators" in {
    titleNormalizer.apiQuery("Kosmiczny mecz. 30. Rocznica") shouldBe "Kosmiczny mecz"
  }

  it should "leave a standalone 'Rocznica' title untouched (it's a real Polish film)" in {
    titleNormalizer.apiQuery("Rocznica") shouldBe "Rocznica"
  }

  it should "leave 'Top Gun: Maverick' untouched (it's a sequel, not an anniversary)" in {
    titleNormalizer.apiQuery("Top Gun: Maverick") shouldBe "Top Gun: Maverick"
  }

  // ── Restoration / remaster decoration ─────────────────────────────────────

  it should "strip a Polish remaster suffix with a period separator" in {
    titleNormalizer.apiQuery("Rejs. Wersja zremasterowana") shouldBe "Rejs"
    // For the real Multikino 'Żywot Briana' rows the studio-attribution rule
    // (xtra-zywot-briana-monty-suffix) folds the query further to the bare film
    // (TMDB 583, unique), so apiQuery resolves the whole decorated title at once.
    titleNormalizer.apiQuery("Żywot Briana Grupy Monty Pythona. Wersja zremasterowana") shouldBe
      "Żywot Briana"
  }

  it should "strip a Polish 'wersja oryginalna' suffix with an en-dash separator" in {
    titleNormalizer.apiQuery("Moulin Rouge! – wersja oryginalna") shouldBe "Moulin Rouge!"
    titleNormalizer.apiQuery("Romeo i Julia – wersja oryginalna") shouldBe "Romeo i Julia"
  }

  it should "strip a hypothetical English '4K Restored' suffix" in {
    titleNormalizer.apiQuery("Drama 4K Restored")   shouldBe "Drama"
    titleNormalizer.apiQuery("Blade Runner 4K Remaster") shouldBe "Blade Runner"
  }

  it should "leave 'X-Men 2' / 'Mortal Kombat II' untouched (numeric sequels, not anniversaries)" in {
    titleNormalizer.apiQuery("X-Men 2")           shouldBe "X-Men 2"
    titleNormalizer.apiQuery("Mortal Kombat II")  shouldBe "Mortal Kombat II"
  }
}
