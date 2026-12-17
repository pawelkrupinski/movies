package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/**
 * `MovieRecord.synopsis` — longest non-empty blurb across sources, with URL
 * tokens stripped. A cinema editor can paste a "watch on YouTube" link into
 * the synopsis block of their detail page; the scraper's `.text` read then
 * folds the bare URL into the blurb (confirmed in prod for Orły Republiki,
 * whose Stacja Falenica synopsis — the longest of 19 sources — led with the
 * distributor's YouTube link). Surfacing that raw URL reads badly AND — being
 * one unbreakable token — overflows the flex column on the film-detail page,
 * shoving the synopsis below the poster. Cleaning at this single read boundary
 * fixes the web detail page, the `/api/details` mobile payload and the social
 * card preview at once, without re-scraping the stored value.
 */
class MovieRecordSynopsisSpec extends AnyFlatSpec with Matchers {

  "synopsis" should "strip a leading YouTube URL folded into the blurb" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        StacjaFalenica -> SourceData(synopsis = Some(
          "https://www.youtube.com/watch?v=ERysio3sHjw&embeds_referring_euri=https%3A%2F%2Faurorafilms.pl%2F " +
            "Nowy film laureata Złotej Palmy George Fahmy to największa produkcja."))
      )
    )
    thePoint {
      record.synopsis shouldBe Some("Nowy film laureata Złotej Palmy George Fahmy to największa produkcja.")
    }
  }

  it should "pick the longest blurb after URLs are stripped, not before" in {
    // The Falenica blurb is the longest only because of the prepended URL; once
    // cleaned, the genuine TMDB synopsis is longer and should win.
    val record = MovieRecord(
      data = Map[Source, SourceData](
        StacjaFalenica -> SourceData(synopsis = Some("https://www.youtube.com/watch?v=ERysio3sHjw Krótki opis.")),
        Tmdb           -> SourceData(synopsis = Some("Znacznie dłuższy i pełniejszy opis filmu bez żadnego linku."))
      )
    )
    thePoint {
      record.synopsis shouldBe Some("Znacznie dłuższy i pełniejszy opis filmu bez żadnego linku.")
    }
  }

  it should "drop a source whose synopsis is nothing but a URL" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        StacjaFalenica -> SourceData(synopsis = Some("https://www.youtube.com/watch?v=ERysio3sHjw")),
        Tmdb           -> SourceData(synopsis = Some("Prawdziwy opis."))
      )
    )
    thePoint {
      record.synopsis shouldBe Some("Prawdziwy opis.")
    }
  }

  it should "leave a URL-free synopsis unchanged" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](Tmdb -> SourceData(synopsis = Some("Zwykły opis filmu.")))
    )
    thePoint {
      record.synopsis shouldBe Some("Zwykły opis filmu.")
    }
  }

  it should "be None when no source carries a synopsis" in {
    thePoint {
      MovieRecord(data = Map[Source, SourceData](Tmdb -> SourceData(title = Some("X")))).synopsis shouldBe None
    }
  }

  // ── Retained synopses (sticky after a cinema drops the film) ───────────────
  // When a cinema stops listing a film its live slot is pruned, but its synopsis
  // is kept in `retainedSynopses` so the displayed (longest-wins) synopsis stays
  // sticky — the best blurb we ever had keeps showing.

  it should "still surface a retained synopsis once its live slot is gone" in {
    // Multikino (which had the longest blurb) dropped the film: no live slot,
    // only the retained copy survives. Helios is still live with a short one.
    val record = MovieRecord(
      data             = Map[Source, SourceData](Helios -> SourceData(synopsis = Some("Krótki opis."))),
      retainedSynopses = Map[Source, String](Multikino -> "Znacznie dłuższy, pełniejszy opis filmu zachowany po reapie.")
    )
    thePoint {
      record.synopsis shouldBe Some("Znacznie dłuższy, pełniejszy opis filmu zachowany po reapie.")
    }
  }

  it should "prefer a longer live synopsis over a shorter retained one" in {
    val record = MovieRecord(
      data             = Map[Source, SourceData](Tmdb -> SourceData(synopsis = Some("Aktualny, dłuższy opis filmu z TMDB."))),
      retainedSynopses = Map[Source, String](Helios -> "Stary, krótszy.")
    )
    thePoint {
      record.synopsis shouldBe Some("Aktualny, dłuższy opis filmu z TMDB.")
    }
  }

  it should "strip URLs from retained synopses too" in {
    val record = MovieRecord(
      data             = Map[Source, SourceData](),
      retainedSynopses = Map[Source, String](StacjaFalenica -> "https://youtu.be/x Zachowany opis bez linku.")
    )
    thePoint {
      record.synopsis shouldBe Some("Zachowany opis bez linku.")
    }
  }

  // ── CMS-duplicated blurbs (a cinema pastes the synopsis N× into one field) ──
  // Confirmed in prod for "Ojczyzna": Kino Piast (Bilety24) shipped the blurb 9×
  // glued together, which — being the longest "source" — won longest-wins and
  // rendered nine times on the detail page.

  it should "collapse a synopsis a single source duplicated N times" in {
    val unit = "Pełny opis filmu w jednym sensownym zdaniu."
    val record = MovieRecord(
      data = Map[Source, SourceData](Helios -> SourceData(synopsis = Some(unit * 9)))
    )
    thePoint {
      record.synopsis shouldBe Some(unit)
    }
  }

  it should "not let a repetition-inflated synopsis beat a genuinely longer one" in {
    // The repeated blurb is RAW-longer (23×8 = 184) than the genuine one (~84),
    // so before collapsing-before-ranking it would win and render eight times.
    val short = "Krótki, lecz powtórzony. "
    val long  = "Znacznie dłuższy, prawdziwy i pełny opis filmu bez żadnych powtórzeń, który powinien wygrać."
    val record = MovieRecord(
      data = Map[Source, SourceData](
        Helios -> SourceData(synopsis = Some(short * 8)),
        Tmdb   -> SourceData(synopsis = Some(long))
      )
    )
    thePoint {
      record.synopsis shouldBe Some(long)
    }
  }

  // ── Paragraphed blurbs beat single-block ones ──────────────────────────────
  // A synopsis split into paragraphs (cinema pages emit `\n`/`\n\n` breaks)
  // reads far better than an unbroken wall of text, so prefer it even when a
  // single-block source is marginally longer. Length only decides among
  // candidates that tie on whether they carry a paragraph break.

  it should "prefer a paragraphed synopsis over a longer single-block one" in {
    val paragraphed = "Pierwszy akapit opisu filmu.\n\nDrugi akapit z dalszą częścią fabuły."
    val singleBlock = "Jeden długi, nieprzerwany blok tekstu bez żadnego podziału na akapity, a do tego jeszcze trochę więcej słów."
    singleBlock.length should be > paragraphed.length
    val record = MovieRecord(
      data = Map[Source, SourceData](
        Tmdb   -> SourceData(synopsis = Some(singleBlock)),
        Helios -> SourceData(synopsis = Some(paragraphed))
      )
    )
    thePoint {
      record.synopsis shouldBe Some(paragraphed)
    }
  }

  it should "pick the longest among several paragraphed synopses" in {
    val shorter = "Akapit jeden.\n\nAkapit dwa."
    val longer  = "Akapit pierwszy z opisem.\n\nAkapit drugi z dalszym ciągiem fabuły filmu."
    val record = MovieRecord(
      data = Map[Source, SourceData](
        Helios -> SourceData(synopsis = Some(shorter)),
        Tmdb   -> SourceData(synopsis = Some(longer))
      )
    )
    thePoint {
      record.synopsis shouldBe Some(longer)
    }
  }

  // ── City-scoped synopsis (`synopsisForCity`) ───────────────────────────────
  // The displayed blurb is chosen among only the cinemas screening the film IN
  // the city being viewed, plus the city-independent TMDB/IMDb. A cinema in
  // another city never contributes — even when its blurb is the global longest.

  // `Helios` is a Poznań venue; `HeliosMagnolia` a Wrocław one (see Cinema.byCity).
  it should "prefer an in-city cinema blurb over a longer one from another city" in {
    val poznan   = "Poznański krótki opis."
    val wroclaw  = "Wrocławski znacznie dłuższy i pełniejszy opis filmu, który globalnie by wygrał."
    val record = MovieRecord(
      data = Map[Source, SourceData](
        Helios         -> SourceData(synopsis = Some(poznan)),
        HeliosMagnolia -> SourceData(synopsis = Some(wroclaw))
      )
    )
    thePoint {
      record.synopsis                     shouldBe Some(wroclaw) // global still picks the longest
      record.synopsisForCity(Poznan)      shouldBe Some(poznan)  // …but Poznań sees its own
      record.synopsisForCity(Wroclaw)     shouldBe Some(wroclaw)
    }
  }

  it should "fall back to TMDB in a city whose cinemas carry no blurb, never another city's" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        HeliosMagnolia -> SourceData(synopsis = Some("Wrocławski opis kina.")),
        Tmdb           -> SourceData(synopsis = Some("Opis z TMDB."))
      )
    )
    // Poznań has no cinema blurb of its own here → TMDB, NOT the Wrocław cinema.
    thePoint {
      record.synopsisForCity(Poznan) shouldBe Some("Opis z TMDB.")
    }
  }

  it should "expose the city-independent (TMDB/IMDb-only) fallback via synopsisNonCinema" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        HeliosMagnolia -> SourceData(synopsis = Some("Dłuższy wrocławski opis kina, dłuższy niż TMDB.")),
        Tmdb           -> SourceData(synopsis = Some("Opis z TMDB."))
      )
    )
    thePoint {
      record.synopsis           shouldBe Some("Dłuższy wrocławski opis kina, dłuższy niż TMDB.") // global incl. cinema
      record.synopsisNonCinema  shouldBe Some("Opis z TMDB.")                                     // cinema excluded
    }
  }

  /** A film Cinema City describes chain-wide and screens in Poznań alone, TMDB's blurb shorter than the chain's. */
  private val chainBlurbInPoznan = MovieRecord(
    data = Map[Source, SourceData](
      CinemaCityChain       -> SourceData(synopsis = Some("Opis z sieci Cinema City.")),
      CinemaCityPoznanPlaza -> SourceData(), // the Poznań venue screening this film
      Tmdb                  -> SourceData(synopsis = Some("Krótki TMDB."))
    )
  )

  // Cinema City fetches a film's detail ONCE chain-wide into the synthetic
  // `CinemaCityChain` slot (which belongs to no city); a per-city merge admits
  // it only where a Cinema City venue is actually screening the film.
  it should "admit the Cinema City chain blurb only in cities its venues screen in" in {
    val record = chainBlurbInPoznan
    thePoint {
      record.synopsisForCity(Poznan)  shouldBe Some("Opis z sieci Cinema City.") // CC venue here → chain applies
      record.synopsisForCity(Wroclaw) shouldBe Some("Krótki TMDB.")              // no CC venue here → chain excluded
    }
  }

  // Cineworld UK files its detail the same way, into `CineworldChain` (`CineworldClient.detailTarget`),
  // and 187 of the UK's films carried a blurb there on 2026-10-18 that no city ever showed: the
  // chain had no member venues, so its slot applied nowhere.
  it should "admit the Cineworld chain blurb in the UK cities its venues screen in, and only there" in {
    val leeds  = Country.UnitedKingdom.bySlug(CitySlug("leeds"))
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CineworldChain -> SourceData(synopsis = Some("The Cineworld chain's own, longer synopsis of the film.")),
        UkRoster("CineworldLeeds") -> SourceData(), // the Leeds venue screening this film
        Tmdb           -> SourceData(synopsis = Some("TMDB's short one."))
      )
    )
    thePoint {
      record.synopsisForCity(leeds)  shouldBe Some("The Cineworld chain's own, longer synopsis of the film.")
      record.synopsisForCity(London) shouldBe Some("TMDB's short one.") // no Cineworld here screens it
      record.synopsesForCities(Seq(leeds, London)) shouldBe
        Seq(leeds -> record.synopsisForCity(leeds), London -> record.synopsisForCity(London))
    }
  }

  it should "count as a chain's venue only one of the chain's own country" in {
    thePoint {
      CinemaNetworks.detailVenues(CinemaCityChain).map(City.forCinema(_).map(_.country)) shouldBe Set(Some(Country.Poland))
      CinemaNetworks.detailVenues(CineworldChain).map(City.forCinema(_).map(_.country)) shouldBe Set(Some(Country.UnitedKingdom))
      CinemaNetworks.detailVenues(CineworldChain) should contain (UkRoster("CineworldLeeds"))
    }
  }

  // The read model asks for every city a film plays in at once (a US wide release: hundreds), so
  // the batch builds one candidate pool and shares a pick between cities with the same candidates.
  // It must pick, city by city, exactly what `synopsisForCity` picks.
  it should "pick for a batch of cities exactly what it picks city by city" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CinemaCityChain       -> SourceData(synopsis = Some("Opis z sieci Cinema City.")),
        CinemaCityPoznanPlaza -> SourceData(),
        Helios                -> SourceData(synopsis = Some("Poznański krótki opis.")),
        HeliosMagnolia        -> SourceData(synopsis = Some("Wrocławski znacznie dłuższy i pełniejszy opis filmu.")),
        Tmdb                  -> SourceData(synopsis = Some("Krótki TMDB."))
      ),
      retainedSynopses = Map[Source, String](Imdb -> "Retained IMDb blurb, longer than TMDB's.")
    )
    val cities = City.all.filter(_.country == Country.Poland)
    thePoint {
      cities.size should be > 3
      record.synopsesForCities(cities) shouldBe cities.map(city => city -> record.synopsisForCity(city))
    }
  }

  // A synopsis must NEVER reach a city it does not belong to — the batch shares one pick between
  // cities only when their candidates are identical, and this holds it to that from the other side:
  // over randomly scattered venue blurbs, every city's pick is a city-independent source's text or
  // a blurb from a venue IN that city, never another city's.
  it should "never hand a city another city's venue blurb, batch or not" in {
    val random = new scala.util.Random(11)
    val cities = City.all.filter(_.country == Country.Poland)
    val venues = cities.flatMap(_.cinemas).distinct.filter(v => CinemaNetworks.detailVenues.get(v).isEmpty)
    thePoint {
      (1 to 40).foreach { round =>
        val blurbs = random.shuffle(venues).take(1 + random.nextInt(8)).zipWithIndex.map { case (v, i) =>
          v -> s"Opis kina #$i# w rundzie $round, ${"długi " * random.nextInt(40)}." }
        val record = MovieRecord(data =
          blurbs.map { case (v, text) => (v: Source) -> SourceData(synopsis = Some(text)) }.toMap ++
            Option.when(random.nextBoolean())((Tmdb: Source) -> SourceData(synopsis = Some("Opis z TMDB."))).toMap)
        val batch = record.synopsesForCities(cities)
        batch shouldBe cities.map(city => city -> record.synopsisForCity(city))
        batch.foreach { case (city, picked) =>
          picked.foreach { text =>
            val venue = "#(\\d+)#".r.findFirstMatchIn(text).map(m => blurbs(m.group(1).toInt)._1)
            withClue(s"round $round, ${city.slug} got '${text.take(40)}': ") {
              (text == "Opis z TMDB." || venue.exists(city.cinemaSet.contains)) shouldBe true
            }
          }
        }
      }
    }
  }

  // ── The same scoping, over PER-TITLE slot keys ──────────────────────────────
  // Every slot prod writes today is a `CinemaShowing(cinema, titleKey)`, not a
  // bare `Cinema` (see `Source.dropSupersededCinemaSlots` — the bare key is the
  // legacy shape). A city scope that recognises only the bare key therefore
  // scopes NOTHING in prod: Kino Kosmos's 1589-char Katowice event blurb for
  // "Frances Ha" ("Przedpremierowy seans … w Kinie Kosmos") won the Poznań page
  // over Kino Pałacowe's own 118-char one, and `synopsisByCity` came out empty
  // for every film in the read model.

  it should "prefer an in-city per-title slot over a longer one from another city" in {
    val poznan  = "Poznański krótki opis."
    val katowice = "Katowicki znacznie dłuższy opis wydarzenia, który globalnie by wygrał."
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CinemaShowing(KinoPalacowe, "francesha")      -> SourceData(synopsis = Some(poznan)),
        CinemaShowing(KinoKosmos, "franceshateleskop") -> SourceData(synopsis = Some(katowice))
      )
    )
    thePoint {
      record.synopsis                  shouldBe Some(katowice) // global still picks the longest
      record.synopsisForCity(Poznan)   shouldBe Some(poznan)   // …but Poznań sees its own
      record.synopsisForCity(Katowice) shouldBe Some(katowice)
    }
  }

  it should "fall back to TMDB in a city whose per-title slots carry no blurb" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CinemaShowing(KinoKosmos, "franceshateleskop") -> SourceData(synopsis = Some("Katowicki opis kina.")),
        CinemaShowing(KinoPalacowe, "francesha")       -> SourceData(),
        Tmdb                                          -> SourceData(synopsis = Some("Opis z TMDB."))
      )
    )
    thePoint {
      record.synopsisForCity(Poznan) shouldBe Some("Opis z TMDB.")
    }
  }

  it should "exclude a per-title cinema slot from synopsisNonCinema" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CinemaShowing(KinoKosmos, "franceshateleskop") -> SourceData(synopsis = Some("Dłuższy opis kina, dłuższy niż TMDB.")),
        Tmdb                                          -> SourceData(synopsis = Some("Opis z TMDB."))
      )
    )
    thePoint {
      record.synopsisNonCinema shouldBe Some("Opis z TMDB.")
    }
  }

  it should "count a per-title cinema slot as the cinema reference in synopsisCinema" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CinemaShowing(KinoKosmos, "franceshateleskop") -> SourceData(synopsis = Some("Opis kina.")),
        Tmdb                                          -> SourceData(synopsis = Some("Opis z TMDB."))
      )
    )
    thePoint {
      record.synopsisCinema shouldBe Some("Opis kina.")
    }
  }

  it should "admit a per-title Cinema City chain blurb only in cities its venues screen in" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CinemaShowing(CinemaCityChain, "film")       -> SourceData(synopsis = Some("Opis z sieci Cinema City.")),
        CinemaShowing(CinemaCityPoznanPlaza, "film") -> SourceData(),
        Tmdb                                        -> SourceData(synopsis = Some("Krótki TMDB."))
      )
    )
    thePoint {
      record.synopsisForCity(Poznan)  shouldBe Some("Opis z sieci Cinema City.")
      record.synopsisForCity(Wroclaw) shouldBe Some("Krótki TMDB.")
    }
  }

  // ── Wrong-language cinema blurb must not win on length alone ──────────────
  // Confirmed prod bug: Cinema City's own `cinema-city.pl` detail page served
  // an English synopsis for "Marsupilami" on its Polish-domain pages — an
  // upstream CMS bug, not a locale mistake in our scraper. The English blurb
  // was longer than TMDB's correct Polish one and won `synopsisForCity`
  // outright for every city Cinema City serves, including Poznań.

  it should "prefer a shorter correctly-localized TMDB blurb over a longer wrong-language Cinema City one" in {
    val english = "To save his job, David agrees to a wild plan involving a mischievous yellow creature " +
      "and embarks on a long journey through the jungle with his family, facing danger after danger " +
      "before they finally reach their destination."
    val polish = "Aby uratować pracę, David zgadza się na szalony plan z udziałem żółtego stworzenia."
    english.length should be > polish.length
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CinemaCityChain       -> SourceData(synopsis = Some(english)),
        CinemaCityPoznanPlaza -> SourceData(), // the Poznań venue screening this film
        Tmdb                  -> SourceData(synopsis = Some(polish), language = Some("pl-PL"))
      )
    )
    thePoint {
      record.synopsisForCity(Poznan) shouldBe Some(polish)
    }
  }

  // The check is the chain-detail SLOT's, whichever chain: Cineworld's (and Regal's) slot is the
  // same impersonal, API-sourced detail page Cinema City's is, and since `CinemaNetworks.detailVenues` maps
  // Cineworld its blurb competes for every UK city its venues screen in.
  it should "prefer a shorter correctly-localized TMDB blurb over a longer wrong-language Cineworld chain one" in {
    val leeds  = Country.UnitedKingdom.bySlug(CitySlug("leeds"))
    val polish = "Aby uratować pracę, David zgadza się na szalony plan i jedzie z rodziną do dżungli, " +
      "gdzie na niego czeka żółte stworzenie, które nie jest takie, jak się wydaje, a po drodze jest też " +
      "wiele przygód dla całej rodziny, która od tego dnia nie jest już taka sama."
    val english = "To save his job, David agrees to a wild plan with a yellow creature."
    polish.length should be > english.length
    val record = MovieRecord(
      data = Map[Source, SourceData](
        CineworldChain -> SourceData(synopsis = Some(polish)),
        UkRoster("CineworldLeeds") -> SourceData(), // the Leeds venue screening this film
        Tmdb           -> SourceData(synopsis = Some(english), language = Some("en-GB"))
      )
    )
    thePoint {
      record.synopsisForCity(leeds) shouldBe Some(english)
      record.synopsesForCities(Seq(leeds)) shouldBe Seq(leeds -> Some(english))
    }
  }

  it should "never second-guess a non-chain cinema's own English blurb (e.g. an English-subtitled special screening)" in {
    // Confirmed real shape: Amondo Grindhouse posts English event write-ups for
    // English-subtitled screenings — a deliberate editorial choice, unlike Cinema
    // City's impersonal, API-sourced chain slot. The language check must be scoped
    // to the chain-detail slots only, or a heuristic would override this curated text.
    val english = "SCREENING WITH ENGLISH SUBS. A grisly cult classic slasher film that has stood " +
      "the test of time, with a truly shocking and unforgettable climax after a terrible accident."
    val polish  = "Krótki opis z TMDB."
    english.length should be > polish.length
    val record = MovieRecord(
      data = Map[Source, SourceData](
        Helios -> SourceData(synopsis = Some(english)),
        Tmdb   -> SourceData(synopsis = Some(polish), language = Some("pl-PL"))
      )
    )
    thePoint {
      record.synopsisForCity(Poznan) shouldBe Some(english)
    }
  }

  it should "still admit the Cinema City blurb when it's short/ambiguous enough not to read as a confident language guess" in {
    // Below TextLanguage's MinHits threshold either way — no confident mismatch,
    // so length still decides, exactly as before this check existed.
    val record = chainBlurbInPoznan
    thePoint {
      record.synopsisForCity(Poznan) shouldBe Some("Opis z sieci Cinema City.")
    }
  }

  it should "not apply a language check to the global synopsis (no city in scope)" in {
    val english = "The quick fox and the lazy dog were the very best of friends after the long war."
    val record = MovieRecord(
      data = Map[Source, SourceData](
        Helios -> SourceData(synopsis = Some(english)),
        Tmdb   -> SourceData(synopsis = Some("Krótki opis z TMDB."))
      )
    )
    // `synopsis` has no city, so it keeps the untouched paragraph-then-longest
    // order — the (longer) English cinema blurb still wins.
    thePoint {
      record.synopsis shouldBe Some(english)
    }
  }

  /** THE CHAIN BRANCH MUST NOT REBUILD THE SLOT MAP, once per city, on a record
   *  that screens in a hundred of them.
   *
   *  `synopsisAppliesToCity` asks a MEMBERSHIP question: is any venue of this
   *  chain both present on the record and in this city. It used to ask it through
   *  `cinemaData.keySet`, which sorts every slot and builds a fresh `Map` — and
   *  `synopsisByCity` walks every city the film screens in, on every projection,
   *  so a wide record paid that rebuild hundreds of times. It now walks
   *  `slotCinemas`, a lazy `keysIterator` that short-circuits on the first hit.
   *
   *  Driven through `synopsesForCities`, the batch the projection actually calls: it
   *  asks `synopsisAppliesToCity` for every city just as a per-city loop would, but
   *  builds the candidate pool once rather than re-sorting thousands of slots per
   *  city — the per-city loop made this the slowest unit test (~30 s on a loaded run).
   *
   *  ASSERTED BY COUNTING, not by the clock. This was a timed ratio (chain vs no
   *  chain, expected under 3x) and it failed CI at 3.4 on a contended runner while
   *  the code was perfectly correct — a wall-clock threshold measures the runner
   *  as much as the algorithm. The rebuild is visible without timing anything: it
   *  consumes the map's ENTRY iterator (`data.iterator`, via `cinemaSlots`), while
   *  the membership walk touches only `keysIterator`. So the honest statement is
   *  that adding the chain slot buys no additional full-entry traversals, and that
   *  holds on any hardware. */
  it should "not rebuild the slot map once per city when a chain slot is present" in {
    /** A `data` map that records how often each kind of traversal is asked for.
     *  `iterator` is what rebuilding the slot map consumes; `keysIterator` is what
     *  the membership walk uses. */
    final class CountingMap(underlying: Map[Source, SourceData])
        extends scala.collection.immutable.AbstractMap[Source, SourceData] {
      var entryTraversals = 0
      def get(key: Source): Option[SourceData] = underlying.get(key)
      override def iterator: Iterator[(Source, SourceData)] = { entryTraversals += 1; underlying.iterator }
      override def keysIterator: Iterator[Source] = underlying.keysIterator
      def updated[V1 >: SourceData](key: Source, value: V1): Map[Source, V1] = underlying.updated(key, value)
      def removed(key: Source): Map[Source, SourceData] = underlying.removed(key)
    }

    val venues = (Country.Poland.cities ++ Country.UnitedStates.cities).flatMap(_.cinemas)
    val slots  = venues.map(c => (c: Source) -> SourceData(title = Some("Film"), synopsis = Some("Opis kina.")))
    val chain  = (CinemaCityChain: Source) -> SourceData(synopsis = Some("Opis z sieci Cinema City."))

    val withChainData = new CountingMap((slots :+ chain).toMap)
    val noChainData   = new CountingMap(slots.toMap)
    val withChain     = MovieRecord(data = withChainData)
    val noChain       = MovieRecord(data = noChainData)

    withChain.cities.size should be > 100
    // The chain blurb wins where a Cinema City venue screens the film, so the
    // branch this is about really is being taken.
    withChain.synopsisForCity(Poznan) shouldBe Some("Opis z sieci Cinema City.")

    withChainData.entryTraversals = 0
    noChainData.entryTraversals = 0
    withChain.synopsesForCities(withChain.cities)
    noChain.synopsesForCities(noChain.cities)

    thePoint {
      withClue(
        s"the chain slot cost ${withChainData.entryTraversals - noChainData.entryTraversals} extra " +
          s"full-map traversals across ${withChain.cities.size} cities " +
          s"(${withChainData.entryTraversals} vs ${noChainData.entryTraversals}) — " +
          "the chain-detail branch is rebuilding the slot map per city again: ") {
        withChainData.entryTraversals shouldBe noChainData.entryTraversals
      }
    }
  }
}
