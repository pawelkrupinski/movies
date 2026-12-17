package services.readmodel

import tools.SpecClock.given

import services.movies.SingleCountryNormalizer.titleNormalizer

import models._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.StoredMovieDto
import services.titles.TitleNormalizer

import java.time.LocalDateTime
import tools.ThePoint.thePoint

class ReadModelProjectionSpec extends AnyFlatSpec with Matchers {

  private def at(d: String): Showtime = Showtime(LocalDateTime.parse(d), bookingUrl = Some("https://book"))

  // Multikino (Poznań) + Helios Magnolia (Wrocław) both screen the film; TMDB
  // contributes synopsis/genres/original title. Two cities, two cinemas.
  private val record = MovieRecord(
    imdbId        = Some(ImdbId("tt0111161")),
    imdbRating    = Some(9.3),
    metascore     = Some(82),
    rottenTomatoes = Some(91),
    filmwebRating = Some(8.9),
    tmdbId        = Some(TmdbId(278)),
    data = Map[Source, SourceData](
      Multikino -> SourceData(
        title = Some("Skazani na Shawshank"), releaseYear = Some(1994),
        posterUrl = Some("https://mk/poster.jpg"), filmUrl = Some("https://mk/film"),
        showtimes = Seq(at("2026-06-12T20:00"), at("2026-06-12T17:30"))
      ),
      HeliosMagnolia -> SourceData(
        title = Some("Skazani na Shawshank"), releaseYear = Some(1994),
        posterUrl = Some("https://he/poster.jpg"), filmUrl = Some("https://he/film"),
        showtimes = Seq(at("2026-06-13T19:00"))
      ),
      Tmdb -> SourceData(
        originalTitle = Some("The Shawshank Redemption"),
        synopsis = Some("Chronicle of life in a state penitentiary."),
        genres = Seq("Dramat")
      )
    )
  )

  // ONE VENUE, TWO SLOTS. A cinema slot is a `CinemaShowing(cinema, titleKey)`, so a venue
  // that re-listed a film under a new title keeps BOTH keys until something retires the old
  // one — and once the new listing's title is written onto both, the two slots belong to one
  // display-title variant and compose one `web_screenings` id. Production, 2026-09-08:
  // Cinema City Wolność held `…␟terminator2dziensadu` (three future showtimes, refreshed that
  // evening) and `…␟terminator2dziensadu35rocznica` (spent), both titled "Terminator 2: Dzień
  // sądu 35. Rocznica", and the site served the spent one in nine Polish cities.
  private val renamedVenue = MovieRecord(
    tmdbId = Some(TmdbId(280)),
    data = Map[Source, SourceData](
      CinemaShowing(Multikino, "terminator2dziensadu") -> SourceData(
        title = Some("Terminator 2: Dzień sądu 35. Rocznica"), releaseYear = Some(1991),
        filmUrl = Some("https://mk/nowy"), showtimes = Seq(at("2026-09-10T20:00"), at("2026-09-11T20:00"))),
      CinemaShowing(Multikino, "terminator2dziensadu35rocznica") -> SourceData(
        title = Some("Terminator 2: Dzień sądu 35. Rocznica"), releaseYear = Some(1991),
        showtimes = Seq(at("2026-08-31T20:00")))))

  private val renamedStored =
    StoredMovieDto.fromStorage("terminator2dziensadu|1991", renamedVenue, titleNormalizer)

  /** The card the projection makes of `rec`, stored as "x|". */
  private def projectedCard(rec: MovieRecord) = ReadModelProjection.project(StoredMovieDto.fromStorage("x|", rec, titleNormalizer), titleNormalizer)._1

  "two slots of one venue that compose the same screenings id" should "yield ONE row carrying every showtime" in {
    val rows = ReadModelProjection.screeningsAll(renamedStored, titleNormalizer).flatten

    thePoint {
      withClue(s"rows: ${rows.map(r => r._id -> r.showtimes.size)}: ") {
        rows.map(_._id).distinct should have size rows.size          // no id written twice
        rows                     should have size 1
      }
      rows.head.showtimes.map(_.dateTime.toString) should contain allOf
        ("2026-09-10T20:00", "2026-09-11T20:00", "2026-08-31T20:00")
      rows.head.filmUrl shouldBe Some("https://mk/nowy")              // the slot that still names one
    }
  }

  it should "not depend on which of the two slots the record happens to hold first" in {
    val reversed = StoredMovieDto.fromStorage(
      "terminator2dziensadu|1991", renamedVenue.copy(data = renamedVenue.data.toSeq.reverse.toMap), titleNormalizer)

    thePoint {
      ReadModelProjection.screeningsAll(reversed, titleNormalizer).flatten.map(r => (r._id, r.showtimes)) shouldBe
        ReadModelProjection.screeningsAll(renamedStored, titleNormalizer).flatten.map(r => (r._id, r.showtimes))
    }
  }

  // The corpus census counts a venue's showtimes off its partitioned view, never building the row,
  // so the view must be the row's own city and showtime SET — order apart — or the census and the
  // read model it is compared against would count different things.
  it should "count, off its venue view, the city and showtime set its row lists" in {
    val reversed = StoredMovieDto.fromStorage(
      "terminator2dziensadu|1991", renamedVenue.copy(data = renamedVenue.data.toSeq.reverse.toMap), titleNormalizer)
    thePoint {
      Seq(renamedStored, reversed, stored).foreach { row =>
        ReadModelProjection.partition(row, titleNormalizer).venuesAll.flatten.foreach { venue =>
          val built = venue.screening
          venue.citySlug shouldBe built.city
          venue.showtimes.toSet shouldBe built.showtimes.toSet
          venue.showtimes should have size built.showtimes.size
        }
      }
    }
  }

  // A census pass asks one venue view for its showtimes three times over (the films served, the upcoming
  // showtimes and the projector's learning, which builds its row): each venue derives them, and its row, once.
  it should "derive a venue's showtime set and its row once, however often a census asks" in {
    thePoint {
      ReadModelProjection.partition(stored, titleNormalizer).venuesAll.flatten.foreach { venue =>
        venue.showtimes should be theSameInstanceAs venue.showtimes
        venue.screening should be theSameInstanceAs venue.screening
      }
    }
  }

  // A census pass asks every venue of the corpus for its showtime set; one slot's showtimes are nearly
  // always distinct already, and copying them per venue was ~2% of a US pass's allocation.
  it should "give a one-slot venue's distinct showtimes as the slot holds them, and each once when they repeat" in {
    def multikino(r: MovieRecord) =
      ReadModelProjection.partition(StoredMovieRecord.synthesised("Skazani na Shawshank", Some(1994), r, services.movies.SingleCountryNormalizer.titleNormalizer), titleNormalizer)
        .venuesAll.flatten.find(_._id.value.contains("Multikino")).get
    val slot     = record.data(Multikino)
    slot.showtimes.size should be > 1
    multikino(record).showtimes should be theSameInstanceAs slot.showtimes
    val repeated = record.copy(data = record.data.updated(Multikino, slot.copy(showtimes = slot.showtimes ++ slot.showtimes.reverse)))
    thePoint {
      multikino(repeated).showtimes shouldBe slot.showtimes
    }
  }

  // The identity migration's dual write into the read model (§16): the row names every listing
  // its showtimes come from — here two, since the venue's two slots are unioned into one row —
  // by the same key the slots' side rows are stamped with, whatever order the record holds them in.
  it should "carry the listing key of every slot it unions, as the side rows are stamped" in {
    val expected = renamedVenue.data.toSeq
      .flatMap { case (source, slot) => services.movies.StoredSlotDto.listingKeyOf(source.displayName, slot) }.sorted
    expected should have size 2
    val reversed = StoredMovieDto.fromStorage(
      "terminator2dziensadu|1991", renamedVenue.copy(data = renamedVenue.data.toSeq.reverse.toMap), titleNormalizer)
    thePoint {
      Seq(renamedStored, reversed).foreach { stored =>
        ReadModelProjection.screeningsAll(stored, titleNormalizer).flatten.map(_.listingKeys) shouldBe Seq(expected)
      }
    }
  }

  private val id     = s"${titleNormalizer.sanitize("Skazani na Shawshank")}|1994"
  private val stored = StoredMovieDto.fromStorage(id, record, titleNormalizer)

  private val (movie, screenings) = ReadModelProjection.project(stored, titleNormalizer)

  "resolve" should "materialise merged metadata and carry no source data" in {
    // No field on ResolvedMovie exposes the per-source `data` map — it's a flat
    // projection by construction (compile-time guarantee; asserted on the
    // resolved values below).
    thePoint {
      movie._id.value shouldBe s"${titleNormalizer.sanitize("Skazani na Shawshank")}|1994"
      movie.title shouldBe "Skazani na Shawshank"
      movie.originalTitle shouldBe Some("The Shawshank Redemption")
      movie.synopsis shouldBe Some("Chronicle of life in a state penitentiary.")
      movie.genres shouldBe Seq("Dramat")
      movie.releaseYear shouldBe Some(1994)
      movie.posterUrl shouldBe Some("https://mk/poster.jpg")
      movie.fallbackPosterUrls should contain("https://he/poster.jpg")
    }
  }

  /** A film TMDB describes as "Opis z TMDB.", showing at each of `blurbs`' cinemas under the cinema's own blurb, or none. */
  private def describedBy(blurbs: (Cinema, Option[String])*): MovieRecord =
    MovieRecord(tmdbId = Some(TmdbId(1)), data = blurbs.map { case (cinema, blurb) =>
      (cinema: Source) -> SourceData(title = Some("X"), synopsis = blurb, showtimes = Seq(at("2026-06-12T18:00")))
    }.toMap + (Tmdb -> SourceData(title = Some("X"), synopsis = Some("Opis z TMDB."))))

  it should "scope synopsis per city, with the TMDB blurb as the city-independent fallback" in {
    // Both cinemas carry their own (paragraphed) blurb; TMDB carries a different
    // one. Each city must show its own cinema's text, the fallback stays TMDB's.
    val rec = describedBy(
      Multikino      -> Some("Poznański opis kina.\n\nAkapit drugi."),
      HeliosMagnolia -> Some("Wrocławski opis kina.\n\nAkapit drugi."))
    val m = projectedCard(rec)
    thePoint {
      m.synopsis shouldBe Some("Opis z TMDB.")                              // city-independent fallback (no cinema)
      m.synopsisByCity.keySet shouldBe Set("poznan", "wroclaw")
      m.synopsisFor(Poznan).get  should (include ("Poznański")  and not include ("Wrocławski"))
      m.synopsisFor(Wroclaw).get should (include ("Wrocławski") and not include ("Poznański"))
    }
  }

  it should "scope synopsis per city when the slots are keyed PER TITLE, as prod writes them" in {
    // The prod shape of the Poznań "Frances Ha" leak: every slot is a
    // `CinemaShowing(cinema, titleKey)`, and Kino Kosmos lists the film under its
    // own Katowice cycle title. Kosmos's long event blurb must NOT reach Poznań,
    // whose Kino Pałacowe wrote a much shorter one — and it must not become the
    // city-independent fallback either.
    val kosmos    = "Przedpremierowy seans w Kinie Kosmos odbędzie się w ramach cyklu.\n\nAkapit drugi."
    val palacowe  = "Słodko-gorzki portret młodej kobiety.\n\nAkapit."
    val rec = MovieRecord(tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](
      CinemaShowing(KinoPalacowe, "francesha") -> SourceData(title = Some("Frances Ha"),
        synopsis = Some(palacowe), showtimes = Seq(at("2026-06-12T18:00"))),
      CinemaShowing(KinoKosmos, "franceshateleskop") -> SourceData(title = Some("Frances Ha"),
        synopsis = Some(kosmos), showtimes = Seq(at("2026-06-12T19:00"))),
      Tmdb -> SourceData(title = Some("Frances Ha"), synopsis = Some("Opis z TMDB."))
    ))
    val (m, _) = ReadModelProjection.project(StoredMovieDto.fromStorage("francesha|", rec, titleNormalizer), titleNormalizer)
    thePoint {
      m.synopsis shouldBe Some("Opis z TMDB.")                       // fallback carries no cinema text
      m.synopsisByCity.keySet shouldBe Set("poznan", "katowice")
      m.synopsisFor(Poznan).get   should (include ("Słodko-gorzki") and not include ("Kosmos"))
      m.synopsisFor(Katowice).get should include ("Kosmos")
      m.synopsisFor(Wroclaw)      shouldBe Some("Opis z TMDB.")      // screens nowhere there → fallback
    }
  }

  it should "omit a city from synopsisByCity when its pick ties the fallback" in {
    // Only Wrocław has a cinema blurb; Poznań's best ties the TMDB fallback, so
    // it isn't stored — `synopsisFor(Poznań)` resolves via the fallback instead.
    val rec = describedBy(
      Multikino      -> None,
      HeliosMagnolia -> Some("Wrocławski opis kina, wyraźnie dłuższy niż TMDB."))
    val m = projectedCard(rec)
    thePoint {
      m.synopsisByCity.keySet shouldBe Set("wroclaw")
      m.synopsisFor(Poznan)  shouldBe Some("Opis z TMDB.")
      m.synopsisFor(Wroclaw) shouldBe Some("Wrocławski opis kina, wyraźnie dłuższy niż TMDB.")
    }
  }

  it should "scope synopsis correctly across MANY cities sharing one candidate pool" in {
    // Guards the memoised per-candidate processing (bestSynopsis reuses the collapse →
    // stripUrls → strip work per raw string across every city the film screens in):
    // three cities, each with its own longer cinema blurb, plus one shared TMDB blurb
    // that every city's candidate pool contains. A memo that cross-contaminated cities —
    // or keyed the processed result to the wrong raw string — would leak one city's text
    // into another; each city must still show only its own.
    val rec = describedBy(
      Multikino      -> Some("Poznański opis kina, wyraźnie dłuższy niż blurb z TMDB."),
      HeliosMagnolia -> Some("Wrocławski opis kina, wyraźnie dłuższy niż blurb z TMDB."),
      KinoMuranow    -> Some("Warszawski opis kina, wyraźnie dłuższy niż blurb z TMDB."))
    val m = projectedCard(rec)
    thePoint {
      m.synopsis shouldBe Some("Opis z TMDB.")                              // shared, memoised, fallback
      m.synopsisByCity.keySet shouldBe Set("poznan", "wroclaw", "warszawa")
      m.synopsisFor(Poznan).get   should (include ("Poznański")  and not include ("Wrocławski") and not include ("Warszawski"))
      m.synopsisFor(Wroclaw).get  should (include ("Wrocławski") and not include ("Poznański")  and not include ("Warszawski"))
      m.synopsisFor(Warszawa).get should (include ("Warszawski") and not include ("Poznański")  and not include ("Wrocławski"))
    }
  }

  it should "resolve every rating with its click-through URL" in {
    thePoint {
      movie.ratings.imdb shouldBe Some(9.3)
      movie.ratings.imdbUrl shouldBe Some("https://www.imdb.com/title/tt0111161/")
      movie.ratings.metascore shouldBe Some(82)
      movie.ratings.rottenTomatoes shouldBe Some(91)
      movie.ratings.filmweb shouldBe Some(8.9)
      movie.ratings.metacriticUrl should not be empty
      movie.ratings.rottenTomatoesUrl should not be empty
      movie.ratings.filmwebUrl should not be empty
    }
  }

  "screenings" should "emit one document per (city, cinema) keyed and indexed by city" in {
    screenings should have size 2
    val byCinema = screenings.map(s => s.cinema -> s).toMap

    val mk = byCinema("Multikino Stary Browar")
    mk.city shouldBe CitySlug("poznan")
    mk.filmId shouldBe movie._id
    mk._id shouldBe ScreeningId(s"${movie._id}|poznan|Multikino Stary Browar")
    mk.filmUrl shouldBe Some("https://mk/film")
    // All showtimes carried, sorted canonically (the document is a function of the
    // set, not scrape order).
    mk.showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.parse("2026-06-12T17:30"),
      LocalDateTime.parse("2026-06-12T20:00")
    )

    val he = byCinema("Helios Magnolia Park")
    thePoint {
      he.city shouldBe CitySlug("wroclaw")
      he.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.parse("2026-06-13T19:00"))
    }
  }

  it should "drop cinema slots with no showtimes" in {
    val noShows = record.copy(data = record.data + (Rialto -> SourceData(showtimes = Seq.empty)))
    val s = ReadModelProjection.screenings(StoredMovieDto.fromStorage(id, noShows, titleNormalizer))
    thePoint {
      s.map(_.cinema) should not contain "Kino Rialto"
    }
  }

  it should "be deterministic — the same row projects to identical documents" in {
    thePoint {
      ReadModelProjection.project(stored, titleNormalizer) shouldBe (movie, screenings)
    }
  }

  it should "display TMDB's release year, overriding a cinema-reported one" in {
    // Cinemas report the production year (2025); TMDB has the theatrical year
    // (2026). The served year must be TMDB's.
    val record = MovieRecord(tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("X"), releaseYear = Some(2025)),
      Tmdb      -> SourceData(title = Some("X"), releaseYear = Some(2026))))
    val (m, _) = ReadModelProjection.project(StoredMovieDto.fromStorage("x|2026", record, titleNormalizer), titleNormalizer)
    thePoint {
      m.releaseYear shouldBe Some(2026)
    }
  }

  it should "key the card by the row's permanent id, whatever its title or year say" in {
    // The row was scrape-keyed by the cinema-reported year (2025) before TMDB resolved
    // it to 2026, and its key will move to 2026 when the settle re-keys it. The card
    // must not move with it: its id is the row's `FilmId`, so the re-key (a retitle
    // now) re-projects the SAME documents with the new year instead of pruning the
    // card and its screenings and writing them again under a new id.
    val record = MovieRecord(tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Kumotry"), releaseYear = Some(2025),
        showtimes = Seq(at("2026-06-12T18:00"))),
      Tmdb      -> SourceData(title = Some("Kumotry"), releaseYear = Some(2026))))
    val stored  = StoredMovieDto.fromStorage("f0123456789abcdef", Some("kumotry|2025"), record, titleNormalizer)
    val (m, ss) = ReadModelProjection.project(stored, titleNormalizer)
    thePoint {
      m._id.value shouldBe "f0123456789abcdef"
      m.releaseYear shouldBe Some(2026)
      ss.map(_.filmId).distinct shouldBe Seq("f0123456789abcdef")
      // A row created before ids existed carries its old key as its id — still opaque here.
      ReadModelProjection.filmId(StoredMovieDto.fromStorage("kumotry|2025", record, titleNormalizer)).value shouldBe "kumotry|2025"
    }
  }

  // One film, one stored record (one tmdbId), screened under two different shown
  // titles — a Polish "Iwan Groźny" (Multikino, Poznań) and a Cyrillic "Иван
  // Грозный" (Helios, Wrocław). The read model must SPLIT it into two cards keyed
  // by shown title, while year / director / cast / ratings stay derived from the
  // whole record, and each card's synopsis is drawn from the cinemas that used
  // ITS title (TMDB the shared fallback).
  private val twoTitleRecord = MovieRecord(
    tmdbId = Some(TmdbId(30530)),
    data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Iwan Groźny"),
        synopsis = Some("Polski opis kina, wyraźnie dłuższy niż blurb z TMDB."),
        showtimes = Seq(at("2026-06-12T18:00"))),
      HeliosMagnolia -> SourceData(title = Some("Иван Грозный"),
        synopsis = Some("Русское описание кинотеатра, заметно длиннее TMDB."),
        showtimes = Seq(at("2026-06-13T19:00"))),
      Tmdb -> SourceData(title = Some("Iwan Groźny"), originalTitle = Some("Ivan Groznyy"),
        synopsis = Some("Opis z TMDB."), releaseYear = Some(1944),
        director = Seq("Siergiej Eisenstein"), cast = Seq("Mikołaj Czerkasow", "Ludmiła Cełikowska"),
        genres = Seq("Dramat"))
    )
  )
  private val twoTitleStored = StoredMovieDto.fromStorage("iwangrozny|1944", twoTitleRecord, titleNormalizer)

  "projectAll" should "split one record into a card per shown title" in {
    val cards = ReadModelProjection.projectAll(twoTitleStored, titleNormalizer)
    thePoint {
      cards.map(_._1.title) should contain theSameElementsAs Seq("Iwan Groźny", "Иван Грозный")
      // The variant carrying the row's own title keeps the plain film id — the card an
      // unsplit film already had — and the other is that id plus its variant title.
      ReadModelProjection.filmIds(twoTitleStored, titleNormalizer) should contain theSameElementsAs
        Seq("iwangrozny|1944", s"iwangrozny|1944~${titleNormalizer.sanitize("Иван Грозный")}")
    }
  }

  // Two slot titles can SHOW as one: "Killer, The (1989)" keys apart from "The Killer", but its card drops the
  // year it prints anyway, and "Killer, The" names the card "The Killer" names. Two variants under one id made the projector
  // write that card twice per pass, each diffing away the other's screenings, and every pass did it again
  // (Verify scrape recording run 3189, Germany: "key not found" on f880b5da17ba25d8's screenings).
  it should "merge the titles that show as one card into that card, never two variants under one id" in {
    val record = MovieRecord(
      tmdbId = Some(TmdbId(10835)),
      data = Map[Source, SourceData](
        Multikino           -> SourceData(title = Some("The Killer"), showtimes = Seq(at("2026-06-12T18:00"))),
        CinemaCityKinepolis -> SourceData(title = Some("Killer, The (1989)"), showtimes = Seq(at("2026-06-14T20:00"))),
        Tmdb                -> SourceData(title = Some("The Killer"), releaseYear = Some(1989))))
    // Germany's rules keep the article where the listing put it (Poland's fold it, so these share a key there).
    val german = TitleNormalizer.forCountry(Country.Germany)
    val stored = StoredMovieDto.fromStorage("thekiller|1989", record, german)
    german.sanitize("Killer, The (1989)") should not be german.sanitize("The Killer")
    ReadModelProjection.filmIds(stored, german) shouldBe Seq("thekiller|1989")
    val cards = ReadModelProjection.projectAll(stored, german)
    thePoint {
      cards.map(_._1.title) shouldBe Seq("The Killer")
      cards.head._2.map(_.cinema).distinct should have size 2
    }
  }

  // What the search matches besides the shown title: every metadata source's original title
  // (TMDB's native one, IMDb's and Filmweb's, which romanise it as the language does) and TMDB's
  // English title -- curated spellings, far better than a transliteration of the native title.
  "resolve" should "carry the curated spellings of a film's title for the search" in {
    val record = MovieRecord(
      tmdbId = Some(TmdbId(38142)),
      data = Map[Source, SourceData](
        Multikino -> SourceData(title = Some("O dziewczynie skaczącej przez czas"), showtimes = Seq(at("2026-06-12T18:00"))),
        Tmdb      -> SourceData(title = Some("O dziewczynie skaczącej przez czas"), originalTitle = Some("時をかける少女"),
          englishTitle = Some("The Girl Who Leapt Through Time"), releaseYear = Some(2006)),
        Imdb      -> SourceData(originalTitle = Some("Toki o kakeru shôjo")),
        Filmweb   -> SourceData(originalTitle = Some("Toki o Kakeru Shōjo"))
      )
    )
    val movie = ReadModelProjection.resolve(StoredMovieDto.fromStorage("odziewczynieskaczacejprzezczas|2006", record, titleNormalizer), titleNormalizer)
    thePoint {
      movie.searchTitles shouldBe Seq("時をかける少女", "Toki o kakeru shôjo", "Toki o Kakeru Shōjo", "The Girl Who Leapt Through Time")
    }
  }

  // A stored slot keeps the spelling it was written with until its source is read again: a TMDB
  // slot fetched before the genre master set printed "film TV", a venue's DE slot "Romanze" or a
  // runtime placeholder. The card serves the master set's name in the screening country's language.
  it should "serve a stored slot's old genre spelling as the master set names it, and no placeholder" in {
    def genresOf(cinema: Cinema, metadata: Map[Source, SourceData], venueGenres: Seq[String] = Nil) = {
      val record = MovieRecord(tmdbId = Some(TmdbId(1)), data = metadata + (CinemaShowing(cinema, "film") ->
        SourceData(title = Some("Film"), genres = venueGenres, showtimes = Seq(at("2026-06-12T18:00")))))
      ReadModelProjection.resolve(StoredMovieDto.fromStorage("film|2020", record, titleNormalizer), titleNormalizer).genres
    }
    val german = Country.Germany.cities.flatMap(_.cinemas).head
    thePoint {
      genresOf(Multikino, Map(Tmdb -> SourceData(genres = Seq("Fantasy", "film TV"))))              shouldBe Seq("Fantasy", "Film TV")
      genresOf(Multikino, Map(Filmweb -> SourceData(genres = Seq("Dla dzieci", "Przyrodniczy"))))   shouldBe Seq("Familijny", "Dokumentalny")
      genresOf(german, Map.empty, Seq("Romanze", "Trickfilm", "Laufzeit: k. A."))                  shouldBe Seq("Liebesfilm", "Animation")
      genresOf(UkRoster("CineworldFeltham"), Map(Tmdb -> SourceData(genres = Seq("Unknown"))), Seq("drama")) shouldBe Seq("Drama")
    }
  }

  it should "leave out a spelling that is the shown title again, and repeats of one" in {
    val record = MovieRecord(
      tmdbId = Some(TmdbId(1)),
      data = Map[Source, SourceData](
        Multikino -> SourceData(title = Some("Dune"), showtimes = Seq(at("2026-06-12T18:00"))),
        Tmdb      -> SourceData(title = Some("Dune"), originalTitle = Some("Dune"), englishTitle = Some("DUNE"), releaseYear = Some(2021)),
        Imdb      -> SourceData(originalTitle = Some("Dune")),
        Filmweb   -> SourceData(originalTitle = Some("  "))
      )
    )
    thePoint {
      ReadModelProjection.resolve(StoredMovieDto.fromStorage("dune|2021", record, titleNormalizer), titleNormalizer).searchTitles shouldBe Nil
    }
  }

  it should "scope a split row's spellings to each card's own title" in {
    val cards = ReadModelProjection.projectAll(twoTitleStored, titleNormalizer).map(_._1)
    thePoint {
      cards.map(c => c.title -> c.searchTitles) should contain theSameElementsAs Seq(
        "Iwan Groźny"  -> Seq("Ivan Groznyy"),
        "Иван Грозный" -> Seq("Ivan Groznyy"))
    }
  }

  "partition" should "answer every question of a row from one derivation of its variants" in {
    // The projector asks a row for its card ids, its screening ids and its projection in
    // one sweep; each answer used to re-partition the slots. Counted at the normalizer:
    // once the partition is built, the ids are read off it without sanitizing anything.
    class CountingNormalizer extends TitleNormalizer(titleNormalizer.rules) {
      var calls = 0
      override def sanitize(title: String): String = { calls += 1; super.sanitize(title) }
    }
    val counting  = new CountingNormalizer
    val partition = ReadModelProjection.partition(twoTitleStored, counting)
    val built     = counting.calls
    thePoint {
      built should be > 0
      partition.filmIds      shouldBe ReadModelProjection.filmIds(twoTitleStored, titleNormalizer)
      partition.screeningIds shouldBe ReadModelProjection.screeningIds(twoTitleStored, titleNormalizer)
      counting.calls shouldBe built
      partition.projectAll    shouldBe ReadModelProjection.projectAll(twoTitleStored, titleNormalizer)
      partition.screeningsAll shouldBe ReadModelProjection.screeningsAll(twoTitleStored, titleNormalizer)
    }
  }

  /** The projector skips BUILDING a venue's row whose input hash matches the one it last
   *  wrote from, so the hash must move with every input the row reads — and only with those. */
  "venuesAll" should "move a venue's input hash with its showtimes and its link, and not with another venue" in {
    def hashes(r: MovieRecord) =
      ReadModelProjection.partition(StoredMovieRecord.synthesised("Skazani na Shawshank", Some(1994), r, services.movies.SingleCountryNormalizer.titleNormalizer), titleNormalizer)
        .venuesAll.flatten.map(v => v._id -> v.inputHash).toMap
    def edited(f: SourceData => SourceData) = record.copy(data = record.data.updated(Multikino, f(record.data(Multikino))))
    val base   = hashes(record)
    val moved  = hashes(edited(slot => slot.copy(showtimes = slot.showtimes :+ at("2026-06-14T10:00"))))
    val link   = hashes(edited(_.copy(filmUrl = Some("https://mk/other"))))
    val (multikino, helios) = base.keys.partition(_.value.contains("Multikino")) match { case (m, h) => (m.head, h.head) }

    thePoint {
      hashes(record)     shouldBe base
      moved(multikino)   should not be base(multikino)
      link(multikino)    should not be base(multikino)
      moved(helios)      shouldBe base(helios)
    }
  }

  "projectAll" should "derive year, director and cast for every card from the whole record" in {
    val cards = ReadModelProjection.projectAll(twoTitleStored, titleNormalizer).map(_._1)
    thePoint {
      all (cards.map(_.releaseYear)) shouldBe Some(1944)
      all (cards.map(_.directors))   shouldBe Seq("Siergiej Eisenstein")
      all (cards.map(_.cast))        shouldBe Seq("Mikołaj Czerkasow", "Ludmiła Cełikowska")
    }
  }

  it should "scope each card's synopsis to the cinemas that used its title, TMDB the fallback" in {
    val byTitle = ReadModelProjection.projectAll(twoTitleStored, titleNormalizer).map { case (m, _) => m.title -> m }.toMap
    val polish   = byTitle("Iwan Groźny")
    val cyrillic = byTitle("Иван Грозный")
    // City-independent fallback is the shared TMDB blurb on both cards.
    thePoint {
      polish.synopsis   shouldBe Some("Opis z TMDB.")
      cyrillic.synopsis shouldBe Some("Opis z TMDB.")
      // Each card shows only its own title's cinema blurb where that cinema screens,
      // and the TMDB fallback in the other city.
      polish.synopsisFor(Poznan).get   should include ("Polski opis")
      polish.synopsisFor(Wroclaw)      shouldBe Some("Opis z TMDB.")
      cyrillic.synopsisFor(Wroclaw).get should include ("Русское описание")
      cyrillic.synopsisFor(Poznan)     shouldBe Some("Opis z TMDB.")
    }
  }

  it should "give each card only the screenings listed under its title" in {
    val byTitle = ReadModelProjection.projectAll(twoTitleStored, titleNormalizer).map { case (m, ss) => m.title -> ss }.toMap
    thePoint {
      byTitle("Iwan Groźny").map(_.cinema)   shouldBe Seq("Multikino Stary Browar")
      byTitle("Иван Грозный").map(_.cinema)  shouldBe Seq("Helios Magnolia Park")
    }
  }
  /** The projected `_id` is the read model's identity. It was once a `sanitize` of the title, folded with whatever
   *  rules were global (Poland's, on a multi-country worker); it is the row's id now, read with no title rules. */
  "filmId" should "be the row's id" in {
    val stored = StoredMovieRecord.synthesised("Minions & Monster", Some(2026),
      MovieRecord(data = Map[models.Source, models.SourceData](
        models.Multikino -> models.SourceData(title = Some("Minions & Monster"), releaseYear = Some(2026)))), services.movies.SingleCountryNormalizer.titleNormalizer)
    thePoint {
      ReadModelProjection.filmId(stored).value shouldBe stored.id.value
    }
  }

  it should "fold a VARIANT's suffix with the country whose rules are passed, not a global" in {
    // Only the split variant's suffix reads a title, and it must read it with the
    // country's own rules — a multi-country worker once meant Poland's rules for every
    // country's read model.
    val record = MovieRecord(tmdbId = Some(TmdbId(9)), data = Map[models.Source, models.SourceData](
      models.Multikino -> models.SourceData(title = Some("Minions"), releaseYear = Some(2026)),
      models.Helios    -> models.SourceData(title = Some("Minions & Monster"), releaseYear = Some(2026))))
    val stored = StoredMovieDto.fromStorage("fminions", Some("minions|2026"), record, titleNormalizer)
    val pl = ReadModelProjection.filmIds(stored, TitleNormalizer.forCountry(models.Country.Poland))
    val de = ReadModelProjection.filmIds(stored, TitleNormalizer.forCountry(models.Country.Germany))
    thePoint {
      pl should contain ("fminions~minionsimonster")
      de should contain ("fminions~minionsmonster")
    }
  }

}
