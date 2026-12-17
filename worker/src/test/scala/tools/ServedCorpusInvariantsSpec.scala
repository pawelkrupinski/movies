package tools

import models.CardId

import tools.SpecClock.given

import models._
import models.Kinoteka
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDateTime
import tools.ThePoint.thePoint

/** Each check of [[ServedCorpusInvariants]] fires on the one corruption it names, and the
 *  clean corpus it is built from passes — so a check that stopped firing would fail here,
 *  not silently pass a convergence leg. */
class ServedCorpusInvariantsSpec extends AnyFlatSpec with Matchers {

  private val Seven = LocalDateTime.of(2026, 9, 25, 19, 0)
  private val Nine  = LocalDateTime.of(2026, 9, 25, 21, 0)

  private def listing(cinema: Cinema, title: String, at: LocalDateTime*): (Cinema, CinemaMovie) =
    cinema -> CinemaMovie(Movie(title), cinema, None, None, None, Nil, Nil, at.map(Showtime(_, bookingUrl = None)))

  private def film(id: String, title: String, tmdbId: Option[Int], slots: (Cinema, String)*): StoredMovieRecord =
    StoredMovieRecord(title, Some(2026), MovieRecord(tmdbId = tmdbId.map(TmdbId(_)), data = slots.map { case (c, t) =>
      (titleNormalizer.slotKey(c, t): Source) -> SourceData(title = Some(t), showtimes = Seq(Showtime(Seven, None)))
    }.toMap), FilmId(id))

  private def card(id: String): ResolvedMovie = services.readmodel.BareResolvedMovie.of(id, title = id, Some(2026))

  private def screening(filmId: String, cinema: Cinema, at: LocalDateTime*): CityScreening =
    CityScreening(ScreeningId(s"$filmId|poznan|${cinema.displayName}"), CardId(filmId), CitySlug("poznan"), cinema.displayName, None,
      at.map(Showtime(_, bookingUrl = None)))

  // Two films at one multiplex, both at 19:00 — the shape a set of (cinema, start) pairs cannot tell apart.
  private val listings = Seq(listing(Helios, "Diuna", Seven, Nine), listing(Helios, "Lalka", Seven))
  private val records  = Seq(film("f1", "Diuna", Some(1), Helios -> "Diuna"), film("f2", "Lalka", Some(2), Helios -> "Lalka"))
  private val cards    = Seq(card("f1"), card("f2"))
  private val served   = Seq(screening("f1", Helios, Seven, Nine), screening("f2", Helios, Seven))

  private def check(listings: Seq[(Cinema, CinemaMovie)] = listings, records: Seq[StoredMovieRecord] = records,
                    cards: Seq[ResolvedMovie] = cards, served: Seq[CityScreening] = served,
                    from: LocalDateTime = LocalDateTime.MIN, country: Option[Country] = None): Seq[String] =
    ServedCorpusInvariants.violations(listings, records, cards, served, titleNormalizer, from, country)

  "a corpus served exactly as listed" should "pass" in {
    thePoint {
      check() shouldBe empty
    }
  }

  "a listing no stored film holds" should "be named as lost" in {
    thePoint {
      check(records = records.take(1), cards = cards.take(1), served = served.take(1)).mkString should
        (include("held by NO stored film") and include("'Lalka' at Helios Posnania"))
    }
  }

  "a listing held by two films" should "be named as duplicated" in {
    thePoint {
      check(records = records :+ film("f3", "Lalka bis", Some(3), Helios -> "Lalka"), cards = cards :+ card("f3"),
        served = served :+ screening("f3", Helios, Seven)).mkString should include("held by SEVERAL stored films")
    }
  }

  "a showtime served under the wrong film" should "be named on both sides, though every (cinema, start) pair is present" in {
    // Diuna's 19:00 moved onto Lalka's card: the SET of (Helios, 19:00) and (Helios, 21:00) is unchanged.
    val moved = Seq(screening("f1", Helios, Nine), screening("f2", Helios, Seven))
    check(served = moved).mkString should include("NOT served under the film that holds them")
    val doubled = Seq(screening("f1", Helios, Seven, Nine), screening("f2", Helios, Seven, Nine))
    thePoint {
      check(served = doubled).mkString should include("no archived listing of that film gave it")
    }
  }

  "a card with no screenings, or a screening with no card" should "be named" in {
    thePoint {
      check(served = served.take(1)).mkString should include("NO screening")
      check(cards = cards.take(1)).mkString should include("whose film is not served")
    }
  }

  "a film ready to project that is not served" should "be named" in {
    thePoint {
      check(cards = cards.take(1), served = served.take(1)).mkString should include("ready to project that the read model does not serve")
    }
  }

  "two films holding one tmdbId" should "be named" in {
    thePoint {
      check(records = Seq(records.head, records(1).copy(record = records(1).record.copy(tmdbId = Some(TmdbId(1)))))).mkString should
        include("tmdb 1:")
    }
  }

  "a screening filed in another country, or a film holding a foreign venue" should "be named as a leak" in {
    val uk = Country.UnitedKingdom
    check(country = Some(Country.Poland)) shouldBe empty
    val leaked = check(country = Some(uk)).mkString
    thePoint {
      leaked should include("screening row(s) outside")
      leaked should include("holding a venue of another country")
    }
  }

  "a venue whose own year and director both deny its film" should "be named as a wrong merge — and nothing weaker should" in {
    // PL sample, 2026-09-25: Kinoteka's Wong Kar Wai "Happy Together" served as Kim Jeong-hwan's 2018 film.
    def resolved(tmdbYear: Int, tmdbDirector: String, slotYear: Int, slotDirector: String) = StoredMovieRecord("Happy Together",
      Some(tmdbYear), MovieRecord(tmdbId = Some(TmdbId(551655)), data = Map[Source, SourceData](
        Tmdb     -> SourceData(title = Some("Happy Together"), releaseYear = Some(tmdbYear), director = Seq(tmdbDirector)),
        Kinoteka -> SourceData(title = Some("Happy Together"), releaseYear = Some(slotYear), director = Seq(slotDirector)))), FilmId("f9"))
    def keys(r: StoredMovieRecord) = ServedCorpusInvariants.wrongMerges(Seq(r), titleNormalizer).map(_._1)

    keys(resolved(2018, "Kim Jeong-hwan", 2026, "Wong Kar Wai")) shouldBe Seq("happytogether|2018")
    keys(resolved(1997, "Wong Kar-wai", 2026, "Wong Kar Wai")) shouldBe empty      // the screening year alone
    keys(resolved(2018, "Kim Jeong-hwan", 2019, "Wong Kar Wai")) shouldBe empty    // a director alone
    keys(resolved(1994, "王家衛", 2026, "Wong Kar Wai")) shouldBe empty             // two scripts, one man

    // A venue that writes its year only into the title (the US shape): "A Star Is Born (1954)"
    // served as Cooper's 2018 film, found by the per-listing check on the US corpus.
    val garland = StoredMovieRecord("A Star Is Born", Some(2018), MovieRecord(tmdbId = Some(TmdbId(332562)), data = Map[Source, SourceData](
      Tmdb     -> SourceData(title = Some("A Star Is Born"), releaseYear = Some(2018), director = Seq("Bradley Cooper")),
      Kinoteka -> SourceData(title = Some("A Star Is Born (1954)"), director = Seq("George Cukor")))), FilmId("f8"))
    thePoint {
      ServedCorpusInvariants.wrongMerges(Seq(garland), titleNormalizer).map(_._1) shouldBe Seq("astarisborn|2018")
    }
  }

  // Kino Iluzjon, recorded PL corpus 2026-10-05: two "Lalka" pages, no year on either listing — the years are the
  // pages' (Has 1968, Kawalski 2026), so only the page tells which film holds which listing.
  "one title a venue lists under two pages, on two films" should "home each listing on the film holding its page" in {
    val (pageHas, pageKawalski) = ("https://iluzjon/2457", "https://iluzjon/7917")
    def paged(title: String, page: String, at: LocalDateTime) = Helios -> CinemaMovie(Movie(title), Helios, None, Some(page),
      None, Nil, Nil, Seq(Showtime(at, bookingUrl = None)))
    def holding(id: String, year: Int, page: String, at: LocalDateTime) = StoredMovieRecord("Lalka", Some(year),
      MovieRecord(tmdbId = Some(TmdbId(year)), data = Map[Source, SourceData](titleNormalizer.slotKey(Helios, "Lalka") ->
        SourceData(title = Some("Lalka"), releaseYear = Some(year), filmUrl = Some(page), showtimes = Seq(Showtime(at, None))))),
      FilmId(id))
    thePoint {
      check(listings = Seq(paged("Lalka", pageHas, Nine), paged("Lalka", pageKawalski, Seven)),
        records = Seq(holding("f1", 1968, pageHas, Nine), holding("f2", 2026, pageKawalski, Seven)),
        cards = Seq(card("f1"), card("f2")),
        served = Seq(screening("f1", Helios, Nine), screening("f2", Helios, Seven))) shouldBe empty
    }
  }

  // DE Schauburg Karlsruhe (recording 38326582997): Ang Lee's "Sinn und Sinnlichkeit" (1996), Oakley's 2026 film's dated
  // "(OmU)" print and its yearless "(OV)" one share a slot key; the "(OV)" print names no year to tell its film by.
  "a yearless listing of a title a venue lists for two films" should "home on the film whose slot holds its showtimes" in {
    def dated(title: String, year: Option[Int], at: LocalDateTime) =
      Helios -> CinemaMovie(Movie(title, releaseYear = year), Helios, None, None, None, Nil, Nil, Seq(Showtime(at, bookingUrl = None)))
    def holding(id: String, year: Int, at: LocalDateTime*) = StoredMovieRecord("Sinn und Sinnlichkeit", Some(year),
      MovieRecord(tmdbId = Some(TmdbId(year)), data = Map[Source, SourceData](titleNormalizer.slotKey(Helios, "Sinn und Sinnlichkeit") ->
        SourceData(title = Some("Sinn und Sinnlichkeit"), releaseYear = Some(year), showtimes = at.map(Showtime(_, None))))), FilmId(id))
    thePoint {
      check(listings = Seq(dated("Sinn und Sinnlichkeit", Some(1996), Seven), dated("Sinn und Sinnlichkeit", None, Nine)),
        records = Seq(holding("f1", 1996, Seven), holding("f2", 2026, Nine)),
        cards = Seq(card("f1"), card("f2")),
        served = Seq(screening("f1", Helios, Seven), screening("f2", Helios, Nine))) shouldBe empty
    }
  }

  "showtimes before `from`" should "count on neither side" in {
    // A failed venue keeps its old slot, yesterday's 19:00 included; that is not an invented showtime.
    thePoint {
      check(listings = Seq(listing(Helios, "Diuna", Nine), listing(Helios, "Lalka", Nine)),
        served = Seq(screening("f1", Helios, Seven, Nine), screening("f2", Helios, Seven, Nine)), from = Nine) shouldBe empty
    }
  }

  // Verify #1 (2026-11-01, PL): a "Kino 01.11.2026 nieczynne" placeholder a venue listed became a card with nothing under
  // it, and Verify #31 (11-15, DE) a venue's wrong year beside a director spelled otherwise -- each the VENUE's error,
  // each a red verify though no commit made it. A verify now judges each finding against the recording's own suite's.
  "a finding" should "name its offence by a subject that holds while the offence stands, never a count" in {
    def unserved(at: LocalDateTime*) = ServedCorpusInvariants.findings(Seq(listing(Helios, "Diuna", at*)),
      records.take(1), cards.take(1), Seq(screening("f1", Helios)), titleNormalizer)
    val (one, two) = (unserved(Seven), unserved(Seven, Nine))
    thePoint {
      one.map(_.line) should not equal two.map(_.line)              // "1 of 1 showtime(s)" against "2 of 2"
      one.map(f => f.what -> f.subject) shouldBe two.map(f => f.what -> f.subject)
      ServedFindings.report(one) shouldBe ServedCorpusInvariants.violations(Seq(listing(Helios, "Diuna", Seven)),
        records.take(1), cards.take(1), Seq(screening("f1", Helios)), titleNormalizer)
    }
  }

  "a verify's findings" should "fail only where the recording's own suite, over the same recording, did not find them" in {
    val corpus = s"served-findings-spec-${java.util.UUID.randomUUID()}"
    val empty  = ServedCorpusInvariants.findings(listings, records, cards, served.take(1), titleNormalizer)
    val placeholder = empty.filter(_.what.contains("NO screening"))
    placeholder should have size 1
    val directory = ConvergenceDiagnostics.Directory
    val file = directory.resolve(ServedFindings.fileOf(corpus, "served") + ".txt")
    try {
      // The recording's suite (recorder run 7) found the empty card too: standing, not failed.
      ServedFindings.write(corpus, "served", Some("7"), placeholder)
      val code = ServedFinding("tmdbId(s) held by several stored films", "tmdb 1", "tmdb 1: 'Diuna', 'Lalka'")
      val verdict = ServedFindings.judge(placeholder :+ code, ServedFindings.read(directory, corpus, "served", Some("7")))
      verdict.standing shouldBe placeholder
      verdict.failing shouldBe Seq(code)
      // Another recording's base, or none, is no base: everything fails, as on every gate leg.
      ServedFindings.read(directory, corpus, "served", Some("8")) shouldBe None
      ServedFindings.read(directory, corpus, "served", None) shouldBe None
      ServedFindings.read(directory, corpus, "next-day", Some("7")) shouldBe None
      ServedFindings.judge(placeholder, None).failing shouldBe placeholder
      // An empty base file is a base that found nothing: every finding the head names is the code's.
      ServedFindings.write(corpus, "served", Some("7"), Nil)
      ServedFindings.judge(placeholder, ServedFindings.read(directory, corpus, "served", Some("7"))).failing shouldBe placeholder
    } finally java.nio.file.Files.deleteIfExists(file)
  }

  /** Found by `Identity model convergence` (runs 36722750256, UK and US): the resolver kept a lone
   *  "IT (2017)" apart from "It (2017)", and the projection stored the two under `it|2017` and
   *  `it~<counter>|2017` — the same title and year, as `FilmKeys.finish` means. The cache
   *  keys a row by its STORED key, so the check must too. */
  "duplicatedKeys" should "read each row's stored key, as the cache does, not one derived from its title and year" in {
    def row(id: String, storedKey: String) =
      StoredMovieRecord("It", Some(2017), MovieRecord(), FilmId(id), storedKey = Some(storedKey))
    thePoint {
      ServedCorpusInvariants.duplicatedKeys(Seq(row("f1", "it|2017"), row("f2", "it~7|2017")), titleNormalizer) shouldBe empty
    }
  }

  it should "report two documents answering to one stored key" in {
    def row(id: String) = StoredMovieRecord("It", Some(2017), MovieRecord(), FilmId(id), storedKey = Some("it|2017"))
    thePoint {
      ServedCorpusInvariants.duplicatedKeys(Seq(row("f1"), row("f2")), titleNormalizer) shouldBe Seq("it|2017 <- f1, f2")
    }
  }

  // A verify tells a standing finding from a new one by its heading and subject; a count in the heading (the emit
  // check's "of N screening(s) never reach the read model") moved with any head that stored one more, and every
  // standing finding under it then failed as the code's.
  "a served finding" should "refuse a heading that carries a count" in {
    thePoint {
      an[IllegalArgumentException] should be thrownBy ServedFinding("of 812 screening(s) never reach the read model", "Helios at 2026-11-16T18:00", "x")
      noException should be thrownBy ServedFinding("stored screening(s) never reach the read model", "Helios at 2026-11-16T18:00", "x")
    }
  }
}
