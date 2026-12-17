package services.identity

import services.identity.measures.{Film, IdentityMeasures, Measure, MeasuredListing}
import tools.SpecClock.given

import models.RatingGate
import models._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.readmodel.ReadModelProjection
import tools.ThePoint.thePoint

/** The rating gate's confidence in a STORED film's TMDB identity, read off the row's own
 *  evidence by the production calibration artefact (`identity-weights.json`). The rows are the
 *  shapes production stores for real title-only matches, right and wrong. */
class StoredIdentityConfidenceSpec extends AnyFlatSpec with Matchers {

  private val calibration = IdentityCalibration.ratingGate
  private val gate        = EvidenceRatingGate(calibration)

  private def tmdb(title: String, original: String, year: Int, runtime: Int, director: String, country: String,
                   english: Option[String] = None) =
    SourceData(title = Some(title), originalTitle = Some(original), englishTitle = english, releaseYear = Some(year),
      runtimeMinutes = Some(runtime), director = Seq(director), countries = Seq(country))

  private def row(tmdbSlot: SourceData, venues: (Cinema, SourceData)*): StoredMovieRecord =
    StoredMovieRecord.synthesised(tmdbSlot.title.get, tmdbSlot.releaseYear, MovieRecord(
      imdbRating = Some(6.8), imdbId = Some(ImdbId("tt1")), filmwebRating = Some(6.7), rottenTomatoes = Some(60), tmdbId = Some(TmdbId(1)),
      data = venues.toMap[Source, SourceData] + (Tmdb -> tmdbSlot)), titleNormalizer)

  private def confidence(stored: StoredMovieRecord): Double =
    StoredIdentityConfidence.of(stored.record, calibration).get

  private def shown(stored: StoredMovieRecord): Boolean = {
    val movie = ReadModelProjection.resolve(stored, titleNormalizer)
    gate(stored, movie) match {
      case same if same == movie                     => true
      case gated if gated == RatingGate.withheld(movie) => false
      case other                                     => fail(s"neither the card nor its withheld form: $other")
    }
  }

  // Kino 1410's Met Opera relay, filed under Cecil B. DeMille's 1949 film by a unique title hit.
  private val samson = row(tmdb("Samson i Dalia", "Samson and Delilah", 1949, 131, "Cecil B. DeMille", "USA",
      english = Some("Samson and Delilah")),
    Kino1410 -> SourceData(title = Some("Samson i dalila | metropolitan opera: live in hd 2026/27"),
      rawTitle = Some("Samson i dalila | metropolitan opera: live in hd 2026/27")))

  "a title-only match no venue's facts back" should "have its ratings withheld" in {
    thePoint {
      confidence(samson) should be < 0.36
      calibration.showsRatings(confidence(samson)) shouldBe false
      shown(samson) shouldBe false
    }
  }

  private val backToTheFuture3 = {
    def venue = SourceData(title = Some("Zurück in die Zukunft III"), rawTitle = Some("Zurück in die Zukunft III"),
      originalTitle = Some("Back to the Future Part III"), releaseYear = Some(1990), runtimeMinutes = Some(118),
      director = Seq("Robert Zemeckis"))
    row(tmdb("Zurück in die Zukunft III", "Back to the Future Part III", 1990, 118, "Robert Zemeckis", "Vereinigte Staaten"),
      KinoIluzjon -> venue, KinoAmondo -> venue)
  }

  "a title-only match its venues corroborate by year, runtime and director" should "keep its ratings" in {
    thePoint {
      calibration.showsRatings(confidence(backToTheFuture3)) shouldBe true
      shown(backToTheFuture3) shouldBe true
    }
  }

  private val donnieDarko = tmdb("Donnie Darko", "Donnie Darko", 2001, 113, "Richard Kelly", "USA", english = Some("Donnie Darko"))
  private def replay = SourceData(title = Some("Donnie Darko"), rawTitle = Some("Donnie Darko w Helios RePlay"),
    originalTitle = Some("Donnie Darko"), runtimeMinutes = Some(117))

  it should "keep them when one venue states the year and director and the rest only a runtime" in {
    val stored = row(donnieDarko, HeliosBiala -> replay, HeliosBlueCity -> replay,
      KinoIluzjon -> SourceData(title = Some("Donnie Darko"), originalTitle = Some("Donnie Darko"), releaseYear = Some(2001),
        runtimeMinutes = Some(117), director = Seq("Richard Kelly"), countries = Seq("USA", "Kanada")))
    thePoint {
      shown(stored) shouldBe true
    }
  }

  it should "keep them on a venue's runtime and original title alone (a detail page's facts)" in {
    thePoint {
      shown(row(donnieDarko, HeliosBiala -> replay)) shouldBe true
    }
  }

  "a film one venue lists by its exact title and nothing else" should "have its ratings withheld: an exact title alone is what a namesake also has" in {
    // Neither corroborated nor contradicted. Without the search that concluded it (not stored),
    // the calibration's probability for an exact title and no other fact is below the display
    // threshold — the same evidence the Samson relay had against a namesake.
    val bare = row(tmdb("Zawieście czerwone latarnie", "大红灯笼高高挂", 1991, 125, "张艺谋", "Chiny"),
      KinoAmondo -> SourceData(title = Some("Zawieście czerwone latarnie"), rawTitle = Some("Zawieście czerwone latarnie")))
    thePoint {
      calibration.showsRatings(confidence(bare)) shouldBe false
      shown(bare) shouldBe false
    }
  }

  it should "keep them once a second venue publishes the year and runtime, even under a different director script" in {
    val corroborated = row(tmdb("Zawieście czerwone latarnie", "大红灯笼高高挂", 1991, 125, "张艺谋", "Chiny"),
      KinoAmondo -> SourceData(title = Some("Zawieście czerwone latarnie")),
      KinoPort -> SourceData(title = Some("Zawieście czerwone latarnie"), originalTitle = Some("Da hong deng long gao gao gua"),
        releaseYear = Some(1991), runtimeMinutes = Some(125), director = Seq("Zhang Yimou")))
    thePoint {
      shown(corroborated) shouldBe true
    }
  }

  "a row with no TMDB record" should "have no confidence, and keep whatever ratings it has" in {
    val noTmdb = samson.copy(record = samson.record.copy(tmdbId = None, data = samson.record.data - Tmdb))
    thePoint {
      StoredIdentityConfidence.of(noTmdb.record, calibration) shouldBe None
      shown(noTmdb) shouldBe true
    }
  }

  "the stored-evidence measures" should "take rank and rivals from the listing title's stored search, and leave them out without one" in {
    val film    = StoredIdentityConfidence.film(samson.record.data(Tmdb))
    val listing = StoredIdentityConfidence.listing(samson.record.data(Kino1410))
    val none    = StoredIdentityConfidence.measures(film, "Kino 1410", listing, Nil, Nil)
    none.keySet intersect IdentityMeasures.RankingPriors shouldBe empty
    none.keySet should contain allOf ("title", "year.distance", "director", "runtime.delta", "venues.corroborating")
    val searched = StoredIdentityConfidence.measures(film, "Kino 1410", listing, Nil,
      Seq(TitleSearch(IdentityMeasures.key(listing.title), Some(2), 1)))
    thePoint {
      searched.get("search.rank") shouldBe Some(Measure.Number(2))
      searched.get("rivals") shouldBe Some(Measure.Number(1))
      searched.keySet should not contain "popularity.log2"
    }
  }

  // A film a few hundred venues list: titles in three families, some stating the film's year, some its director, some
  // nothing -- every listing measured against the venues sharing its title key.
  private val widelyListed = Film("Shaun das Schaf - Spuk im Kürbisfeld", year = Some(2026),
    directors = Some(Seq("Steve Cox")), runtime = Some(85))
  private def venuesListing(n: Int): Seq[(String, MeasuredListing)] = (1 to n).map { i =>
    val title = Seq("Shaun das Schaf - Spuk im Kürbisfeld", "Shaun das Schaf – Spuk im Kürbisfeld", "SHAUN DAS SCHAF: Spuk im Kürbisfeld")(i % 3)
    s"Kino $i" -> MeasuredListing(title, year = Option.when(i % 4 == 0)(2026), directors = if (i % 5 == 0) Seq("Steve Cox") else Nil,
      runtime = Option.when(i % 2 == 0)(85 + i % 3))
  }

  "a film's confidence" should "be its best listing's, each measured against the venues sharing its title" in {
    val venues   = venuesListing(60)
    val searches = Seq(TitleSearch(IdentityMeasures.key(venues.head._2.title), Some(1), 0))
    val perListing = venues.map { case (venue, l) =>
      val m = StoredIdentityConfidence.measures(widelyListed, venue, l, venues, searches)
      calibration.probability(IdentityMeasures.ListingFilm, m) max
        calibration.probability(IdentityMeasures.ListingFilm, m -- IdentityMeasures.RankingPriors)
    }
    thePoint {
      StoredIdentityConfidence.of(widelyListed, venues, searches, calibration) shouldBe perListing.maxOption
    }
  }

  it should "cost in proportion to its listings, not to their pairs" in {
    assume(tools.ThreadAllocation.supported, "this JVM cannot say what a thread allocated")
    def bytes(n: Int): Long = {
      val venues = venuesListing(n)
      StoredIdentityConfidence.of(widelyListed, venues, Nil, calibration)
      Seq.fill(3)(tools.ThreadAllocation.of(StoredIdentityConfidence.of(widelyListed, venues, Nil, calibration))._2).min
    }
    // four times the venues: four times the work, where every listing asking every other was sixteen
    thePoint {
      bytes(400).toDouble / bytes(100) should be < 6.0
    }
  }

  "the gate's version" should "follow the calibration artefact" in {
    thePoint {
      EvidenceRatingGate(calibration).version shouldBe EvidenceRatingGate(calibration).version
      EvidenceRatingGate(calibration.copy(version = "other")).version should not be EvidenceRatingGate(calibration).version
      EvidenceRatingGate(calibration).version should not be RatingGate.off.version
    }
  }

  // A bare title TMDB's own search for it knows as ONE film — "Osiem i pół" at a small venue, a
  // repertory "Kill Bill" — is what the old title-only rule got right. Measured on the labelled
  // set (docs/design/identity-resolver.md §13.2): rank 1 with no rival, exact title: 2,697
  // corroborated units against 1 contradicted.
  private val lantern = tmdb("Zawieście czerwone latarnie", "大红灯笼高高挂", 1991, 125, "张艺谋", "Chiny")
  private def bareLantern(searches: TitleSearch*) =
    row(lantern.copy(titleSearches = searches), KinoAmondo -> SourceData(title = Some("Zawieście czerwone latarnie"),
      rawTitle = Some("Zawieście czerwone latarnie")))

  "a bare exact title its own TMDB search returned first and alone" should "keep its ratings" in {
    thePoint {
      shown(bareLantern(TitleSearch(IdentityMeasures.key("Zawieście czerwone latarnie"), Some(1), 0))) shouldBe true
    }
  }

  it should "still be withheld when the search returned same-titled rivals: a namesake is as likely" in {
    thePoint {
      shown(bareLantern(TitleSearch(IdentityMeasures.key("Zawieście czerwone latarnie"), Some(1), 2))) shouldBe false
    }
  }

  it should "weigh nothing for a search stored under another listing title" in {
    thePoint {
      shown(bareLantern(TitleSearch("somethingelse", Some(1), 0))) shouldBe false
    }
  }

  "a banner title whose search returned one film" should "stay withheld: uniqueness does not rescue a title the film does not carry" in {
    val unique = samson.copy(record = samson.record.copy(data = samson.record.data.updated(Tmdb,
      samson.record.data(Tmdb).copy(titleSearches = Seq(TitleSearch(IdentityMeasures.key(
        "Samson i dalila | metropolitan opera: live in hd 2026/27"), Some(1), 0))))))
    thePoint {
      shown(unique) shouldBe false
    }
  }
}
