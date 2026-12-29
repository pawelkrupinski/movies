package services.identitystaging

import models.{CinemaMovie, KinoApollo, Movie, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.DecisionTrace.{Node, Refusal, Rival}
import services.identity.measures.{Film, Listing, Measure, TmdbGenreId}
import services.identity.staging.StagedFact
import services.identity.vocabulary.{CatalogueId, FilmCast, ListedCast}
import services.movies.SingleCountryNormalizer.titleNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** What the staging screen lists of a listing, a film and a node's trace: each fact under its name, a value held none of left out. */
class StagedEvidenceSpec extends AnyFlatSpec with Matchers {
  private def bare(title: String): Listing = Listing.of(KinoApollo, CinemaMovie(Movie(title), KinoApollo, posterUrl = None, filmUrl = None,
    synopsis = None, cast = Seq.empty, director = Seq.empty, showtimes = Nil), titleNormalizer)

  private def facts(pairs: (String, String)*) = pairs.map { case (name, value) => StagedFact(name, value) }

  "A listing's facts" should "name each one the model holds, in the screen's order" in {
    val listing = bare("Dune").copy(cleanTitle = "Dune clean", searchTitle = Some("Dune search"), properTitle = Some("Dune proper"),
      originalTitle = Some("Dune original"), year = Some(2021), yearUpperBound = Some(2022), performanceYear = Some(2010),
      runtime = Some(155), directors = Seq("Denis Villeneuve", "Second Director"), countries = Seq("PL", "US"), certificate = Some("PG-13"),
      listedCast = ListedCast.of(Seq("Timothée Chalamet", "Zendaya Coleman")),
      catalogueIds = Seq(CatalogueId("tmdb", "438631"), CatalogueId("imdb", "tt1160419")),
      facts = Listing.Facts.WithPage, page = Some("http://page"), poster = Some("http://poster"))
    StagedEvidence.listing(listing) shouldBe facts(
      "title" -> "Dune", "clean title" -> "Dune clean", "search title" -> "Dune search", "proper title" -> "Dune proper",
      "original title" -> "Dune original", "year" -> "2021", "year at most" -> "2022", "performance year" -> "2010", "runtime" -> "155 min",
      "directors" -> "Denis Villeneuve, Second Director", "countries" -> "PL, US", "certificate" -> "PG-13",
      "cast listed" -> "2 name pairs", "catalogue ids" -> "tmdb:438631, imdb:tt1160419", "page facts" -> "read from its page",
      "page" -> "http://page", "poster" -> "http://poster")
  }

  it should "leave out what is not stated: no value, an empty one, an empty list" in {
    val listing = bare("Dune").copy(cleanTitle = "", certificate = Some(""))
    thePoint {
      StagedEvidence.listing(listing) shouldBe facts("title" -> "Dune")
    }
  }

  "A film's facts" should "name each one TMDB states" in {
    val film = Film("Dune", originalTitle = Some("Dune original"), alternativeTitles = Seq("Diuna", "Duna"), year = Some(2021), runtime = Some(155),
      directors = Some(Seq("Denis Villeneuve", "Second Director")), countries = Some(Seq("US", "CA")), popularity = Some(12.34),
      imdbNumber = 1160419, released = Some(java.time.LocalDate.of(2021, 10, 22)), releaseCountries = Some("ATDEPL"),
      alternativeRuntimes = Seq(140, 160), certificates = Some("GB=12A,US=PG-13"), originalLanguage = Some("en"),
      genreBits = Film.genreBitsOf(Seq(TmdbGenreId(878), TmdbGenreId(12))), cast = FilmCast.ofPairs(Seq(Seq(1, 2), Seq(3, 4), Seq(5, 6))))
    StagedEvidence.film(TmdbId(438631), film) shouldBe facts(
      "tmdb" -> "438631", "imdb" -> "tt1160419", "title" -> "Dune", "original title" -> "Dune original", "alternative titles" -> "Diuna, Duna",
      "original language" -> "en", "year" -> "2021", "released" -> "2021-10-22", "runtime" -> "155 min", "other runtimes" -> "140 min, 160 min",
      "directors" -> "Denis Villeneuve, Second Director", "countries" -> "US, CA", "release countries" -> "AT DE PL",
      "certificates" -> "GB=12A,US=PG-13", "genres" -> "Adventure, Science Fiction", "cast billed" -> "3 names", "popularity" -> "12.3")
  }

  it should "say none credited for an empty director list, and leave out what it holds none of" in {
    val film = Film("Dune", directors = Some(Nil), countries = Some(Nil), releaseCountries = Some(""))
    StagedEvidence.film(TmdbId(5), film) shouldBe facts("tmdb" -> "5", "title" -> "Dune", "directors" -> "none credited")
  }

  "A node's trace" should "list its decision, its refusals and its measures by name" in {
    val node = Node(accepted = Some("title-match"), joins = Seq("Rialto|Diuna", "Muza|Diuna"), apart = Seq("Amok|Belle"),
      measures = Map("zeta" -> Measure.Number(2.0), "alpha" -> Measure.Category("same"), "mid" -> Measure.Number(0.12345),
        "gone" -> Measure.Missing("listing")),
      candidate = Some(TmdbId(5)),
      refusals = Seq(Refusal("rule-a", "too weak", Some(TmdbId(6)), "p 20% < 40%"), Refusal("rule-b", "no year")),
      searched = Seq("title \"Dune\""), candidates = Seq("5 Dune"), blocker = Some("a namesake"), score = Some(0.912),
      runnerUp = Some(Rival(TmdbId(6), 0.4)))
    val titled = StagedEvidence.node(models.ListingKey.Published("Kino Muza", "Diuna", None, Nil), node, id => Option.when(id == TmdbId(5))("Dune"),
      decidedBy = Some("title-rule"), stage = Some("model"))
    titled.venue shouldBe "Kino Muza"
    titled.rawTitle shouldBe "Diuna"
    titled.facts shouldBe facts(
      "decided by" -> "title-rule", "stage" -> "model", "candidate" -> "tmdb 5 Dune", "score" -> "91.2%", "runner-up" -> "tmdb 6 at 40.0%",
      "accepted" -> "title-match", "joins" -> "Rialto|Diuna, Muza|Diuna", "kept apart" -> "Amok|Belle", "blocker" -> "a namesake",
      "searched" -> "title \"Dune\"", "candidates" -> "5 Dune",
      "refused" -> "rule-a: too weak (tmdb 6) — p 20% < 40%", "refused" -> "rule-b: no year",
      "measure alpha" -> "same", "measure gone" -> "missing on the listing", "measure mid" -> "0.123", "measure zeta" -> "2")
  }

  it should "list only what it holds" in {
    StagedEvidence.node(models.ListingKey.Published("V", "T", None, Nil), Node(None, Nil, Nil), _ => None).facts shouldBe Nil
  }
}
