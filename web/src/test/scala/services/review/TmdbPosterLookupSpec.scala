package services.review

import models.TmdbId
import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.PosterAnswers

import java.util.Locale

/** A review card's TMDB poster looked up live (dev only), over TMDB's recorded answer for "Howl's Moving Castle" (4935). */
class TmdbPosterLookupSpec extends AnyFlatSpec with Matchers {
  import TmdbPosterLookupSpec.*

  "a film's TMDB poster" should "be its poster_path at the size the review cards show, asked of TMDB once" in {
    val fetch  = http
    val lookup = new TmdbPosterLookup(fetch, settings.TmdbApiKey("k"))
    lookup.poster(TmdbId(4935), Locale.forLanguageTag("pl-PL")) shouldBe Some(HowlsPoster)
    lookup.poster(TmdbId(4935), Locale.forLanguageTag("pl-PL"))
    fetch.calls.map(_._2) shouldBe Seq("https://api.themoviedb.org/3/movie/4935?language=pl-PL&api_key=k")
  }

  it should "be none for a film TMDB no longer has" in {
    lookup.poster(TmdbId(1575247), Locale.UK) shouldBe None
  }

  it should "be none while TMDB fails for the moment, and asked again the next time" in {
    var failing = true
    val fetch = new clients.tools.ScriptedByUrlHttpFetch(url =>
      if failing then throw new tools.HttpStatusException(429, "GET", url, None) else HowlsAnswer)
    val lookup = new TmdbPosterLookup(fetch, settings.TmdbApiKey("k"))
    lookup.poster(TmdbId(4935), Locale.UK) shouldBe None
    failing = false
    lookup.poster(TmdbId(4935), Locale.UK) shouldBe Some(HowlsPoster)
  }
}

object TmdbPosterLookupSpec {
  /** TMDB's recorded `/movie/4935` answer ("Howl's Moving Castle"). */
  val HowlsAnswer: String =
    FixtureFile.resource("/review/tmdb-movie-4935.json")
  /** TMDB answering `/movie/4935` as recorded, every other film 404. */
  def http: tools.RoutingHttpFetch =
    new tools.RoutingHttpFetch(Seq("/3/movie/4935?" -> HowlsAnswer), getOnly = true, unroutedIsNotFound = true)
  def lookup: TmdbPosterLookup = new TmdbPosterLookup(http, settings.TmdbApiKey("k"))
  val HowlsPoster = s"${PosterAnswers.FilmPosterBase}/13kOl2v0nD2OLbVSHnHk8GUFEhO.jpg"
}
