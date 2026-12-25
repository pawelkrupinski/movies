package services.movies

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.movies.SingleCountryNormalizer.titleNormalizer

/** Boot order (CLAUDE.md, "No IO at construction"): building the cache reads nothing of its store; the root's boot step,
 *  `bootHydrated()`, reads the corpus before anything is served from it. */
class CaffeineMovieCacheBootSpec extends AnyFlatSpec with Matchers {

  "a CaffeineMovieCache" should "read its store at the boot step, never while it is built" in {
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = titleNormalizer), normalizer = titleNormalizer,
      clock = _root_.tools.SpecClock.Pinned, stringPool = new _root_.models.StringPool)
    cache.hydrated shouldBe false
    cache.bootHydrated().hydrated shouldBe true
  }
}
