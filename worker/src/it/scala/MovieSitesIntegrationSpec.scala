package integration

import org.scalatest.ParallelTestExecution
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.enrichment.{MetacriticClient, RottenTomatoesClient}
import tools.RealHttpFetch

/**
 * Live tests for the URL validators. Catches regressions where Metacritic or
 * Rotten Tomatoes change their slug conventions / start blocking our UA /
 * route the canonical path through Cloudflare instead of returning 404.
 *
 * No keys / no auth — both sites answer plain GETimestamp. Tests are independent
 * (each builds its own client + probe) so `ParallelTestExecution` runs the
 * 12 network probes concurrently.
 *
 * Every assertion runs through [[LiveUpstream.orCancel]], which retries a transient 5xx
 * (MC/RT 502 / 503 / Cloudflare-challenge occasionally) and then, if the failure
 * persists, asks whether the site is answering AT ALL before deciding whether to fail.
 * `canonicalUrl` swallows any non-2xx as "slug doesn't exist", so without that second
 * question a sustained block is indistinguishable from a real slug-convention change —
 * and it was the block, twice, on 2026-07-28.
 */
@LiveSites
class MovieSitesIntegrationSpec extends AnyFlatSpec with Matchers with ParallelTestExecution {

  private def probe(url: String): () => Unit = () => { new RealHttpFetch().get(url); () }
  private def metacritic[T](body: => T): T =
    LiveUpstream.orCancel("Metacritic", probe(LiveUpstream.Probes.Metacritic), _root_.tools.Stopwatch.System)(body)
  private def rottenTomatoes[T](body: => T): T =
    LiveUpstream.orCancel("Rotten Tomatoes", probe(LiveUpstream.Probes.RottenTomatoes), _root_.tools.Stopwatch.System)(body)

  /** `found` is the page `expected` names -- or the failure says what a GET of `asked` (the URL the client requests for
   *  it) answered from this runner just now. `canonicalUrl` reads a 404 as "no such page", so its None alone could not
   *  tell a dropped page from one this runner alone was refused: Main #2865's "Moulin Rouge!" was None on CI while the
   *  page answered 200 everywhere else. */
  private def shouldBePage(found: Option[String], expected: String, asked: String): Unit =
    if !found.contains(expected) then {
      val answered = scala.util.Try(new RealHttpFetch().get(asked))
        .fold(e => s"${e.getClass.getSimpleName}: ${e.getMessage}", body => s"${body.length} chars")
      fail(s"$found was not Some($expected); a GET of $asked from here answered: $answered")
    }

  "MetacriticClient.canonicalUrl" should "resolve The Dark Knight to its canonical page" in {
    val c = new MetacriticClient(new RealHttpFetch)
    metacritic {
      shouldBePage(c.canonicalUrl("The Dark Knight"), "https://www.metacritic.com/movie/the-dark-knight",
        "https://www.metacritic.com/movie/the-dark-knight/")
    }
  }

  it should "return None for a clearly bogus title" in {
    val c = new MetacriticClient(new RealHttpFetch)
    metacritic {
      c.canonicalUrl("totally not a real movie xyz12345") shouldBe None
    }
  }

  it should "return None via urlFor when canonical 404s (search URLs never persisted)" in {
    val c = new MetacriticClient(new RealHttpFetch)
    metacritic {
      c.urlFor("totally not a real movie xyz12345") shouldBe None
    }
  }

  // Regression: MC keeps `!` in slugs — stripping it produced 404 for
  // Yu-Gi-Oh!, Airplane!, Moulin Rouge!, etc. MC drops individual pages while its
  // search still lists them (Yu-Gi-Oh! 404'd from 2026-09-27, Airplane! by
  // 2026-10-21), so the probe uses a film whose `!` page is live: Moulin Rouge!.
  it should "preserve '!' when building the slug (Moulin Rouge!)" in {
    val c = new MetacriticClient(new RealHttpFetch)
    metacritic {
      shouldBePage(c.canonicalUrl("Moulin Rouge!"), "https://www.metacritic.com/movie/moulin-rouge!",
        "https://www.metacritic.com/movie/moulin-rouge!/")
    }
  }

  "RottenTomatoesClient.canonicalUrl" should "resolve The Dark Knight" in {
    val c = new RottenTomatoesClient(new RealHttpFetch)
    rottenTomatoes {
      shouldBePage(c.canonicalUrl("The Dark Knight"), "https://www.rottentomatoes.com/m/the_dark_knight",
        "https://www.rottentomatoes.com/m/the_dark_knight")
    }
  }

  it should "return None for a clearly bogus title" in {
    val c = new RottenTomatoesClient(new RealHttpFetch)
    rottenTomatoes {
      c.canonicalUrl("totally not a real movie xyz12345") shouldBe None
    }
  }

  it should "return None via urlFor when canonical 404s (search URLs never persisted)" in {
    val c = new RottenTomatoesClient(new RealHttpFetch)
    rottenTomatoes {
      c.urlFor("totally not a real movie xyz12345") shouldBe None
    }
  }

  // Regression: RT drops the leading "the_" — /m/the_sting 404s but /m/sting
  // is the real page. The candidate-slug logic should follow the redirect.
  it should "resolve 'The Sting' to /m/sting (article-stripped) on RT" in {
    val c = new RottenTomatoesClient(new RealHttpFetch)
    rottenTomatoes {
      shouldBePage(c.canonicalUrl("The Sting"), "https://www.rottentomatoes.com/m/sting", "https://www.rottentomatoes.com/m/sting")
    }
  }

  it should "resolve 'The Phantom of Liberty' to /m/phantom_of_liberty on RT" in {
    val c = new RottenTomatoesClient(new RealHttpFetch)
    rottenTomatoes {
      shouldBePage(c.canonicalUrl("The Phantom of Liberty"), "https://www.rottentomatoes.com/m/phantom_of_liberty",
        "https://www.rottentomatoes.com/m/phantom_of_liberty")
    }
  }

  // ── Live search-page fallback + score scrape ───────────────────────────────
  //
  // These exercise the new RT scraper paths against the real site (regression
  // catch for layout changes — see MetacriticClient's parallel coverage).

  "RottenTomatoesClient.urlFor" should "fall through to the search-page scrape and pick the year-correct cut" in {
    val c = new RottenTomatoesClient(new RealHttpFetch)
    rottenTomatoes {
      // "Top Gun" has multiple cuts. Year=1986 should land on /m/top_gun even
      // if the canonical slug probe doesn't immediately disambiguate.
      c.urlFor("Top Gun", None, Some(1986)) shouldBe
        Some("https://www.rottentomatoes.com/m/top_gun")
    }
  }

  "RottenTomatoesClient.scoreFor" should "scrape the Tomatometer for a well-known film" in {
    val c = new RottenTomatoesClient(new RealHttpFetch)
    rottenTomatoes {
      // Catastrophe-detection only: assert we got *some* numeric value in a
      // sensible band, not a specific number that RT could legitimately update.
      c.scoreFor("https://www.rottentomatoes.com/m/the_dark_knight")
        .exists(s => s >= 80 && s <= 100) shouldBe true
    }
  }

  it should "return None for a bogus /m/ slug" in {
    val c = new RottenTomatoesClient(new RealHttpFetch)
    rottenTomatoes {
      c.scoreFor("https://www.rottentomatoes.com/m/totally_not_a_real_movie_xyz12345") shouldBe None
    }
  }
}
