package services.enrichment

import clients.tools.{FailingHttpFetch, FixtureFile}
import models.ImdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.RoutingHttpFetch

/** The suggestion endpoint's movies, as the identity resolver's candidate path reads them: none for a blank title
 *  (which asks IMDb nothing), IMDb's own order otherwise. */
class ImdbSuggestedMoviesSpec extends AnyFlatSpec with Matchers {

  "a blank title" should "ask IMDb nothing, whichever way it is read" in {
    val unreachable = new ImdbClient(http = new FailingHttpFetch((_, _) => new RuntimeException("no request expected")))
    unreachable.findId("  ", Some(2026)) shouldBe None
    unreachable.suggestedIds("  ") shouldBe Nil
    unreachable.suggestedMovies("  ") shouldBe Nil
    unreachable.suggestionsFor("  ") shouldBe ImdbClient.Suggested(Nil, Nil)
  }

  "a title IMDb knows" should "be offered with the movies IMDb suggests, read from its recorded answer" in {
    val recorded = FixtureFile.resource("/fixtures/imdb/suggestion_mortal_kombat_ii.json")
    val imdb     = new ImdbClient(http = RoutingHttpFetch.getOnly(Seq("v3.sg.media-imdb.com/suggestion/" -> recorded)))
    imdb.suggestedMovies("Mortal Kombat II").map(_.id) should contain (ImdbId("tt17490712"))
    imdb.suggestionsFor("Mortal Kombat II").movies shouldBe imdb.suggestedMovies("Mortal Kombat II")
  }
}
