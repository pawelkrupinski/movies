package clients.helios

import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import models.CinemaMovie
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.{HeliosClient, HeliosVenues}
import services.movies.SingleCountryNormalizer.titleNormalizer

/** Mutation-targeted edges of the film [[HeliosClient]] lists from the REST feed alone ("Mortal Kombat II - UA", which the
 *  repertoire page does not list): the recorded Poznan scrape with that film's REST body edited (a page slug). */
class HeliosRestOnlyEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val recorded = new FakeHttpFetch("helios/rest-enrichment")
  private val movieId  = "9be5fc32-7e07-44a6-925c-81ea7d77f614"

  private def scrape(edit: JsObject => JsObject): Seq[CinemaMovie] =
    new HeliosClient(new ScriptedByUrlHttpFetch(url => if url.endsWith(s"/api/movie/$movieId") then Json.stringify(edit(Json.parse(recorded.get(url)).as[JsObject])) else recorded.get(url)),
      titles = titleNormalizer, today = _root_.tools.SpecClock.PinnedDay).fetch()

  "a film only the REST feed lists" should "link its page by the slug, and each screening to its booking, in this cinema" in {
    val film = scrape(_ + ("slug" -> JsString("mortal-kombat-ii-ua"))).find(_.movie.title == "Mortal Kombat II - UA").value
    film.filmUrl.value shouldBe s"${HeliosVenues.Poznan.baseUrl}/filmy/mortal-kombat-ii-ua"
    film.showtimes.map(_.bookingUrl.value).foreach(_ should fullyMatch regex s"https://bilety\\.helios\\.pl/screen/[0-9a-f-]{36}\\?cinemaId=${HeliosVenues.Poznan.sourceId}")
  }
}
