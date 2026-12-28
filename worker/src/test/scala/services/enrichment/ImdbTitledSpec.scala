package services.enrichment

import models.ImdbId
import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.identity.ComposedSearches

/** Which of IMDb's suggestions it lists under a title in some language (`ComposedSearches.listedUnder`), read from recorded
 *  suggestion and title answers. */
class ImdbTitledSpec extends AnyFlatSpec with Matchers {
  
  "IMDb's titles of a film" should "list its own, its original and every AKA, each once" in {
    val titles = ImdbClient.titlesIn(Json.parse(FixtureFile.resource("/fixtures/imdb/akas_compostelle_polish_title.json")))
    titles.take(2) shouldBe Seq("Santiago: The Camino Therapy", "Compostelle")
    titles should contain("Camino dla opornych")
    titles.distinct shouldBe titles
  }

  "The suggestions IMDb lists under a title" should "keep one displayed under it, accents aside, without asking its titles" in {
    // "Kuźma" (PL): IMDb displays tt43338336 as "Kuzma", which IS the title once accents are off.
    val movies = ImdbClient.movieSuggestions(Json.parse(FixtureFile.resource("/fixtures/imdb/suggestion_kuzma.json")))
    ComposedSearches.listedUnder("Kuźma", movies, _ => fail("asked titles of a suggestion displayed under the title")) shouldBe Some(Seq(ImdbId("tt43338336")))
  }

  it should "keep one whose AKA is the title, drop one whose titles are not, and be unknown while titles are" in {
    val movies = ImdbClient.movieSuggestions(Json.parse(FixtureFile.resource("/fixtures/imdb/suggestion_camino_dla_opornych.json")))
    val akas   = ImdbClient.titlesIn(Json.parse(FixtureFile.resource("/fixtures/imdb/akas_compostelle_polish_title.json")))
    ComposedSearches.listedUnder("Camino dla opornych", movies, id => Some(if id == ImdbId("tt39814688") then akas else Seq("Something Else"))) shouldBe Some(Seq(ImdbId("tt39814688")))
    ComposedSearches.listedUnder("Camino dla opornych", movies, _ => None) shouldBe None
    ComposedSearches.listedUnder("Camino", movies, id => Some(if id == ImdbId("tt39814688") then akas else Nil)) shouldBe Some(Nil)
  }

  /** DE Caligari FilmBühne's "ES (ULRICH SCHAMONI)" (recording 38713274617, the same URL): IMDb suggests the director
   *  the title closes on ahead of any film — what `services.identity.TitleCredit` reads its credit by. People known first
   *  for anything else (Ulricha Mouyema, "Actress, …"; a choir, "Self, …") are no director; films are no person. */
  "The people IMDb suggests for a title" should "be read as directors only when it knows them first for directing" in {
    val js = Json.parse(FixtureFile.resource("/fixtures/imdb/suggestion_es_ulrich_schamoni.json"))
    ImdbClient.directorSuggestions(js) shouldBe Seq("Ulrich Schamoni", "Ulrike Schamoni")
    ImdbClient.suggestedIn(js).movies.map(_.id) shouldBe empty
  }
}
