package services.cinemas

import clients.tools.{FakeHttpFetch, FixtureFile, ScriptedByUrlHttpFetch}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.CharlieMonroeClient

/** Mutation-targeted edges of [[CharlieMonroeClient]]: the whole recorded kinomalta.pl listing with every film page the
 *  listing links (the 08-06-2026 capture) read end to end -- the countries and directors they give the films -- and
 *  the listing with its card posters or its structured-data images cut. */
class CharlieMonroeEnrichEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {
  private val Listing = FixtureFile.read("test/resources/fixtures/08-06-2026/kinomalta.pl/seanse")

  private def only(html: String) = new CharlieMonroeClient(new ScriptedByUrlHttpFetch(url => if url == "https://kinomalta.pl/seanse" then html else "")).fetch()

  "CharlieMonroeClient.fetch" should "give each film the countries and directors of its recorded film page" in {
    val films = new CharlieMonroeClient(new FakeHttpFetch("08-06-2026")).fetch()
    def film(title: String) = films.find(_.movie.title == title).value
    film("Werdykt").director shouldBe Seq("David Merriman", "Jim Sheridan")
    film("Werdykt").movie.countries shouldBe Seq("Ireland", "Luxembourg")
    film("Prosta historia").director shouldBe Seq("David Lynch")
    film("Prosta historia").movie.countries shouldBe Seq("United States of America", "United Kingdom", "France")
    film("Bez wyjścia").director shouldBe Seq("Chan-wook Park")
    film("Bez wyjścia").movie.countries shouldBe Seq("South Korea", "France")
    film("Wartość sentymentalna").movie.countries shouldBe
      Seq("Turkey", "Norway", "France", "Denmark", "Sweden", "Germany", "United Kingdom")
  }

  it should "keep the listing's film, with no facts, when its film page is unreadable, and read no pages for a listing linking none" in {
    val films = only(Listing)
    films should not be empty
    films.flatMap(_.director) shouldBe empty
    films.flatMap(_.movie.countries) shouldBe empty
    val asked = new java.util.concurrent.CopyOnWriteArrayList[String]()
    val unlinked = Listing.replace("a href=\"https://kinomalta.pl/movies/", "a data-x=\"https://kinomalta.pl/movies/")
    new CharlieMonroeClient(new ScriptedByUrlHttpFetch(url => { asked.add(url); if url == "https://kinomalta.pl/seanse" then unlinked else "" })).fetch()
    asked.toArray.toSeq shouldBe Seq("https://kinomalta.pl/seanse")
  }

  it should "drop the card synopsis's trailing ellipsis" in {
    val faraon = only(Listing).flatMap(_.synopsis)
    faraon should not be empty
    faraon.filter(_.endsWith("...")) shouldBe empty
    faraon.exists(_.endsWith("propozycja")) shouldBe true
  }

  it should "fall back from a card's poster to the structured data's image, and to none when that is empty" in {
    val noCardPosters = Listing.replace("data-src=", "data-x=")
    val fromJsonLd    = only(noCardPosters).flatMap(_.posterUrl)
    fromJsonLd should not be empty
    all(fromJsonLd) should startWith("https://www.kinomalta.pl/wp-content/uploads/")

    val emptied = noCardPosters.replaceAll("\"image\":\"https:[^\"]*\"", "\"image\":\"\"")
    only(emptied).flatMap(_.posterUrl) shouldBe empty
  }

  it should "read the film pages on threads named charlie-monroe-detail" in {
    val recorded = new FakeHttpFetch("08-06-2026")
    val threads  = new java.util.concurrent.ConcurrentHashMap[String, String]()
    new CharlieMonroeClient(new ScriptedByUrlHttpFetch(url => { threads.put(url, Thread.currentThread.getName); recorded.get(url) })).fetch()
    import scala.jdk.CollectionConverters.*
    val pages = threads.asScala.collect { case (url, thread) if url != "https://kinomalta.pl/seanse" => thread }
    pages should not be empty
    all(pages) should startWith ("charlie-monroe-detail-fetch-")
  }

  "CharlieMonroeClient's film-page blocks" should "be read whatever more their label and value classes carry" in {
    val client = new CharlieMonroeClient(new FakeHttpFetch("08-06-2026"))
    val page   = FixtureFile.read("test/resources/fixtures/08-06-2026/kinomalta.pl/movies/prosta-historia")
    val wider  = page.replace("meta label\">", "meta label wide\">").replace("meta value\">", "meta value wide\">")
    client.parseCountries(wider) shouldBe client.parseCountries(page)
    client.parseDirector(wider) shouldBe Seq("David Lynch")
    client.parseCountries(wider) should not be empty
  }
}
