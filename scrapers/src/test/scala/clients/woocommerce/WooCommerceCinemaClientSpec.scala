package clients.woocommerce

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.WooCommerceCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Replays the REAL answers of North Bay Playhouse's WordPress REST API (2026-12-04): its `films` product category and 19 of the
 * 46 products in it (the fields the reader asks for, the poster's embed cut to its URL). NEVER hits the network.
 */
class WooCommerceCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://northbayplayhouse.co.uk"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("woocommerce") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new WooCommerceCinemaClient(http, origin, UkRoster("HollywoodPlazaScarborough"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "North Bay Playhouse" should "read the category, then its one page of products" in {
    asked.asScala.toSeq shouldBe Seq(
      s"$origin${WooCommerceCinemaClient.CategoryRequest}",
      s"$origin${WooCommerceCinemaClient.productsRequest(23, 1)}")
  }

  it should "list each upcoming screening of a film as one film, leaving out past days and products that are no film" in {
    films.map(_.movie.title) should contain theSameElementsAs Seq("SPIDER-MAN: BRAND NEW DAY Extended full version", "Nosferatu (1922)", "Dune: Part Three",
      "The Hunger Games: Sunrise on the Reaping", "Wild Horse Nine")
    film("Wild Horse Nine").showtimes.map(_.dateTime) shouldBe
      Seq(LocalDateTime.of(2026, 12, 4, 19, 0), LocalDateTime.of(2026, 12, 5, 19, 0), LocalDateTime.of(2026, 12, 6, 13, 0))
    film("Dune: Part Three").showtimes.map(_.dateTime.toLocalDate.toString) shouldBe Seq("2027-01-15", "2027-01-16", "2027-01-17")
  }

  it should "carry each screening's product page as its booking link, and the film's certificate, running time, synopsis and poster" in {
    val wild = film("Wild Horse Nine")
    wild.showtimes.head.bookingUrl.value shouldBe "https://northbayplayhouse.co.uk/product/wild-horse-nine-2026-12-04-19-00/"
    wild.ageRating shouldBe Some("15")
    wild.movie.runtimeMinutes shouldBe Some(118)
    wild.synopsis.value should startWith ("Martin McDonagh")
    wild.posterUrl.value should startWith ("https://northbayplayhouse.co.uk/wp-content/uploads/")
    film("Dune: Part Three").ageRating shouldBe None
  }

  it should "fail the scrape on a site with no films category" in {
    val shell = new FakeHttpFetch("woocommerce") { override def get(url: String): String = "[]" }
    an[IllegalStateException] should be thrownBy new WooCommerceCinemaClient(shell, origin, UkRoster("HollywoodPlazaScarborough"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }

  it should "fail the scrape, not truncate, when the last page it may read is still full" in {
    val full = "[" + Seq.fill(WooCommerceCinemaClient.PageSize)("{}").mkString(",") + "]"
    val endless = new FakeHttpFetch("woocommerce") { override def get(url: String): String = if (url.contains("slug=films")) """[{"id":23}]""" else full }
    an[IllegalArgumentException] should be thrownBy new WooCommerceCinemaClient(endless, origin, UkRoster("HollywoodPlazaScarborough"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }
}
