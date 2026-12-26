package clients.savoy

import clients.tools.FixtureFile
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.uk.SavoyClient

import java.time.LocalDate

/** The edges of [[SavoyClient.parse]] over the recorded Ritz Workington `WhatsOn` page: the page cut or one
 *  value of it changed at a time. */
class SavoyParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {
  private val Base  = "https://theritzcinema.co.uk/TheRitzWorkington.dll/"
  private val Today = LocalDate.of(2026, 11, 16)
  private val Page  = FixtureFile.read("test/resources/fixtures/savoy/theritzcinema.co.uk/TheRitzWorkington.dll/WhatsOn")
  private def parse(html: String) = SavoyClient.parse(html, Base, UkRoster("PhoenixCinemaEastFinchley"), Today)
  private def rocky(html: String) = parse(html).find(_.movie.title == "I Play Rocky").value

  "SavoyClient.parse" should "refuse a page without the Events literal, naming the template change" in {
    val error = the[IllegalArgumentException] thrownBy parse(Page.replace("var Events =", "var Other ="))
    error.getMessage should include ("no 'var Events =' literal in the page")
  }

  it should "refuse a page whose Events literal never closes" in {
    val cut = Page.take(Page.indexOf("var Events =") + 400)
    (the[IllegalArgumentException] thrownBy parse(cut)).getMessage shouldBe "the 'var Events' literal never closes"
  }

  it should "read a zero running time as none" in {
    rocky(Page).movie.runtimeMinutes shouldBe Some(128)
    rocky(Page.replace("\"RunningTime\":128", "\"RunningTime\":0")).movie.runtimeMinutes shouldBe None
  }

  it should "keep an absolute booking address as it is and join a relative one to the site" in {
    rocky(Page).showtimes.head.bookingUrl.value should startWith (Base + "Booking?Booking=")
    val absolute = Page.replaceFirst("\"URL\":\"Booking\\?", "\"URL\":\"https://tickets.example.org/Booking?")
    rocky(absolute).showtimes.head.bookingUrl.value should startWith ("https://tickets.example.org/Booking?")
  }
}
