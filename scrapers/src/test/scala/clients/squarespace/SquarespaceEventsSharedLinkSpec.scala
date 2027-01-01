package clients.squarespace

import clients.tools.FakeHttpFetch
import models.{TimeZones, UsRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.us.SquarespaceEventsClient

import java.time.{LocalDate, LocalDateTime}

/** Replays a 2027-01-01 capture of https://www.acmescreeningroom.org/now-playing?format=json, where two events of one film
 *  carry the same OvationTix production and a donation event carries no production at all: the events an own booking link
 *  cannot be read for, which book through their event page. */
class SquarespaceEventsSharedLinkSpec extends AnyFlatSpec with Matchers with OptionValues with _root_.clients.tools.ResultsByTitle {

  private val Site  = "https://www.acmescreeningroom.org"
  private val Acme  = UsRoster.byDisplayName("ACME Screening Room Lambertville")
  protected val results = new SquarespaceEventsClient(new FakeHttpFetch("squarespace-acme-shared-links"), Site, "/now-playing", Acme, TimeZones.UsEastern,
    LocalDate.of(2027, 1, 1)).fetch()

  "SquarespaceEventsClient.fetch" should "book each of a film's two events through its own event page when they share one production link" in {
    val debut = byTitle("The Debut")
    debut.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 23, 17, 0), LocalDateTime.of(2027, 1, 30, 18, 45))
    debut.showtimes.map(_.bookingUrl.value).distinct shouldBe Seq(s"$Site/now-playing/the-debut", s"$Site/now-playing/the-debut-ej88b")
  }

  it should "book through the event's own production when no other event carries it" in {
    byTitle("Artificial").showtimes.head.bookingUrl.value shouldBe "https://ci.ovationtix.com/35991/production/1299965"
  }

  it should "book a donation event, which links no production, through its event page" in {
    val janus = results.find(_.movie.title.startsWith("The Janus Plan")).value
    janus.showtimes.head.bookingUrl.value shouldBe s"$Site/now-playing/the-janus-plan-workshop-skip-quitters-day-and-start-2027-on-purpose"
  }
}
