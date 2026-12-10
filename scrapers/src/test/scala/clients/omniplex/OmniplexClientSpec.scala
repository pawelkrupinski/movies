package clients.omniplex

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.ScrapeHorizon
import services.cinemas.uk.{OmniplexClient, OmniplexParser}

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of Omniplex Bangor (`omniplexcinemas.co.uk/cinema/showtimes/bangor`, 2026-12-03 evening:
 * the venue's page, which prints today with none left, and one page for each of the 40 days of its calendar; the head,
 * menus, popups, filters and the about text removed, leading whitespace dropped, nothing else altered). NEVER hits the
 * network.
 */
class OmniplexClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at       = Instant.parse("2026-12-03T10:00:00Z")
  private val today    = LocalDate.of(2026, 12, 3)
  private val venue    = "https://www.omniplexcinemas.co.uk/cinema/showtimes/bangor"
  private val calendar = LocalDate.of(2026, 12, 4) -> LocalDate.of(2027, 5, 25)   // the page's own first and last day

  private val queue = new ConcurrentLinkedQueue[String]
  private val counting = new FakeHttpFetch("omniplex") {
    override def get(url: String): String = { queue.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new OmniplexClient(counting, venue, UkRoster("OmniplexBangor"), () => at).fetch()
  private val asked: Seq[String]      = queue.asScala.toSeq
  private val days: Seq[LocalDate]    = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted
  private val home: String            = counting.get(venue)

  "an Omniplex venue" should "read its calendar, then one page for each of its days, and no day it has no screening on" in {
    val calendarDays = OmniplexParser.calendar(home)
    calendarDays should have size 40
    (calendarDays.head, calendarDays.last) shouldBe calendar
    asked should have size 41
    asked.head shouldBe venue
    asked.tail shouldBe calendarDays.map(day => s"$venue?action=processFilters&filterDate=$day")
    days shouldBe calendarDays   // every day of the calendar has its screenings, and nothing lies elsewhere
  }

  it should "reach the event cinema its calendar names months past the fortnight's programme" in {
    days.max shouldBe LocalDate.of(2027, 5, 25)
    val ballet = films.find(_.movie.title == "Romeo & Juliet - LIVE - The Royal Ballet 26-27").value
    ballet.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 5, 25, 19, 15))
    days.count(_.isAfter(LocalDate.of(2027, 1, 31))) should be > 3
    days.foreach(ScrapeHorizon.includes(today)(_) shouldBe true)
  }

  it should "give each film once, with every screening of every day, its room, booking link and the facts the page prints" in {
    films.map(_.filmUrl.value).distinct should have size films.size
    val focker = films.find(_.movie.title == "Focker-In-Law").value
    focker.movie.runtimeMinutes shouldBe Some(105)
    focker.movie.genres shouldBe Seq("Comedy", "Romance")
    focker.ageRating shouldBe Some("12A")
    focker.filmUrl shouldBe Some("https://www.omniplexcinemas.co.uk/cinema/movie/focker-in-law")
    focker.posterUrl.value should startWith ("https://www.omniplexcinemas.co.uk/cms/")
    focker.synopsis.value should include ("Ben Stiller")
    focker.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=vyISuWUWcFs")
    focker.showtimes.map(_.dateTime.toLocalDate).distinct.size should be > 5
    val first = focker.showtimes.minBy(_.dateTime)
    first.dateTime shouldBe LocalDateTime.of(2026, 12, 4, 13, 0)
    first.room shouldBe Some("Screen 5")
    first.bookingUrl.value should startWith ("https://www.omniplexcinemas.co.uk/booking/seats/bangor/")
  }

  it should "mark a subtitled screening" in {
    val subtitled = films.flatMap(_.showtimes).filter(_.format.contains("Subtitled"))
    subtitled should have size 3
    subtitled.flatMap(_.room) should contain only ("Screen 5", "Screen 8")
  }

  it should "ask for each day other than the one it holds, within the horizon" in {
    val week = (0 until 5).map(today.plusDays(_))
    OmniplexParser.daysToAsk(week, week(1), ScrapeHorizon.includes(week(0))) shouldBe Seq(week(0), week(2), week(3), week(4))
    OmniplexParser.daysToAsk(Seq(today, today.plusDays(731)), today, ScrapeHorizon.includes(today)) shouldBe Seq.empty
  }

  it should "refuse a page that is no longer the Omniplex template, and one that ignores the day asked for" in {
    an [IllegalStateException] should be thrownBy OmniplexParser.calendar("<html></html>")
    an [IllegalStateException] should be thrownBy OmniplexParser.shownDay("<html></html>")
    val ignoring = new FakeHttpFetch("omniplex") { override def get(url: String): String = super.get(venue) }
    an [IllegalArgumentException] should be thrownBy new OmniplexClient(ignoring, venue, UkRoster("OmniplexBangor"), () => at).fetch()
  }
}
