package clients.admitone

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.atomic.AtomicInteger

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{AdmitOneClient, AdmitOneLayout, AdmitOneScheduleParser}
import tools.HttpFetch

/**
 * Replays REAL captured Admit One venue pages (2026-12-03; whole day panels or film cards removed, nothing else
 * altered): Arc Cinema Rotherham and Blackpool (`<town>.arccinema.co.uk/`), Movie House Coleraine
 * (`moviehouse.co.uk/coleraine/whatson`) and Merlin Scala Prestatyn (`prestatyn.merlincinemas.co.uk/`). NEVER hits the
 * network.
 */
class AdmitOneClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-03T10:00:00Z")
  private val today = LocalDate.of(2026, 12, 3)
  private val fixtures = new FakeHttpFetch("admitone")

  private def client(url: String, layout: AdmitOneLayout, venue: String, http: HttpFetch = fixtures, now: Instant = at) =
    new AdmitOneClient(http, url, layout, UkRoster(venue), () => now)

  private val rotherham = client("https://rotherham.arccinema.co.uk/", AdmitOneLayout.Panels, "ArcCinemaRotherham").fetch()
  private val blackpool = client("https://blackpool.arccinema.co.uk/", AdmitOneLayout.Panels, "ArcCinemaBlackpool").fetch()
  private val coleraine = client("https://moviehouse.co.uk/coleraine/whatson", AdmitOneLayout.Panels, "MovieHouseColeraine").fetch()
  private val barnsley  = client("https://barnsley.parkwaycinemas.co.uk/", AdmitOneLayout.Panels, "ParkwayBarnsley").fetch()
  private val prestatyn = client("https://prestatyn.merlincinemas.co.uk/", AdmitOneLayout.FullSchedule, "MerlinScalaPrestatyn").fetch()

  private val dorchester = client("https://dorchester.picturedromecinemas.co.uk/whatson", AdmitOneLayout.Panels, "PlazaCinemaDorchester").fetch()
  private val wareham    = client("https://www.therex.co.uk/whatson", AdmitOneLayout.Panels, "TheRexCinemaWareham").fetch()
  private val liphook    = client("https://www.thelivingroomcinema.co.uk/whatson", AdmitOneLayout.Panels, "TheLivingRoomCinemaLiphook").fetch()
  private val torquay    = client("https://torquay.merlincinemas.co.uk/", AdmitOneLayout.FullSchedule, "NewCentralCinemaTorquay").fetch()

  private val dome    = client("https://www.domecinema.co.uk/whatson/all", AdmitOneLayout.AllFilms, "DomeWorthing").fetch()
  private val genesis = client("https://www.genesiscinema.co.uk/whatson/all", AdmitOneLayout.AllFilms, "GenesisTowerHamlets").fetch()

  private val penistone  = client("https://penistoneparamount.co.uk/whatson/all", AdmitOneLayout.AllFilms, "ParamountPenistone").fetch()
  private val station    = client("https://stationcinema.com/whatson/all", AdmitOneLayout.AllFilms, "StationCinemaRichmond").fetch()
  private val wotton     = client("https://wottoncinema.com/whatson/all", AdmitOneLayout.AllFilms, "ElectricPictureHouseWottonUnderEdge").fetch()
  // Orion's tabs read "Today", "Tomorrow": relative to the day they were captured, 2026-12-04.
  private val capturedOn = Instant.parse("2026-12-04T10:00:00Z")
  private val dereham    = client("https://oriondereham.co.uk/whatson", AdmitOneLayout.Windows1252Panels, "OrionDereham", now = capturedOn).fetch()
  private val burgess    = client("https://orioncinema.com/whatson", AdmitOneLayout.Windows1252Panels, "OrionBurgessHill", now = capturedOn).fetch()
  private val mallard    = client("https://mallardcinema.admit-one.co.uk/whatson/all", AdmitOneLayout.TimesTable, "TheMallardCinemaGuernsey").fetch()

  private def lastDay(films: Seq[models.CinemaMovie]) = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max

  "the all-films layout on Penistone, Station Richmond and Wotton" should "read each venue's far days: the page is the whole programme" in {
    lastDay(penistone) shouldBe LocalDate.of(2027, 5, 30)
    lastDay(station) shouldBe LocalDate.of(2027, 9, 28)
    lastDay(wotton) shouldBe LocalDate.of(2027, 5, 25)
  }

  it should "read a day printed in a paragraph inside its block (Penistone) as one printed in the block itself" in {
    val carol = penistone.find(_.movie.title == "Disney's A Christmas Carol").value
    carol.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 23, 19, 0), LocalDateTime.of(2026, 12, 24, 19, 0))
    carol.showtimes.head.bookingUrl.value shouldBe "https://penistone.admit-one.eu/tickets/?perfCode=8466"
    carol.movie.runtimeMinutes shouldBe Some(96)
    carol.ageRating shouldBe Some("PG")
    station.flatMap(_.showtimes).map(_.bookingUrl.value).distinct.size shouldBe station.flatMap(_.showtimes).size
    wotton.find(_.movie.title.startsWith("Andre Rieu")).value.movie.title should include("\u2019")   // windows-1252 curly apostrophe
  }

  "the Orion panels (Dereham, Burgess Hill)" should "read the day tabs' labels as days, to the last published day, with the venue's accented titles" in {
    dereham.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe today.plusDays(1)   // the 4th
    lastDay(dereham) shouldBe LocalDate.of(2026, 12, 24)
    lastDay(burgess) shouldBe LocalDate.of(2027, 2, 18)
    dereham.map(_.movie.title) should contain("EBENEZER")
    dereham.find(_.movie.title == "EBENEZER").value.showtimes.head.bookingUrl.value should startWith("https://oriondereham.admit-one.co.uk/seats/?perfCode=")
    burgess.flatMap(_.showtimes).map(_.bookingUrl.value).distinct.size shouldBe burgess.flatMap(_.showtimes).size
  }

  "the times-table layout (The Mallard)" should "read every day of a film's table to the last, a sold-out time without a booking link" in {
    lastDay(mallard) shouldBe LocalDate.of(2027, 1, 7)
    val rieu = mallard.find(_.movie.title.startsWith("Andr")).value
    rieu.movie.runtimeMinutes shouldBe Some(165)
    rieu.ageRating shouldBe Some("U")
    rieu.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 5, 15, 15), LocalDateTime.of(2026, 12, 6, 15, 15))
    rieu.showtimes.head.bookingUrl.value shouldBe "https://mallardcinema.admit-one.co.uk/?p=tickets&perfCode=45331"
    rieu.posterUrl.value shouldBe "https://images.admit-one.eu//filmimages/small/109016.jpg"
    val avengers = mallard.find(_.movie.title == "Avengers: Doomsday").value
    avengers.ageRating shouldBe None
    avengers.showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 16, 18, 0)).value.bookingUrl shouldBe None
    avengers.showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 17, 15, 15)).value.bookingUrl.value should endWith("perfCode=45048")
  }

  it should "refuse a page without film times rather than read it as an empty programme" in {
    val blank = new FakeHttpFetch("admitone") { override def getBytes(url: String): Array[Byte] = "<html><body>maintenance</body></html>".getBytes("UTF-8") }
    an[IllegalArgumentException] should be thrownBy client("https://mallardcinema.admit-one.co.uk/whatson/all", AdmitOneLayout.TimesTable, "TheMallardCinemaGuernsey", blank).fetch()
  }

  "the panels layout (Arc)" should "read every kept day's panel: each film with its times, booking links and day" in {
    val days = rotherham.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted
    days.head shouldBe today
    days.last should be > LocalDate.of(2027, 3, 1)   // the far panel is read like the near ones: no near-term-only cut
    val buddy = rotherham.find(_.movie.title == "Buddy").value
    buddy.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 3, 20, 50)
    buddy.showtimes.head.bookingUrl.value shouldBe "https://rotherham.admit-one.co.uk/tickets/?perfCode=34451"
    rotherham.flatMap(_.showtimes).map(_.bookingUrl.value).distinct.size shouldBe rotherham.flatMap(_.showtimes).size
  }

  it should "carry a film's runtime, certificate, poster and page" in {
    val buddy = rotherham.find(_.movie.title == "Buddy").value
    buddy.movie.runtimeMinutes shouldBe Some(117)
    buddy.ageRating shouldBe Some("15")
    buddy.posterUrl.value shouldBe "https://rotherham.arccinema.co.uk/customFilmImages/116680_0.jpg"
    buddy.filmUrl.value shouldBe "https://rotherham.arccinema.co.uk/event/116680"
  }

  it should "tag the formats Arc prints as icons and leave its brands and programme strands out" in {
    rotherham.flatMap(_.showtimes).flatMap(_.format).distinct should contain("3D")
    blackpool.flatMap(_.showtimes).flatMap(_.format).distinct should contain("IMAX")
    all(blackpool.flatMap(_.showtimes).flatMap(_.format)) should (be("3D") or be("IMAX"))
  }

  "the panels layout (Movie House)" should "map each panel to its day through the tab's value and tell a card's desktop and mobile copies once" in {
    val days = coleraine.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted
    days.head shouldBe today
    val times = coleraine.flatMap(f => f.showtimes.map(s => (f.movie.title, s.bookingUrl.value)))
    times.distinct.size shouldBe times.size
    coleraine.flatMap(_.showtimes).map(_.bookingUrl.value).head should startWith("https://moviehouse.co.uk/booking/")
  }

  it should "tag a subtitled screening" in {
    coleraine.flatMap(_.showtimes).flatMap(_.format) should contain("Subtitled")
  }

  "the panels layout (Parkway Barnsley)" should "map each panel to the day its tab's label prints: Today, Tomorrow, then 'Sat 05 Dec'" in {
    val days = barnsley.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted
    days.take(3) shouldBe Seq(today, today.plusDays(1), LocalDate.of(2026, 12, 5))
    days.last shouldBe LocalDate.of(2027, 7, 17)   // the far tab "Sat 17 Jul" is read like the near ones
    barnsley.flatMap(_.showtimes).map(_.bookingUrl.value).head should startWith("https://barnsleyparkway.admit-one.eu/tickets/?perfCode=")
    barnsley.flatMap(_.showtimes).map(_.bookingUrl.value).distinct.size shouldBe barnsley.flatMap(_.showtimes).size
  }

  "the panels layout (Picturedrome, the Living Room, the Rex)" should "read the venue's what's-on page, which runs months past its home page's window" in {
    val days = dorchester.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted
    days.head shouldBe today.plusDays(1)
    days.last should be > LocalDate.of(2027, 5, 1)   // the far day's panel (the home page ends in January: the venues' /whatson is the whole programme)
    val bookings = dorchester.flatMap(_.showtimes).map(_.bookingUrl.value)
    bookings.head should startWith("https://pddorch.admit-one.eu/tickets/?perfCode=")
    bookings.distinct.size shouldBe bookings.size
  }

  it should "read the Living Room and Rex Wareham sites' day panels the same way" in {
    liphook.flatMap(_.showtimes).map(_.bookingUrl.value).head should startWith("https://livingroomcinema.admit-one.co.uk/")
    wareham.flatMap(_.showtimes).map(_.bookingUrl.value).head should startWith("https://therex.admit-one.eu/")
    all(Seq(liphook, wareham, dorchester).map(_.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min)) shouldBe today.plusDays(1)
  }

  "the all-films layout (Dome, Genesis)" should "read a card per film with every day it plays, each screening once though the page prints the days twice" in {
    val days = dome.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted
    days.head shouldBe today.plusDays(1)
    days.last should be > LocalDate.of(2026, 12, 20)   // the far day of the last card: the page is the whole programme, not the home page's four days
    val bookings = dome.flatMap(_.showtimes).map(_.bookingUrl.value)
    bookings.distinct.size shouldBe bookings.size
    bookings.head should startWith("https://domeworthing.admit-one.co.uk/performance/")
    val rieu = dome.find(_.movie.title.startsWith("Andr")).value
    rieu.movie.runtimeMinutes shouldBe Some(165)
    rieu.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 5, 15, 0), LocalDateTime.of(2026, 12, 6, 15, 0))
    rieu.posterUrl.value shouldBe "https://images.admit-one.eu//filmimages/small/109016.jpg"
    rieu.ageRating shouldBe None   // "tbc" is no certificate
    dome.find(_.movie.title == "Avengers: Doomsday").value.ageRating shouldBe None
    dome.find(_.movie.title == "Elf").value.ageRating shouldBe Some("PG")
    dome.find(_.movie.title == "EBENEZER").value.ageRating shouldBe Some("12A")
  }

  it should "read a card whose title is a link, a seats link per screening and the subtitled icon" in {
    val primetime = genesis.find(_.movie.title == "Primetime").value
    primetime.filmUrl.value shouldBe "https://www.genesiscinema.co.uk/event/114209"
    primetime.ageRating shouldBe Some("15")
    primetime.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 3, 21, 5)
    primetime.showtimes.head.bookingUrl.value shouldBe "https://genesis.admit-one.co.uk/seats/?perfCode=14776"
    genesis.flatMap(_.showtimes).find(_.bookingUrl.exists(_.endsWith("perfCode=14844"))).value.format shouldBe List("Subtitled")
    genesis.flatMap(_.showtimes).find(_.bookingUrl.exists(_.endsWith("perfCode=14837"))).value.format shouldBe Nil
  }

  it should "refuse a page without film cards rather than read it as an empty programme" in {
    val blank = new FakeHttpFetch("admitone") { override def getBytes(url: String): Array[Byte] = "<html><body>maintenance</body></html>".getBytes("UTF-8") }
    an[IllegalArgumentException] should be thrownBy client("https://www.domecinema.co.uk/whatson/all", AdmitOneLayout.AllFilms, "DomeWorthing", blank).fetch()
  }

  "the full-schedule layout (Merlin)" should "read a venue whose booking host is the admit-one.eu variant" in {
    torquay.map(_.movie.title) should not be empty
    torquay.flatMap(_.showtimes).map(_.bookingUrl.value).head should startWith("https://merlintorquay.admit-one.eu/?p=tickets&perfCode=")
    torquay.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe today.plusDays(1)
  }

  "the full-schedule layout (Merlin Prestatyn)" should "read each film's rows from the full frame, not the per-day frames' repeat" in {
    prestatyn.map(_.movie.title) should contain("Hexed")
    val hexed = prestatyn.find(_.movie.title == "Hexed").value
    hexed.showtimes.map(_.dateTime).head shouldBe LocalDateTime.of(2026, 12, 3, 16, 45)
    hexed.showtimes.map(_.dateTime) shouldBe hexed.showtimes.map(_.dateTime).sorted
    hexed.showtimes.map(_.bookingUrl.value).distinct.size shouldBe hexed.showtimes.size
    hexed.showtimes.head.bookingUrl.value shouldBe "https://merlinprestatyn.admit-one.eu/?p=tickets&perfCode=33381"
    hexed.ageRating shouldBe Some("PG")
    hexed.posterUrl.value should startWith("https://www.merlincinemas.co.uk/media/film_images/")
  }

  it should "put a year on a day only the heading's weekday can place, and read the dated ones beyond the year-less" in {
    val days = prestatyn.flatMap(_.showtimes).map(_.dateTime.toLocalDate)
    days.max should be > LocalDate.of(2027, 1, 1)   // "Thursday 14th January 2027" and the like: the tail is read
    AdmitOneScheduleParser.dayOf("Thursday 3rd December", today) shouldBe Some(today)
    AdmitOneScheduleParser.dayOf("Monday 1st February", today) shouldBe Some(LocalDate.of(2027, 2, 1))
    AdmitOneScheduleParser.dayOf("Tuesday 1st February", today) shouldBe None   // 2027's 1 February is a Monday
    AdmitOneScheduleParser.dayOf("Thursday 14th January 2027", today) shouldBe Some(LocalDate.of(2027, 1, 14))
    AdmitOneScheduleParser.dayOf("Sat 05 Dec", today) shouldBe Some(LocalDate.of(2026, 12, 5))   // Parkway Barnsley's tabs: abbreviated, no ordinal
    AdmitOneScheduleParser.dayOf("Sat 17 Jul", today) shouldBe Some(LocalDate.of(2027, 7, 17))
    AdmitOneScheduleParser.dayOf("Saturday December 5th", today) shouldBe Some(LocalDate.of(2026, 12, 5))   // the Stag Sevenoaks prints the month first
    AdmitOneScheduleParser.dayOf("Sunday December 5th", today) shouldBe None
  }

  "every layout" should "drop the days before today, and a page past the horizon" in {
    val tomorrow = new AdmitOneClient(fixtures, "https://rotherham.arccinema.co.uk/", AdmitOneLayout.Panels, UkRoster("ArcCinemaRotherham"),
      () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
    tomorrow.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 4)
    val faraway = new AdmitOneClient(fixtures, "https://rotherham.arccinema.co.uk/", AdmitOneLayout.Panels, UkRoster("ArcCinemaRotherham"),
      () => Instant.parse("2029-01-01T10:00:00Z")).fetch()
    faraway shouldBe empty
  }

  it should "refuse a page without its programme shell rather than read it as an empty programme" in {
    val blank = new FakeHttpFetch("admitone") { override def getBytes(url: String): Array[Byte] = "<html><body>maintenance</body></html>".getBytes("UTF-8") }
    an[IllegalArgumentException] should be thrownBy client("https://rotherham.arccinema.co.uk/", AdmitOneLayout.Panels, "ArcCinemaRotherham", blank).fetch()
    an[IllegalArgumentException] should be thrownBy client("https://prestatyn.merlincinemas.co.uk/", AdmitOneLayout.FullSchedule, "MerlinScalaPrestatyn", blank).fetch()
  }

  "AdmitOneClient" should "ask the venue's page once for its whole scrape" in {
    val gets = new AtomicInteger(0)
    val counting = new FakeHttpFetch("admitone") { override def getBytes(url: String): Array[Byte] = { gets.incrementAndGet(); super.getBytes(url) } }
    client("https://rotherham.arccinema.co.uk/", AdmitOneLayout.Panels, "ArcCinemaRotherham", counting).fetch()
    gets.get shouldBe 1
  }

  it should "name its host and its page as the listing's identity" in {
    val c = client("https://moviehouse.co.uk/coleraine/whatson", AdmitOneLayout.Panels, "MovieHouseColeraine")
    c.scrapeHosts shouldBe Set("moviehouse.co.uk")
    c.sourceKey.value shouldBe "moviehouse.co.uk/coleraine/whatson"
  }
}
