package clients.bfi

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.OptionValues
import clients.tools.{FakeHttpFetch, FixtureFile}
import models.UkRoster
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{BfiCinemasClient, BfiProgramme}

import java.time.{LocalDate, LocalDateTime}
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import scala.concurrent.duration._
import tools.SpecTimeouts

/** Replays a 2026-10-12 capture of cinemas.bfi.org.uk (`WriteBfiCinemas`): its seven
 *  `whats-on/show-list-page.partial?page=N` pages and every film page they link, each
 *  trimmed to the film cards and the `section#shows` (day headings and performance blocks)
 *  the client reads.
 *
 *  BFI Southbank never had a showtime from Flicks, its only source. */
class BfiCinemasClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today   = LocalDate.of(2026, 10, 12)
  private val noon    = java.time.Instant.parse("2026-10-12T11:00:00Z")
  private def bfi(programme: BfiProgramme, venue: String, site: BfiCinemasClient.Site, on: LocalDate) =
    new BfiCinemasClient(programme, UkRoster(venue), site, () => noon, on)
  private def scrape(on: LocalDate) = bfi(new BfiProgramme(new FakeHttpFetch("bfi")), "BfiLondonSouthbank", BfiCinemasClient.Site.Southbank, on).fetch()
  private val results = scrape(today)
  private val byTitle = results.map(cm => cm.movie.title -> cm).toMap

  "BfiCinemasClient.fetch" should "read the Southbank programme Flicks never listed off the BFI's cinemas site" in {
    results.size shouldBe 118
    results.flatMap(_.showtimes).size shouldBe 350
    results.map(_.cinema).toSet shouldBe Set(UkRoster("BfiLondonSouthbank"))
    results.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 11, 30)
    results.flatMap(_.showtimes).flatMap(_.room).toSet shouldBe Set("NFT1", "NFT2", "NFT3", "NFT4")
  }

  it should "read each performance block's time, screen and booking link, placing its yearless day" in {
    val film = byTitle("A Dry White Season")
    film.showtimes.map(s => (s.dateTime, s.room.value)) shouldBe Seq(
      LocalDateTime.of(2026, 10, 23, 20, 40) -> "NFT3",
      LocalDateTime.of(2026, 11, 2, 18, 20)  -> "NFT4",
      LocalDateTime.of(2026, 11, 25, 18, 10) -> "NFT2")
    film.showtimes.head.bookingUrl.value should startWith ("https://whatson.bfi.org.uk/Online/login.asp?targetPage=mapSelect.asp")
  }

  it should "keep a sold-out performance, whose only date is its day heading" in {
    // Sold out, the block draws a disabled <button>18:00</button> under <h3>Wed 21 Oct</h3>:
    // no booking link, no aria-label. It is the film's only performance.
    byTitle("Ghosts: The Possession of Button House - Preview").showtimes shouldBe Seq(
      models.Showtime(LocalDateTime.of(2026, 10, 21, 18, 0), None, room = Some("NFT1")))
  }

  it should "carry the card's runtime, year, certificate, synopsis and original image" in {
    val film = byTitle("A Dry White Season")
    film.movie.runtimeMinutes shouldBe Some(107)
    film.movie.releaseYear shouldBe Some(1989)
    film.ageRating shouldBe Some("15")
    // the card's synopsis is cut short: the film page's description is read in its place
    film.synopsis.value should startWith ("Palcy’s powerful and uncompromising adaptation")
    film.posterUrl.value should startWith ("https://cms.cinemas.bfi.org.uk/storage/media/")
    film.filmUrl.value shouldBe "https://cinemas.bfi.org.uk/whats-on/a-dry-white-season"
  }

  it should "leave out the test listing the box office made to try its site" in {
    // "Z Test Show please ignore": one NFT4 performance, listed beside the films on 2026-10-12.
    byTitle.keySet.filter(_.toLowerCase(java.util.Locale.ROOT).contains("test show")) shouldBe empty
  }

  it should "leave the BFI IMAX's performances to that venue" in {
    // Digger plays only at the IMAX in Waterloo on 2026-10-12.
    byTitle.keySet should not contain "Digger"
  }

  it should "drop performances before today" in {
    scrape(LocalDate.of(2026, 10, 24)).flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 10, 24)
  }

  it should "read the film pages eight at a time, so the whole programme lands inside the 45s scrape ceiling" in {
    // Each film page takes the site ~1.2s to render; at two at a time the ~120 of them ran past
    // the adaptive ceiling every scrape (2026-10-12..19: cut at 45000ms, every run, onto Flicks).
    // A film page's fetch holds until eight are in flight at once; if they never are, the first
    // ones give up waiting and the rest go straight through.
    val inFlight = new AtomicInteger(0)
    val peak     = new AtomicInteger(0)
    val eight    = new CountDownLatch(1)
    val gaveUp   = new AtomicBoolean(false)
    val replay   = new FakeHttpFetch("bfi")
    val gated = new tools.GetOnlyHttpFetch {
      private def read(url: String, body: => String): String =
        if (url.contains("show-list-page")) body
        else {
          val now = inFlight.incrementAndGet()
          peak.accumulateAndGet(now, (a, b) => math.max(a, b))
          try {
            if (now >= 8) eight.countDown()
            else if (!gaveUp.get && !eight.await(SpecTimeouts.quiet(2.seconds).toMillis, TimeUnit.MILLISECONDS)) gaveUp.set(true)
            body
          } finally inFlight.decrementAndGet()
        }
      override def get(url: String): String = read(url, replay.get(url))
      override def get(url: String, headers: Map[String, String]): String = read(url, replay.get(url, headers))
    }
    bfi(new BfiProgramme(gated), "BfiLondonSouthbank", BfiCinemasClient.Site.Southbank, today).fetch().size shouldBe 118
    peak.get should be >= 8
  }

  // Each a film page's `section#shows` as cinemas.bfi.org.uk served it on 2026-10-16
  // (https://cinemas.bfi.org.uk/whats-on/<slug>), trimmed of its scripts and icons.
  private def shows(page: String) =
    FixtureFile.read(s"test/resources/fixtures/bfi/shows-sections/$page.html")

  private def imax(programme: BfiProgramme = new BfiProgramme(new FakeHttpFetch("bfi"))) =
    bfi(programme, "BfiLondonImax", BfiCinemasClient.Site.Imax, today).fetch()

  "The BFI IMAX's client" should "read the Waterloo screen's performances off the same site, which sold them all along" in {
    val films = imax()
    films.map(_.movie.title) should contain ("Digger")
    films.map(_.cinema).toSet shouldBe Set(UkRoster("BfiLondonImax"))
    films.flatMap(_.showtimes).flatMap(_.room).toSet shouldBe Set("BFI IMAX")
    films.size shouldBe 16
    films.flatMap(_.showtimes).size shouldBe 55
  }

  it should "carry each performance's projection format, and the card's details" in {
    val digger = imax().find(_.movie.title == "Digger").value
    digger.showtimes.head.format shouldBe List("IMAX")
    digger.showtimes.head.bookingUrl.value should startWith ("https://whatson.bfi.org.uk/imax/")
    digger.filmUrl.value shouldBe "https://cinemas.bfi.org.uk/whats-on/digger"
    digger.movie.runtimeMinutes shouldBe None   // neither the card nor the page states one
    digger.movie.releaseYear shouldBe Some(2026)
  }

  it should "read the film page's director, cast, country, trailer and full description" in {
    // The facts block and trailer dialog of 2026-12-05's pages (https://cinemas.bfi.org.uk/whats-on/digger) are added to the recorded
    // film pages of Digger and A Dry White Season; the other recordings predate them and carry none.
    val digger = imax().find(_.movie.title == "Digger").value
    digger.director shouldBe Seq("Alejandro G. Iñárritu")
    digger.cast shouldBe Seq("Tom Cruise", "Riz Ahmed", "Aetheria Angel", "John Goodman")
    digger.movie.countries shouldBe Seq("USA")
    digger.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=SdaTRvmndu8")
    digger.synopsis.value should (startWith ("The most powerful man in the world") and include ("five-time Academy Award-winning"))
    byTitle("A Dry White Season").director should not be empty
    byTitle("A Dry White Season").trailerUrl shouldBe None
  }

  it should "leave the Southbank's screens to that venue" in {
    imax().flatMap(_.showtimes).flatMap(_.room).filter(_.startsWith("NFT")) shouldBe empty
  }

  it should "ask the BFI for nothing the Southbank's scrape already read, as the two share one programme held in memory" in {
    val asked     = new java.util.concurrent.ConcurrentLinkedQueue[String]
    val programme = new BfiProgramme(new FakeHttpFetch("bfi") { override def get(url: String): String = { asked.add(url); super.get(url) } })
    bfi(programme, "BfiLondonSouthbank", BfiCinemasClient.Site.Southbank, today).fetch()
    val afterSouthbank = asked.size
    afterSouthbank should be > 100
    imax(programme).flatMap(_.showtimes) should have size 55
    asked.size shouldBe afterSouthbank
  }

  it should "read the programme anew once it is older than its time to live, or for another day" in {
    val asked     = new java.util.concurrent.atomic.AtomicInteger
    val programme = new BfiProgramme(new FakeHttpFetch("bfi") { override def get(url: String): String = { asked.incrementAndGet(); super.get(url) } })
    programme.read(noon, today)
    val once = asked.get
    programme.read(noon.plusSeconds(60), today)
    asked.get shouldBe once
    programme.read(noon.plusSeconds(BfiProgramme.Ttl.toSeconds + 1), today)
    asked.get shouldBe 2 * once
    programme.read(noon.plusSeconds(BfiProgramme.Ttl.toSeconds + 2), today.plusDays(1))
    asked.get shouldBe 3 * once
  }

  "BfiCinemasClient.formatsOf" should "name the projection formats the site lists, and none of a restoration note" in {
    BfiCinemasClient.formatsOf("IMAX (with laser), 3D") shouldBe List("IMAX", "3D")
    BfiCinemasClient.formatsOf("IMAX 70mm") shouldBe List("IMAX", "70MM")
    BfiCinemasClient.formatsOf("35mm") shouldBe List("35MM")
    BfiCinemasClient.formatsOf("4K Restoration") shouldBe Nil
    BfiCinemasClient.formatsOf("") shouldBe Nil
  }

  "BfiCinemasClient.performances" should "read the blocks of a page that carries no calendar" in {
    val dryWhite = BfiCinemasClient.performances(shows("a-dry-white-season"), today, BfiCinemasClient.Site.Southbank)
    dryWhite.map(s => (s.dateTime, s.room)) shouldBe Seq(
      LocalDateTime.of(2026, 10, 23, 20, 40) -> Some("NFT3"),
      LocalDateTime.of(2026, 11, 2, 18, 20)  -> Some("NFT4"),
      LocalDateTime.of(2026, 11, 25, 18, 10) -> Some("NFT2"))
    dryWhite.flatMap(_.bookingUrl).foreach(_ should startWith ("https://whatson.bfi.org.uk/"))
    // sold out: a disabled button under its day heading, no booking link
    BfiCinemasClient.performances(shows("sold-out-cunk-on-cinema"), today, BfiCinemasClient.Site.Southbank) shouldBe
      Seq(models.Showtime(LocalDateTime.of(2026, 11, 3, 18, 15), None, room = Some("NFT1")))
  }

  it should "read the screen off the block's \"Screen NFT1\" line, as the site has spelt it since 2026-11" in {
    // Captured 2026-11-18 (https://cinemas.bfi.org.uk/whats-on/a-man-for-all-seasons): the site began
    // labelling the screen "Screen NFT1", where it had said "NFT1"; reading only the bare name, every
    // performance was dropped and the venue rode its Flicks fallback, which has no times (2026-11-10..18).
    BfiCinemasClient.performances(shows("screen-labelled-a-man-for-all-seasons"), LocalDate.of(2026, 11, 18), BfiCinemasClient.Site.Southbank).map(s => (s.dateTime, s.room)) shouldBe
      Seq(LocalDateTime.of(2026, 12, 19, 12, 0) -> Some("NFT1"))
  }

  it should "read an IMAX block whose only screen line is its venue's, as the site has drawn it since 2026-12" in {
    // Captured 2026-12-08 (https://cinemas.bfi.org.uk/whats-on/dune-part-two): an IMAX block no longer carries a
    // "BFI IMAX" line of its own, only "BFI IMAX, Waterloo"; reading only the former, the venue went white from its
    // first scrape (2026-12-06..08).
    BfiCinemasClient.performances(shows("imax-no-screen-line-dune-part-two"), LocalDate.of(2026, 12, 8), BfiCinemasClient.Site.Imax)
      .map(s => (s.dateTime, s.room)) shouldBe Seq(
        LocalDateTime.of(2026, 12, 11, 13, 30), LocalDateTime.of(2026, 12, 11, 20, 45), LocalDateTime.of(2026, 12, 12, 14, 45),
        LocalDateTime.of(2026, 12, 12, 22, 0), LocalDateTime.of(2026, 12, 13, 20, 20), LocalDateTime.of(2026, 12, 14, 13, 30)
      ).map(_ -> Some("BFI IMAX"))
  }

  it should "leave out the talks the site sells in the BFI Reuben Library" in {
    // UEA Film50's talk on the James Bond franchise, 30 Nov, in the Reuben Library
    BfiCinemasClient.performances(shows("reuben-library-talk-james-bond-franchise"), today, BfiCinemasClient.Site.Southbank) shouldBe empty
  }

  "BfiCinemasClient's list walk" should "keep each card once, and go on only while a page adds one" in {
    def card(slug: String) = BfiCinemasClient.Card(slug, slug, None, None, None, None)
    val pages = Seq(Seq(card("a"), card("b")), Seq(card("b"), card("c")), Seq(card("a")))
    BfiCinemasClient.newCards(pages).map(_.slug) shouldBe Seq("a", "b", "c")
    BfiCinemasClient.moreCards(pages.take(2)) shouldBe true
    BfiCinemasClient.moreCards(pages) shouldBe false
    BfiCinemasClient.moreCards(Seq(Nil)) shouldBe false
  }
}
