package services.cinemas.pl.venues

import clients.tools.FakeHttpFetch
import models.{KinoKameralne, KinoKryterium, KinoOstrovia, VenueClock}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.{CinemaEgress, PolishScraperCatalog}
import services.cinemas.pl.{PolishVenue, PolishVenueRegistry}
import services.movies.SingleCountryNormalizer.titleNormalizer
import _root_.tools.{CachingDetailFetch, HttpFetch}

import java.time.LocalDate
import java.util.concurrent.ForkJoinPool

/** The Polish towns' venue registries, and the catalog building whatever registries it is handed. */
class PolishTownsSpec extends AnyFlatSpec with Matchers {

  "PolishTowns" should "list each town once per tier" in {
    Seq(PolishTowns.towns, PolishTowns.filmwebCatchments, PolishTowns.nearbyTowns).foreach { tier =>
      tier.distinct should have size tier.size.toLong
    }
  }

  // A tier's list is its scrape order, kept by hand: a town whose catchment or nearby towns it left out would drop
  // those venues from every scrape.
  it should "list in each later tier exactly the towns that fill it" in {
    PolishTowns.filmwebCatchments.toSet shouldBe PolishTowns.towns.filter(_.filmwebCatchment.nonEmpty).toSet
    PolishTowns.nearbyTowns.toSet shouldBe PolishTowns.towns.filter(_.nearbyTowns.nonEmpty).toSet
  }

  it should "compose every tier's venues" in {
    PolishTowns.venues should have size
      PolishTowns.towns.map(town => town.venues.size + town.filmwebCatchment.size + town.nearbyTowns.size).sum.toLong
  }

  private object OneTown extends PolishVenueRegistry {
    val venues: Seq[PolishVenue] = Seq(
      biletyna(KinoKameralne, "https://biletyna.pl/Gdansk/Kino-Kameralne-Cafe"),
      msi(KinoKryterium, "https://bilety.ck105.koszalin.pl", route = PolishVenue.Route.Zyte),
      msi(KinoOstrovia, "https://bilety.kinoostrovia.pl"),
    )
  }

  "PolishScraperCatalog" should "build the venues it is handed, routing each platform host by its venue's data" in {
    val direct   = new FakeHttpFetch("does-not-exist")
    val biletyna = new FakeHttpFetch("biletyna")
    val zyte     = new FakeHttpFetch("zyte")
    val catalog = new PolishScraperCatalog(
      CinemaEgress(direct, multikino = direct, biletyna = biletyna, zyte = zyte, flicks = direct, vue = direct,
        vista = direct, odeonBearer = services.cinemas.uk.VistaBearer.fixed(None), curzonBearer = services.cinemas.uk.VistaBearer.fixed(None)),
      VenueClock.fixedOn(LocalDate.of(2026, 6, 6)), (_, h: HttpFetch, ttl) => new CachingDetailFetch(h, ttl, maintenance = ForkJoinPool.commonPool()),
      titleNormalizer, OneTown.venues, services.cinemas.CinemaScraperCatalog.OnTheAskingThread)

    catalog.scrapers.map(_.cinema) shouldBe Seq(KinoKameralne, KinoKryterium, KinoOstrovia)
    catalog.egressByHost.keySet shouldBe Set("biletyna.pl", "bilety.ck105.koszalin.pl")
    catalog.egressByHost("biletyna.pl") should be theSameInstanceAs biletyna
    catalog.egressByHost("bilety.ck105.koszalin.pl") should be theSameInstanceAs zyte
  }
}

/** The registry's own wiring of `venues` over the portal recorded as fixture `fixture`, `cinema` scraped through it. */
private object RecordedPortal {
  def scrape(fixture: String, venues: Seq[PolishVenue], cinema: models.Cinema) = scraperOf(fixture, venues, cinema).fetch()

  def scraperOf(fixture: String, venues: Seq[PolishVenue], cinema: models.Cinema) = scraperOver(new FakeHttpFetch(fixture), venues, cinema)

  def scraperOver(portal: HttpFetch, venues: Seq[PolishVenue], cinema: models.Cinema) = {
    val catalog = new PolishScraperCatalog(
      CinemaEgress(portal, multikino = portal, biletyna = portal, zyte = portal, flicks = portal, vue = portal,
        vista = portal, odeonBearer = services.cinemas.uk.VistaBearer.fixed(None), curzonBearer = services.cinemas.uk.VistaBearer.fixed(None)),
      VenueClock.fixedOn(LocalDate.of(2026, 11, 27)), (_, h: HttpFetch, ttl) => new CachingDetailFetch(h, ttl, maintenance = ForkJoinPool.commonPool()),
      titleNormalizer, venues,
      services.cinemas.CinemaScraperCatalog.OnTheAskingThread)
    catalog.scrapers.find(_.cinema == cinema).getOrElse(throw new IllegalStateException(s"no scraper for $cinema"))
  }
}

/** Kino Kijów (Kraków) re-skinned its MSI portal on 2026-11-19: the date-sorted month page its bespoke parser read
 *  (`div.cd-timeline-content`, one block a screening) became the standard `movies-movie__single` page, whose title
 *  heading carries no `title` attribute there, so every scrape parsed nothing and Filmweb covered the venue for a
 *  week. Both layouts are MSI skins, so Kijów is wired as an [[services.cinemas.pl.MsiClient]] like every other MSI
 *  venue. Replays the Kraków registry's own wiring over the portal recorded on 2026-11-27 (the date-sorted November
 *  and December pages, and the event-labels feed). */
class KinoKijowWiringSpec extends AnyFlatSpec with Matchers with org.scalatest.OptionValues {

  private lazy val kijow = {
    RecordedPortal.scrape("kino-kijow", MalopolskieVenues.KrakowVenues.venues, models.KinoKijow)
  }

  private def titled(prefix: String) = kijow.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).startsWith(prefix)).value

  "Kino Kijów's wiring" should "read the venue's standard MSI month pages" in {
    val rocky = titled("jestem rocky")
    rocky.showtimes.map(_.dateTime) should contain(java.time.LocalDateTime.of(2026, 11, 27, 17, 30))
    rocky.showtimes.flatMap(_.bookingUrl).head should startWith("https://kupbilet.kijow.pl/MSI/Default.aspx?event_id=")
  }

  it should "lift the version word off the title into the showtime's format" in {
    titled("hokus").showtimes.map(_.format).head shouldBe List("2D", "DUB")
  }

  it should "drop the portal's plays, filed under Teatr" in {
    kijow.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)).exists(_.contains("spektakl")) shouldBe false
  }
}

/** Kino SDK (Sanok) re-skinned its MSI portal on 2026-11-25: the per-day "lista wydarzeń" page its own reader walks
 *  (`?sort=Flow&date=<day>`, a date picker and `list-group-item` cards) now lists no event and no picker day, while
 *  the standard month pages (`?sort=Name&date=<month>`) carry the programme, so the venue sat on the Filmweb fallback.
 *  Replays the Przemyśl registry's own wiring over the portal recorded on 2026-11-27 (the day page, the November and
 *  December month pages and the event-labels feed). */
class KinoSDKWiringSpec extends AnyFlatSpec with Matchers with org.scalatest.OptionValues {

  private lazy val sanok = {
    RecordedPortal.scrape("kino-sdk-sanok-2026-11", PodkarpackieVenues.PrzemyslVenues.filmwebCatchment, models.KinoSDK)
  }

  "Kino SDK's wiring" should "read the standard month pages when the day page lists nothing" in {
    val rocky = sanok.find(_.movie.title.toLowerCase(java.util.Locale.ROOT) == "jestem rocky").value
    rocky.showtimes should not be empty
    rocky.showtimes.flatMap(_.bookingUrl).head should startWith("https://bilety.sdksanok.pl/MSI/Default.aspx?event_id=")
    sanok.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)) should contain("struś pędziwiatr i zemsta kojota")
  }

  // The portal's labels feed files each event's audience ("Odbiorca": a minimum age, "BO" for none).
  it should "badge a film with the minimum age its event is filed under" in {
    sanok.find(_.movie.title.toLowerCase(java.util.Locale.ROOT).startsWith("ebenezer scrooge")).value.ageRating shouldBe Some("10+")
    sanok.flatMap(_.ageRating).distinct should not contain "BO"
  }
}

/** Kino Sfinks (Kraków): its own site answered every page `HTTP 503` (its host out of PHP resources) from 2026-12-20 to
 *  12-23 and again from 12-25, and Filmweb does not list the venue, so nothing covered it. Every screening its site
 *  lists books on ksk.systembiletowy.pl, a host of its own that stayed up. Replays the Kraków registry's own wiring over
 *  that feed as recorded on 2026-12-27, the venue's own site answering nothing. */
class KinoSfinksWiringSpec extends AnyFlatSpec with Matchers with org.scalatest.OptionValues {

  private lazy val sfinks =
    RecordedPortal.scrape("kino-sfinks-down", MalopolskieVenues.KrakowVenues.venues, models.KinoSfinks)

  "Kino Sfinks's wiring" should "read the venue's ticketing feed when its own site is down" in {
    sfinks.map(_.cinema).toSet shouldBe Set(models.KinoSfinks)
    sfinks.flatMap(_.showtimes) should have size 83
    val hamlet = sfinks.find(_.movie.title == "Ostatni Hamlet").value.showtimes.minBy(_.dateTime)
    hamlet.dateTime shouldBe java.time.LocalDateTime.of(2027, 1, 29, 17, 0)
    hamlet.bookingUrl.value should startWith("https://ksk.systembiletowy.pl/kup-bilet/ostatni-hamlet-2027-01-29-17-00")
  }

  // Identity takes #1269: the worker reads film pages through the scrapers that are DetailEnrichers, and the chain in
  // front of the venue's own client was none, so no listing of the venue had its director, year or running time.
  it should "still read the film pages of the venue's own site, which alone state the films' facts" in {
    val scraper = RecordedPortal.scraperOf("kino-sfinks", MalopolskieVenues.KrakowVenues.venues, models.KinoSfinks)
    val page    = scraper.fetch().find(_.movie.title == "PODZIEMNY KRĄG").value.filmUrl.value
    val detail  = clients.tools.FilmPages.detailOf(scraper, page)
    (detail.director, detail.releaseYear, detail.runtimeMinutes) shouldBe (Seq("David Fincher"), Some(1999), Some(139))
  }
}

/** Kozienicki Dom Kultury: its ticket portal (bilety.dkkozienice.pl, MSI) listed no event from 2026-12-28, while the
 *  cinema's own site, www.kinokozienice.pl, listed 21 screenings to 14 February. Replays the Radom registry's own wiring
 *  over that site as recorded on 2026-12-30, the portal answering nothing. */
class KinoKozieniceWiringSpec extends AnyFlatSpec with Matchers {

  "Kozienicki Dom Kultury's wiring" should "read the cinema's own site" in {
    val kozienice = RecordedPortal.scrape("kino-kozienice", MazowieckieVenues.RadomVenues.filmwebCatchment, models.KinoKozienickiDomKultury)
    kozienice.flatMap(_.showtimes) should have size 21
  }

  // The portal's TLS certificate expired on 2026-08-07 and the venue went red the same night: it answers the identical
  // page over plain HTTP, so the scheme is the fix.
  it should "ask the ticket portal over plain HTTP when the cinema's own site is down" in {
    val requests = new _root_.tools.RequestJournal(new FakeHttpFetch("does-not-exist"))
    scala.util.Try(RecordedPortal.scraperOver(requests, MazowieckieVenues.RadomVenues.filmwebCatchment, models.KinoKozienickiDomKultury).fetch())
    requests.gets.filter(_.contains("bilety.dkkozienice.pl")) should not be empty
    requests.gets.filter(_.startsWith("https://bilety.dkkozienice.pl")) shouldBe empty
  }
}
