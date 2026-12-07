package clients.secondfeed

import clients.tools.{FailingHttpFetch, FakeHttpFetch, WriteSecondFeedFacts}
import models.{Cinema, CinemaMovie, GermanCinema}
import org.scalatest.LoneElement
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{CineamoClient, CinemaScraper, KinoheldClient, ListingLedger, ListingReads, SecondFeedFacts}
import services.identity.measures.SourceReliability
import tools.HttpFetch

import java.io.IOException
import java.time.LocalDate

/** Replays four German venues' Cineamo and kinoheld.de programmes, both read on 2026-11-05 by [[WriteSecondFeedFacts]]
 *  (see it for why each venue is there): kinoheld's facts lent to the showings Cineamo bills bare. */
class SecondFeedFactsSpec extends AnyFlatSpec with Matchers with LoneElement {
  private val Today = LocalDate.of(2026, 11, 5)

  private def feeds(name: String, http: HttpFetch = new FakeHttpFetch(WriteSecondFeedFacts.Dir)): (CinemaScraper, CinemaScraper) = {
    val (_, cineamo, kinoheld) = WriteSecondFeedFacts.Venues.find(_._1 == name).getOrElse(fail(s"no recorded venue $name"))
    val cinema = new GermanCinema(name, name)
    (new CineamoClient(new FakeHttpFetch(WriteSecondFeedFacts.Dir), cineamo, cinema, today = Today),
     new KinoheldClient(http, kinoheld, cinema, today = Today))
  }

  private def scrape(name: String): Seq[CinemaMovie] = { val (primary, second) = feeds(name); new SecondFeedFacts(primary, second, _ => scala.util.Success(Nil)).fetch() }

  private def row(rows: Seq[CinemaMovie], title: String): CinemaMovie =
    rows.filter(_.movie.title == title).loneElement

  private lazy val borken  = scrape("Cinema Borken")
  private lazy val babylon = scrape("Babylon (Mitte)")

  "SecondFeedFacts" should "lend a bare Cineamo showing the facts kinoheld's show of the same screening states" in {
    val (primary, _) = feeds("Cinema Borken")
    val listed = row(primary.fetch(), "Bad Apples FK")
    SecondFeedFacts.bare(listed) shouldBe true

    val apples = row(borken, "Bad Apples FK")
    apples.movie.releaseYear shouldBe Some(2026)
    apples.movie.runtimeMinutes shouldBe Some(100)
    apples.director shouldBe Seq("Jonatan Etzler")
    apples.movie.countries shouldBe Seq("United Kingdom")
    apples.filmUrl shouldBe Some("https://www.kinoheld.de/film/bad-apples")
    // the venue's own title and showtimes stay Cineamo's
    apples.showtimes shouldBe listed.showtimes
  }

  // A feed's facts stay the feed's claim: kinoheld's page names them kinoheld's, trusted to support a take, never to
  // decide one alone — as on a venue kinoheld serves as primary. Without the page they would read as the venue's own.
  it should "carry kinoheld's page with them, so the facts stay kinoheld's claim" in {
    val apples = row(borken, "Bad Apples FK")
    (SourceReliability.factsOf(Nil, apples.filmUrl, pageFacts = false) eq SourceReliability.Kinoheld) shouldBe true
    SourceReliability.Kinoheld.decides(SourceReliability.Fact.Year) shouldBe false
  }

  // Cineamo's record name restating the venue's title in other letters is no fact (Neues Arena's "IN THE MOOD FOR LOVE",
  // unlinked in the recording of 2026-11-04, its record "In the Mood for Love"); kinoheld's entry for it, though, dates
  // no production year: a venue-made entry whose credits kinoheld filled by name.
  it should "take a showing whose original title only restates its title as bare, and lend it nothing from an undated entry" in {
    val (primary, second) = feeds("Neues Arena")
    val listed = row(primary.fetch(), "IN THE MOOD FOR LOVE")
    listed.movie.originalTitle shouldBe Some("In the Mood for Love")
    val unlinked = listed.copy(externalIds = Map.empty)
    SecondFeedFacts.bare(unlinked) shouldBe true
    val kinoheld = second.fetch().filter(SecondFeedFacts.sameScreening(unlinked, _)).loneElement
    kinoheld.movie.releaseYear shouldBe None
    kinoheld.director shouldBe Seq("Wong Kar-Wai")
    SecondFeedFacts.lend(unlinked, second.fetch()) shouldBe theSameInstanceAs(unlinked)
  }

  it should "lend nothing from a venue's own undated entry, not even the running time it typed" in {
    val (primary, _) = feeds("Babylon (Mitte)")
    val furia = row(primary.fetch(), "Cicle Gaudí: LA FURIA")
    SecondFeedFacts.bare(furia) shouldBe true
    row(babylon, "Cicle Gaudí: LA FURIA").filmUrl shouldBe None
    row(babylon, "Cicle Gaudí: LA FURIA").movie.runtimeMinutes shouldBe None
  }

  it should "leave a showing that states facts of its own, or links a film, as Cineamo listed it" in {
    val (primary, second) = feeds("Babylon (Mitte)")
    val listed = primary.fetch()
    val lent   = new SecondFeedFacts(primary, second, _ => scala.util.Success(Nil)).fetch()
    listed.filterNot(SecondFeedFacts.bare) should not be empty
    lent.zip(listed).foreach { (after, before) => if (!SecondFeedFacts.bare(before)) after shouldBe before }
  }

  // kinoheld links a show to a catalogue entry by guess. Universum-City Karlsruhe bills the 2021 "Lauras Stern"; kinoheld
  // links it to the 2009 "Lauras Stern und der geheimnisvolle Drache Nian" — that film's year and directors, not this one's.
  it should "lend nothing from an entry naming more than the venue bills" in {
    val (primary, second) = feeds("Universum-City Karlsruhe")
    val kinoheld = row(second.fetch(), "Lauras Stern und der geheimnisvolle Drache Nian")
    val stern    = row(primary.fetch(), "Lauras Stern")
    // Cineamo links this one; billed bare, the same screening is still not the entry's film
    val bareStern = stern.copy(externalIds = Map.empty, movie = stern.movie.copy(runtimeMinutes = None, releaseYear = None,
      originalTitle = None, releaseYearUpperBound = None))
    SecondFeedFacts.bare(bareStern) shouldBe true
    bareStern.showtimes.map(_.dateTime).toSet.intersect(kinoheld.showtimes.map(_.dateTime).toSet) should not be empty
    SecondFeedFacts.lend(bareStern, Seq(kinoheld)) shouldBe theSameInstanceAs(bareStern)
  }

  // A venue billing "Der Grinch (2000)" screens the 2000 film, whatever kinoheld's "Der Grinch" entry (the 2018 one) states.
  it should "lend nothing from an entry not stating the year the venue bills" in {
    val (primary, second) = feeds("Cinema Borken")
    val apples   = row(primary.fetch(), "Bad Apples FK")
    val kinoheld = second.fetch()
    val misdated = apples.copy(movie = apples.movie.copy(title = "Bad Apples (2019)"))
    SecondFeedFacts.lend(misdated, kinoheld) shouldBe theSameInstanceAs(misdated)
    SecondFeedFacts.lend(apples.copy(movie = apples.movie.copy(title = "Bad Apples (2026)")), kinoheld).movie.releaseYear shouldBe Some(2026)
  }

  it should "lend nothing across dates: a show of the same title at another time is not this screening" in {
    val (primary, second) = feeds("Cinema Borken")
    val apples   = row(primary.fetch(), "Bad Apples FK")
    val kinoheld = second.fetch().filter(SecondFeedFacts.sameScreening(apples, _)).loneElement
    val elsewhen = kinoheld.copy(showtimes = kinoheld.showtimes.map(s => s.copy(dateTime = s.dateTime.plusDays(1))))
    SecondFeedFacts.lend(apples, Seq(elsewhen)) shouldBe theSameInstanceAs(apples)
  }

  it should "list Cineamo's programme as it came, complete, when kinoheld fails" in {
    val failing = new FailingHttpFetch((_, _) => new IOException("kinoheld refused"))
    val (primary, second) = feeds("Cinema Borken", failing)
    val (rows, reads) = ListingReads.during(new SecondFeedFacts(primary, second, _ => scala.util.Success(Nil)).fetch())
    rows shouldBe primary.fetch()
    reads.complete shouldBe true
  }

  // A failed kinoheld read dropped the lent facts: a bare row's take could flip from its film to none and back with each
  // 429, worst in a restart's boot burst. Now the venue's last stored listing lends them again: the same rows the scrape
  // archive (Mongo) kept, so a worker killed after a good read, booting into a failed one, lists what it listed before.
  it should "keep lending the facts it lent last time when kinoheld then fails, across a restart" in {
    val failing = new FailingHttpFetch((_, _) => new IOException("kinoheld 429"))
    val archive = new services.scrapes.InMemoryScrapeArchiveRepository   // durable: what Mongo keeps across the restart
    def lastListing(cinema: Cinema) = archive.read(cinema).map(_.fold(Seq.empty[CinemaMovie])(_.films))
    val (primary, second) = feeds("Cinema Borken")
    val read = new SecondFeedFacts(primary, second, lastListing).fetch()
    // stored as the scrape runner stores every listing it read (CinemaScrapeRunner's archive)
    archive.record(models.ScrapeAttempt(primary.cinema, None, java.time.Instant.parse("2026-11-05T08:00:00Z"), listingComplete = true, read))
    row(read, "Bad Apples FK").movie.releaseYear shouldBe Some(2026)

    // killed; a new worker's first scrape of the venue, its kinoheld read failing
    val (bootPrimary, bootSecond) = feeds("Cinema Borken", failing)
    val (rows, reads) = ListingReads.during(new SecondFeedFacts(bootPrimary, bootSecond, lastListing).fetch())
    rows.map(_.copy(cinema = primary.cinema)) shouldBe read   // the new worker's venue: the same, built afresh
    reads.complete shouldBe true
    // a showing the venue no longer lists at that time keeps nothing: the facts expire with the showing
    val moved = bootPrimary.fetch().map(r => r.copy(showtimes = r.showtimes.map(s => s.copy(dateTime = s.dateTime.plusDays(1)))))
    SecondFeedFacts.lend(row(moved, "Bad Apples FK"), lastListing(primary.cinema).get.filter(SecondFeedFacts.lentBy(bootSecond))) shouldBe
      theSameInstanceAs(row(moved, "Bad Apples FK"))
  }

  it should "not read the second feed when Cineamo bills nothing bare" in {
    val (primary, _) = feeds("Cinema Borken")
    val linkedOnly = new CinemaScraper {
      val cinema: Cinema = primary.cinema
      def scrapeHosts: Set[String] = primary.scrapeHosts
      def fetch()(using ListingLedger): Seq[CinemaMovie] = primary.fetch().filterNot(SecondFeedFacts.bare)
    }
    val unread = new CinemaScraper {
      val cinema: Cinema = primary.cinema
      def scrapeHosts: Set[String] = Set.empty
      def fetch()(using ListingLedger): Seq[CinemaMovie] = fail("the second feed was read")
    }
    new SecondFeedFacts(linkedOnly, unread, _ => scala.util.Success(Nil)).fetch() shouldBe linkedOnly.fetch()
  }

  "SecondFeedFacts.lenders" should "lend the second feed's read, else the stored listing's rows it lent, else nothing" in {
    val (primary, second) = feeds("Cinema Borken")
    val rows   = primary.fetch()
    val failed = scala.util.Failure(new IOException("429"))
    SecondFeedFacts.lenders(scala.util.Success(rows), failed, second) shouldBe rows
    SecondFeedFacts.lenders(failed, scala.util.Success(rows), second) shouldBe rows.filter(SecondFeedFacts.lentBy(second))
    SecondFeedFacts.lenders(failed, failed, second) shouldBe Nil
  }
}
