package services.identity

import models.{ArchivedScrape, Cinema, CinemaMovie, Helios, KinoApollo, KinoMuza, LeanListing, Multikino, ScrapeAttempt}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.scrapes.InMemoryScrapeArchiveRepository

import java.time.Instant
import services.identity.vocabulary.ScreeningDays
import services.identity.measures.Listing
import ratchets.testsupport.ThePoint.thePoint

/** The projection's listing read (`IdentityListingIntake.projectedByVenue`) holds what it read and reads again only the
 *  venues whose listing moved — read whole, the two archives were most of Mongo's outbound traffic (the US's 308 MB
 *  every five minutes) — and always gives exactly what a whole read gives, a write filed at the same instant as the
 *  last included: the intake files an accepted listing at the wiring's clock, which a harness pins. */
class IdentityListingIntakeProjectedSpec extends AnyFlatSpec with Matchers with ListingIntakeFixture {

  private val live       = Seq(Multikino, Helios, KinoApollo, KinoMuza)

  /** An in-memory archive that counts the rows its keyed reads hand over, with their showtimes and without. */
  private class Counting extends InMemoryScrapeArchiveRepository {
    var wholeRowsRead, leanRowsRead = 0
    def rowsRead: Int = wholeRowsRead + leanRowsRead
    override def scanVenues(keep: Cinema => Boolean)(consume: Seq[ArchivedScrape] => Unit): tools.ScanOutcome =
      super.scanVenues(keep) { rows => wholeRowsRead += rows.size; consume(rows) }
    override def scanLean(keep: Cinema => Boolean, keepsDays: CinemaMovie => Boolean)(consume: Seq[LeanListing] => Unit): tools.ScanOutcome =
      // Through the plain scan, not `scanVenues` above: a lean row is no whole one.
      super.scanVenues(keep) { rows => val lean = rows.flatMap(LeanListing.of(_, keepsDays)); leanRowsRead += lean.size; consume(lean) }
    def store(cinema: Cinema, at: Instant, films: CinemaMovie*): Unit =
      record(ScrapeAttempt(cinema, Cinema.cityOf(cinema), at, listingComplete = true, films, error = None))
  }

  private final class World {
    val accepted = new Counting
    val archive  = new Counting
    val intake   = intakeOver(accepted, archive)
    def reads: Int = accepted.rowsRead + archive.rowsRead
    /** `projectedByVenue(venues)`, flattened, and the rows it read. */
    def project(venues: Seq[Cinema] = live): (Seq[ProjectedListing], Int) = {
      val before = reads; val p = intake.projectedByVenue(venues).flatMap(_._2); (p, reads - before)
    }
    /** `projectedChanged(venues)`, flattened, and the rows it read. */
    def changed(venues: Seq[Cinema] = live): (Seq[ProjectedListing], Int) = {
      val before = reads; val p = intake.projectedChanged(venues).flatMap(_._2); (p, reads - before)
    }
    /** Multikino's Lalka (showings at hours 0 and 1) and Helios's Diuna (hour 2) in the archive. */
    def archiveLalkaAndDiuna(): Unit = {
      archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 1))
      archive.store(Helios, clock.instant(), film(Helios, "Diuna", 2))
    }
    /** `project` once Helios's archived Diuna shows at hour 4 too, a minute on. */
    def projectAfterHeliosMoves(): (Seq[ProjectedListing], Int) = {
      archive.store(Helios, clock.instant().plusSeconds(60), film(Helios, "Diuna", 2, 4))
      project()
    }
    /** Multikino's Lalka archived and read once (`project`). */
    def projectedLalka(): Unit = {
      archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 1))
      project()
    }
    /** What a whole read gives, through a reader that holds nothing. */
    def whole: Seq[ProjectedListing] =
      intake.listings(live).flatMap { case (c, films) => films.map(cm => ProjectedListing.of(Listing.of(c, cm, normalizer), cm)) }
  }

  // prod 2026-10-06: every listing the model and the projection held came from a lean read, which leaves the showtimes on
  // the server — so no listing screened on any day, no stage relay was given its season, and the broadcast take never
  // ran (`taken{as="broadcast"}` 0 in every country). A film billing a stage work keeps the days it screens on.
  "a lean read" should "give a film billing a stage work the days it screens on, and every other film none" in {
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "OPERA-SAMSON I DALILA", 0, 1, 26), film(Multikino, "Lalka", 0, 1))
    val modelled = Listing.all(w.intake.identities(live), normalizer)
    val projected = w.project()._1.map(_.listing)
    Seq(modelled, projected).foreach { listings =>
      val samson = listings.find(_.title.toUpperCase(java.util.Locale.ROOT).contains("SAMSON")).get
      samson.screenings.days shouldBe Seq(start.toLocalDate, start.toLocalDate.plusDays(1))
      samson.broadcastSeason shouldBe Some(2026)
      listings.find(_.title == "Lalka").get.screenings.isEmpty shouldBe true
    }
  }

  it should "read again a venue whose relay's days it could not read, however still its row, and give the days then" in {
    var failing = true
    val accepted = new Counting
    val archive = new Counting {
      override def scanLean(keep: Cinema => Boolean, keepsDays: CinemaMovie => Boolean)(consume: Seq[LeanListing] => Unit): tools.ScanOutcome =
        super.scanLean(keep, keepsDays)(rows => consume(if !failing then rows else rows.map(row => row.copy(films = row.films.map { case (cm, digest) =>
          (if LeanStageWorks.billsStageWork(cm) then cm.copy(showtimes = LeanListing.unread) else cm) -> digest }))))
    }
    val intake = intakeOver(accepted, archive)
    archive.store(Multikino, clock.instant(), film(Multikino, "OPERA-SAMSON I DALILA", 0), film(Multikino, "Lalka", 0))
    def samson = intake.projectedByVenue(live).flatMap(_._2).map(_.listing).find(_.title.toUpperCase(java.util.Locale.ROOT).contains("SAMSON")).get
    samson.screenings.isUnknown shouldBe true          // read, its days unknown — not "screens on none"
    failing = false
    samson.screenings.days shouldBe Seq(start.toLocalDate)   // the row never moved, yet read again
    val reads = archive.rowsRead
    thePoint {
      samson.screenings.days shouldBe Seq(start.toLocalDate)
      archive.rowsRead shouldBe reads                     // known now: held, not read again
    }
  }

  "the projection's listing read" should "read again only the venues whose listing moved, and give what a whole read gives" in {
    val w = new World
    w.archiveLalkaAndDiuna()
    w.archive.store(KinoApollo, clock.instant(), film(KinoApollo, "Obcy", 3))
    w.project() shouldBe ((w.whole, 3))                        // the first read is whole
    w.project() shouldBe ((w.whole, 0))                        // nothing moved: no row read
    w.projectAfterHeliosMoves() shouldBe ((w.whole, 1))        // Helios, and Helios alone
  }

  // A boot's take-up reads every venue's listing (`identities`) seconds before the first projection reads them whole:
  // the same rows decoded twice (worker-us: ~100k listings each time). The take-up's read is the projection's first.
  it should "take its first read from the model's take-up, reading again only what moved since" in {
    val w = new World
    w.archiveLalkaAndDiuna()
    w.accepted.store(KinoApollo, clock.instant(), film(KinoApollo, "Obcy", 3))
    w.intake.identities(live).map(_._1).toSet shouldBe Set(Multikino, Helios, KinoApollo)
    w.project() shouldBe ((w.whole, 0))                        // nothing moved since the take-up: no row read
    w.projectAfterHeliosMoves() shouldBe ((w.whole, 1))        // Helios, and Helios alone
  }

  it should "keep its own read when the model is taken up again later" in {
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 1))
    w.project() shouldBe ((w.whole, 1))
    w.archive.store(Multikino, clock.instant().plusSeconds(60), film(Multikino, "Lalka", 0, 1, 2))
    w.intake.identities(live)                                  // a rebuild's take-up: not the projection's read
    thePoint {
      w.project() shouldBe ((w.whole, 1))                        // the projection's stamp still sees Multikino moved
    }
  }

  it should "see an accepted listing filed at the same instant as the one it holds" in {
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 1))
    w.intake.recordCinemaScrape(Multikino, Seq(film(Multikino, "Lalka", 0, 1)), listingIsComplete = true, sourceKey = None, viaFallback = false)
    w.intake.projectedByVenue(live).flatMap(_._2) shouldBe w.whole
    // The same clock instant, another listing: the stamp cannot tell, the write can.
    w.intake.recordCinemaScrape(Multikino, Seq(film(Multikino, "Lalka", 0, 1), film(Multikino, "Diuna", 5)), listingIsComplete = true,
      sourceKey = None, viaFallback = false)
    thePoint {
      w.intake.projectedByVenue(live).flatMap(_._2).map(_.listing.title).toSet shouldBe Set("Lalka", "Diuna")
      w.intake.projectedByVenue(live).flatMap(_._2) shouldBe w.whole
    }
  }

  it should "see a venue's archived scrape filed at the same instant as the one it holds, once the intake has taken it" in {
    val w = new World
    w.archive.store(Helios, clock.instant(), film(Helios, "Diuna", 2))
    w.project()
    // Archived first at the pinned instant, then handed to the intake, which keeps the archive's as the venue's own.
    w.archive.store(Helios, clock.instant(), film(Helios, "Diuna", 2, 4))
    w.intake.recordCinemaScrape(Helios, Seq(film(Helios, "Diuna", 2, 4)), listingIsComplete = true, sourceKey = None, viaFallback = false)
    w.project()._1 shouldBe w.whole
  }

  it should "drop a venue no longer live, and read whole every so often whatever the stamps say" in {
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0))
    w.archive.store(KinoMuza, clock.instant(), film(KinoMuza, "Obcy", 1))
    w.project()._2 shouldBe 2                                  // call 1: whole
    w.project(Seq(Multikino))._1.map(_.listing.cinema).toSet shouldBe Set(Multikino)
    w.project()._2 shouldBe 1                                  // KinoMuza back: read again
    (4 to IdentityListingIntake.WholeReadEvery).foreach(_ => w.project()._2 shouldBe 0)
    w.project() shouldBe ((w.whole, 2))                        // the thirteenth call: whole again
  }

  // Recordings were replayed whole while prod took the archives up lean, so four rules reading what the lean read drops
  // measured cured and were dead in prod, 10-15 to 10-21 (17da3656b). Every source of the model now reads through
  // `ModelRead`: the take-up's read of the archives must be exactly what it gives a replay of the same rows.
  "the identity model's take-up" should "read each listing as a replay of the same archive reads it (ModelRead), days and season alike" in {
    val w = new World
    val relay = film(Multikino, "NT Live: Hamlet", 2, 50)
    LeanStageWorks.billsStageWork(relay) shouldBe true
    w.archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 30, 400), relay)
    w.archive.store(Helios, clock.instant(), film(Helios, "Diuna", 2))
    w.intake.recordCinemaScrape(KinoMuza, Seq(film(KinoMuza, "Obcy", 1, 900)), listingIsComplete = true, sourceKey = None, viaFallback = false)
    def held(listings: Seq[Listing]) = listings.map(l => (l, l.screenings)).sortBy(_._1)
    val taken = held(Listing.all(w.intake.identities(live), normalizer))
    thePoint {
      taken shouldBe held(ModelRead.all(w.intake.listings(live), normalizer))
      taken.collect { case (l, days) if l.rawTitle == "NT Live: Hamlet" => days.days.size } shouldBe Seq(2)
      // read lean again, a lean listing reads the same: whoever holds one need not ask how it was read
      held(ModelRead.all(w.intake.identities(live), normalizer)) shouldBe taken
    }
  }

  // Neither the identity model's take-up nor the projection keeps a showtime, yet a US boot decoded every one in the
  // archive for them: ~11 CPU-s of `ShowtimeCodec.read` at take-up (JFR). The projection wants only their digest.
  "the identity model's take-up and the projection's listing read" should "read the archives without their showtimes, each film's season kept" in {
    val w = new World
    w.archiveLalkaAndDiuna()
    w.intake.recordCinemaScrape(Helios, Seq(film(Helios, "Diuna", 2, 3)), listingIsComplete = true, sourceKey = None, viaFallback = false)
    val taken = w.intake.identities(live)
    // no showtime of a film billing no stage work: its first day as the season alone (`LeanListing.seasonOnly`)
    taken.flatMap(_._2).map(f => Listing.of(f.cinema, f, normalizer).screenings) shouldBe
      taken.flatMap(_._2).map(_ => ScreeningDays.ofSeason(clock.instant().atZone(java.time.ZoneOffset.UTC).toLocalDate))
    taken.flatMap(_._2).flatMap(_.showtimes).filterNot(_.dateTime.toLocalDate == models.LeanListing.SeasonOnlyDay).map(_.bookingUrl) shouldBe
      Seq.fill(taken.flatMap(_._2).size)(None)
    taken.map { case (c, fs) => c -> fs.map(_.movie.title) } shouldBe w.intake.listings(live).map { case (c, fs) => c -> fs.map(_.movie.title) }
    def wholeRead[A](body: => A): (A, Int) = {
      val before = w.accepted.wholeRowsRead + w.archive.wholeRowsRead
      val value  = body
      (value, w.accepted.wholeRowsRead + w.archive.wholeRowsRead - before)
    }
    wholeRead(w.intake.identities(live))._2 shouldBe 0
    val expected = w.whole
    wholeRead(w.project()._1) shouldBe ((expected, 0))
    w.archive.store(Helios, clock.instant().plusSeconds(60), film(Helios, "Diuna", 2, 4))
    w.intake.recordCinemaScrape(Helios, Seq(film(Helios, "Diuna", 2, 4)), listingIsComplete = true, sourceKey = None, viaFallback = false)
    val moved = w.whole
    thePoint {
      moved should not be expected
      wholeRead(w.project()._1) shouldBe ((moved, 0))             // a showtime moved: its digest tells
    }
  }

  it should "project a listing the identity model holds the same as the model's object, not a copy of it" in {
    // A venue read again is projected from new rows. Each projected as a listing of its own, the projection held a second
    // copy of every listing the model holds (worker-us: 100k listings, their keys and catalogue ids).
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 1), film(Multikino, "Obcy", 2))
    val modelled = w.whole.map(_.listing).filter(_.title == "Lalka")
    w.intake.adopt(modelled)
    w.archive.store(Multikino, clock.instant().plusSeconds(60), film(Multikino, "Lalka", 0, 1, 3), film(Multikino, "Obcy", 2))
    w.project()._1 shouldBe w.whole
    // Read again, the venue takes the model's object at the next adoption, not at the read.
    w.intake.adopt(modelled)
    val (read, rows) = w.project()
    thePoint {
      rows shouldBe 0
      read shouldBe w.whole
      read.find(_.listing.title == "Lalka").get.listing should be theSameInstanceAs modelled.head
      read.find(_.listing.title == "Obcy").get.listing should not be theSameInstanceAs (w.whole.find(_.listing.title == "Obcy").get.listing)
    }
  }

  it should "keep a re-published poster over the model's object holding the old one" in {
    // The listing's equality leaves its poster out: adopted as "the same", the model's object put the old poster back
    val w = new World
    w.projectedLalka()
    val modelled = w.whole.map(_.listing).map(_.copy(poster = Some("https://kino.example/old.jpg")))
    w.intake.adopt(modelled)
    w.project()._1.map(_.listing.poster) shouldBe w.whole.map(_.listing.poster)
  }

  it should "not look the model's listings up again for a venue holding the model's objects throughout" in {
    // Each projection hands the intake the model's 100k listings; built into a map and looked up venue by venue every
    // time, that was ~5% of a US projection's CPU (JFR) for venues that had long taken them.
    val w = new World
    w.projectedLalka()
    val modelled = w.whole.map(_.listing)
    w.intake.adopt(modelled)
    var looked = 0
    val counting = new scala.collection.immutable.IndexedSeq[Listing] {
      def length: Int = modelled.length
      def apply(i: Int): Listing = { looked += 1; modelled(i) }
    }
    w.intake.adopt(counting)
    looked shouldBe 0
  }

  it should "hold the model's object for a listing read before the model was adopted, without reading it again" in {
    // A worker's first projection reads every venue before the model's listings reach the intake, and a venue that did not
    // move is read again only by the whole read every twelfth call: an hour at the five-minute period, so worker-us held
    // the copy beside the model's (98k listings, their keys and catalogue ids) for its first hour after every deploy.
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 1), film(Multikino, "Obcy", 2))
    val (first, _) = w.project()
    val modelled = w.whole.map(_.listing).filter(_.title == "Lalka")
    w.intake.adopt(modelled)
    val (read, rows) = w.project()
    rows shouldBe 0
    read shouldBe first
    read.find(_.listing.title == "Lalka").get.listing should be theSameInstanceAs modelled.head
    read.find(_.listing.title == "Obcy").get should be theSameInstanceAs first.find(_.listing.title == "Obcy").get
  }

  it should "keep, reading a venue again, the object it held for each listing read exactly as it was" in {
    // prod 2026-10-24: the hourly whole read projected every venue anew, so through that projection worker-us held a second
    // copy of all ~96k listings beside the model's own (the projection's index re-keyed to the copies), and its 768 MiB
    // old gen went 525 -> 768 MiB in 30 s, ~80 full GCs reclaiming nothing, OOM-killed nine minutes later.
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 1), film(Multikino, "Obcy", 2))
    w.archive.store(Helios, clock.instant(), film(Helios, "Diuna", 2), film(Helios, "Lalka", 3))
    w.project()                                                // call 1: whole
    val modelled = w.whole.map(_.listing)
    w.intake.adopt(modelled)
    val held = w.intake.projectedByVenue(live).toMap           // call 2: the model's objects throughout
    (3 to IdentityListingIntake.WholeReadEvery).foreach(_ => w.project()._2 shouldBe 0)
    w.archive.store(Helios, clock.instant().plusSeconds(60), film(Helios, "Diuna", 2, 4), film(Helios, "Lalka", 3))
    val before = w.reads
    val read   = w.intake.projectedByVenue(live)               // the thirteenth call: whole again
    w.reads - before shouldBe 2
    read.flatMap(_._2) shouldBe w.whole
    val now = read.toMap
    now(Multikino) should be theSameInstanceAs held(Multikino) // unmoved: the very listing the index and the model hold
    now(Helios).find(_.listing.title == "Lalka").get should be theSameInstanceAs held(Helios).find(_.listing.title == "Lalka").get
    val diuna = now(Helios).find(_.listing.title == "Diuna").get
    thePoint {
      diuna should not be theSameInstanceAs (held(Helios).find(_.listing.title == "Diuna").get)
      diuna.showtimes should not be held(Helios).find(_.listing.title == "Diuna").get.showtimes
    }
  }

  it should "take, reading a venue again, the listing as read where it moved only outside the model's equality" in {
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0, 1))
    w.intake.adopt(w.project()._1.map(_.listing))
    val held = w.intake.projectedByVenue(live).toMap
    val reposted = film(Multikino, "Lalka", 0, 1).copy(posterUrl = Some("https://kino.example/new.jpg"))
    w.archive.store(Multikino, clock.instant().plusSeconds(60), reposted)
    val now = w.intake.projectedByVenue(live).toMap
    now(Multikino) should not be theSameInstanceAs (held(Multikino))
    now(Multikino).map(_.listing.poster) shouldBe Seq(Some("https://kino.example/new.jpg"))
  }

  it should "read again, between two reads of the stamps, only the venues it took a scrape of" in {
    // A projection run on the intake's own scrapes reads its listings by `projectedChanged`: no archive's stamps, only
    // the venues the intake took since. A row another process filed is read by the next stamped read.
    val w = new World
    w.archiveLalkaAndDiuna()
    w.project()
    w.changed() shouldBe ((w.whole, 0))                        // nothing taken: nothing read
    w.intake.recordCinemaScrape(Helios, Seq(film(Helios, "Diuna", 2, 4)), listingIsComplete = true, sourceKey = None, viaFallback = false)
    w.changed() shouldBe ((w.whole, 1))                        // Helios, which it took, and Helios alone
    w.archive.store(Multikino, clock.instant().plusSeconds(60), film(Multikino, "Lalka", 0, 1, 5))
    val (between, read) = w.changed()
    thePoint {
      read shouldBe 0                                            // filed elsewhere: not this read's to see
      between should not be w.whole
      w.project() shouldBe ((w.whole, 1))                        // the stamps see it
    }
  }

  /** An intake whose first accepted-archive read waits on `release` once it has signalled `entered`; Lalka is archived. */
  private def gatedIntake(): (java.util.concurrent.CountDownLatch, java.util.concurrent.CountDownLatch, IdentityListingIntake) = {
    val entered, release = new java.util.concurrent.CountDownLatch(1)
    val first = new java.util.concurrent.atomic.AtomicBoolean(true)
    val accepted = new Counting {
      override def scanLean(keep: Cinema => Boolean, keepsDays: CinemaMovie => Boolean)(consume: Seq[LeanListing] => Unit): tools.ScanOutcome = {
        if first.getAndSet(false) then { entered.countDown(); release.await() }
        super.scanLean(keep, keepsDays)(consume)
      }
    }
    val archive = new Counting
    archive.store(Multikino, clock.instant(), film(Multikino, "Lalka", 0))
    (entered, release, intakeOver(accepted, archive))
  }

  // A projection's listing read held the intake's monitor across both archives' reads (the concurrency review's L8), and
  // the model's take-up waited on it for its boot seed: a take-up never waits on a projection's archive reads.
  "the identity model's take-up" should "answer while a projection's listing read is still reading the archives" in {
    val (entered, release, intake) = gatedIntake()
    val projection = java.util.concurrent.CompletableFuture.supplyAsync(() => intake.projectedByVenue(live).flatMap(_._2))
    entered.await(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
    val takenUp = tools.Answered.at("the take-up's archive read")(intake.identities(live))
    release.countDown()
    thePoint {
      takenUp.flatMap(_._2).map(_.movie.title) shouldBe Seq("Lalka")
      projection.get(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS).map(_.listing.title) shouldBe Seq("Lalka")
    }
  }

  it should "answer a take-up after its own first read from what it holds, and take nothing for the projection from it" in {
    val w = new World
    w.archiveLalkaAndDiuna()
    val read = w.project()._1
    w.intake.identities(live).map(_._1).toSet shouldBe Set(Multikino, Helios)
    w.project() shouldBe ((read, 0))
  }

  it should "drop a boot's seed once the projection has read for itself while the take-up was reading" in {
    val (entered, release, intake) = gatedIntake()
    val takeUp = java.util.concurrent.CompletableFuture.supplyAsync(() => intake.identities(live))
    entered.await(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
    val projected = intake.projectedByVenue(live).flatMap(_._2)
    release.countDown()
    takeUp.get(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
    thePoint {
      projected.map(_.listing.title) shouldBe Seq("Lalka")
      intake.projectedByVenue(live).flatMap(_._2) shouldBe projected
    }
  }

  it should "hold a stage relay's days across a read of its venue again, by the days it read" in {
    val w = new World
    w.archive.store(Multikino, clock.instant(), film(Multikino, "NT Live: Hamlet", 0, 1))
    val (first, _) = w.project()
    w.archive.store(Multikino, clock.instant().plusSeconds(60), film(Multikino, "NT Live: Hamlet", 0, 1))
    val (again, read) = w.project()
    thePoint {
      first.map(_.listing.screenings.isEmpty) shouldBe Seq(false)
      read shouldBe 1
      again shouldBe first
    }
  }

  "a projection's read of an archive that stops after its first page" should "hold nothing of it: a partial read is not a smaller archive" in {
    val rows   = Seq(ArchivedScrape(Multikino, Cinema.cityOf(Multikino), Some(models.SuccessfulScrape(clock.instant(), listingComplete = true, Seq(film(Multikino, "Lalka", 0)))), None),
      ArchivedScrape(Helios, Cinema.cityOf(Helios), Some(models.SuccessfulScrape(clock.instant(), listingComplete = true, Seq(film(Helios, "Diuna", 1)))), None))
    intakeOver(new PagedScrapeArchive(Nil, 1), new PagedScrapeArchive(rows, 1, completes = false)).projectedByVenue(live) shouldBe empty
  }

  "The model's reading of a venue's films" should "keep no showing day of a film billing no stage work, one listing a key; the whole reading keeps them" in {
    val rows   = Seq(Helios -> Seq(film(Helios, "Lalka", 0, 1), film(Helios, "Lalka", 0, 1)))
    val (lean, whole) = (ModelRead.corpus(rows, normalizer), ModelRead.whole(rows, normalizer))
    (lean.size, whole.size) shouldBe ((1, 1))
    lean.head.screenings should not be ScreeningDays.None                    // its season stays
    thePoint { lean.head.screenings should not be whole.head.screenings }    // its days do not
  }
}
