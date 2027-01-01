package integration

import tools.{SpecTimeouts, VersionedWrite}

import models.{Cinema, CinemaMovie, ContentStamp, EmptyListing, Movie, Multikino, ScrapeAttempt, ScrapeOutcome, Showtime}
import org.mongodb.scala.model.Filters
import org.mongodb.scala.SingleObservableFuture
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.ScrapeGuardState
import services.scrapes.{MongoScrapeArchiveRepository, MongoScrapeGuardLedger, ScrapeArchiveRepository}

import java.time.{Instant, LocalDateTime}
import scala.concurrent.Await
import ratchets.testsupport.ThePoint.thePoint

/**
 * The macro-derived BSON codecs for `cinema_scrapes` can only fail at RUNTIME —
 * a missing provider for a nested type compiles fine and blows up on the first
 * write, and an `IgnoreNone` field with no default decodes as a missing-field
 * error on read. So the round-trip has to run against a real Mongo, with a film
 * that populates every optional and every collection field.
 *
 * The "keep the last good listing" rule is equally storage-shaped here: it is
 * enforced by a conditional update, not by the in-memory branch the unit spec
 * exercises, so it is re-asserted against the real collection.
 *
 * Requires MONGODB_URI; skips otherwise.
 */
class ScrapeArchiveIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {

  // A database of its own: the archive row is keyed by the cinema's name, which any other
  // suite archiving a Multikino scrape would share.
  protected def databasePurpose: String = "scrape-archive"
  private val db       = isolated.database

  private val Morning = Instant.parse("2026-07-28T09:00:00Z")
  private val Noon    = Instant.parse("2026-07-28T12:00:00Z")
  private val Evening = Instant.parse("2026-07-28T18:00:00Z")

  private def purge(): Unit =
    Await.result(db.getCollection(ScrapeArchiveRepository.Collection)
      .deleteOne(Filters.eq("_id", Multikino.displayName)).toFuture(), SpecTimeouts.Io)

  /** `body`, then the archive row it wrote purged, however it ends: the test's last statement stays inside it, the marker's place. */
  private def purging[A](body: => A): A = try body finally { purge(); () }

  private def rowCount(): Long =
    Await.result(db.getCollection(ScrapeArchiveRepository.Collection)
      .countDocuments(Filters.eq("_id", Multikino.displayName)).toFuture(), SpecTimeouts.Io)

  private val fullyPopulated = CinemaMovie(
    movie       = Movie("Diuna", Some(155), Some(2026), Seq("USA", "Kanada"), Seq("Sci-Fi", "Przygodowy"),
                        Some("Dune"), Some("DIUNA (2026) — NAPISY")),
    cinema      = Multikino,
    posterUrl   = Some("https://example.test/poster.jpg"),
    filmUrl     = Some("https://example.test/film/diuna"),
    synopsis    = Some("Paul Atryda wyrusza na Arrakis."),
    cast        = Seq("Timothée Chalamet", "Zendaya"),
    director    = Seq("Denis Villeneuve"),
    showtimes   = Seq(
      Showtime(LocalDateTime.of(2026, 8, 1, 18, 30), Some("https://example.test/book/1"), Some("Sala 4"), List("2D", "NAP")),
      // Every optional absent — the IgnoreNone path that decodes back to None/Nil.
      Showtime(LocalDateTime.of(2026, 8, 1, 21, 0), None)
    ),
    externalIds = Map("filmweb" -> "123456"),
    trailerUrl  = Some("https://youtube.test/watch?v=abc"),
    ageRating   = Some("15")
  )

  private val minimal = CinemaMovie(Movie("Anora"), Multikino, None, None, None, Seq.empty, Seq.empty,
    Seq(Showtime(LocalDateTime.of(2026, 8, 2, 12, 0), None)))

  private def scraped(at: Instant, films: Seq[CinemaMovie]) =
    ScrapeAttempt(Multikino, Cinema.cityOf(Multikino), at, listingComplete = true, films)

  private def blank(at: Instant) =
    ScrapeAttempt(Multikino, Cinema.cityOf(Multikino), at, listingComplete = true, films = Seq.empty)

  private def threw(at: Instant, error: String) =
    ScrapeAttempt(Multikino, Cinema.cityOf(Multikino), at, listingComplete = true, Seq.empty, error = Some(error))

  /** The lean films of Multikino's archived scrapes, as a complete lean scan reads them. */
  private def leanFilmsOfMultikino(repository: MongoScrapeArchiveRepository) = {
    val lean = Seq.newBuilder[models.LeanListing]
    repository.scanLean(_ == Multikino, services.identity.LeanStageWorks.billsStageWork)(lean ++= _).isComplete shouldBe true
    lean.result().flatMap(_.films)
  }

  "MongoScrapeArchiveRepository" should "round-trip a full scrape through real BSON" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    repository.enabled shouldBe true
    purging {
      repository.record(scraped(Noon, Seq(fullyPopulated, minimal)))

      val stored = repository.find(Multikino).getOrElse(fail("nothing archived"))
      stored.cinema    shouldBe Multikino
      stored.city      shouldBe Cinema.cityOf(Multikino)
      stored.contentAt shouldBe Some(Noon)
      stored.outcome   shouldBe ScrapeOutcome.Ok
      stored.lastSuccess.map(_.listingComplete) shouldBe Some(true)
      stored.films should have size 2

      val diuna = stored.films.find(_.movie.title == "Diuna").getOrElse(fail("Diuna missing"))
      thePoint {
        diuna shouldBe fullyPopulated
        // Spelled out, because each of these is a field a replay would silently
        // lose if its codec were wrong rather than absent.
        diuna.movie.originalTitle     shouldBe Some("Dune")
        diuna.movie.countries         shouldBe Seq("USA", "Kanada")
        diuna.externalIds             shouldBe Map("filmweb" -> "123456")
        diuna.ageRating               shouldBe Some("15")
        diuna.showtimes.head.room     shouldBe Some("Sala 4")
        diuna.showtimes.head.format   shouldBe List("2D", "NAP")
        diuna.showtimes(1).bookingUrl shouldBe None
        diuna.showtimes(1).room       shouldBe None
        diuna.showtimes(1).format     shouldBe Nil

        stored.films.find(_.movie.title == "Anora").getOrElse(fail("Anora missing")) shouldBe minimal
      }
    }
  }

  // The identity model's take-up and the projection's listing read keep no showtime: a US boot decoded every one in
  // the archive for them (~11 CPU-s of `ShowtimeCodec.read`, JFR). A lean scan leaves them on the server — all but each
  // film's first day, the season it screens in, which the identity rules read of every listing (prod 2026-10-21: with
  // none, DE "The Killer" and Pornfilmfestival's "The more the merrier" kept films every recording's whole read refused).
  it should "scan the listings without their showtimes, each film's digest and season read instead" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Noon, Seq(fullyPopulated, minimal)))
      val lean = Seq.newBuilder[models.LeanListing]
      repository.scanLean(_ == Multikino, services.identity.LeanStageWorks.billsStageWork)(lean ++= _).isComplete shouldBe true
      lean.result().map(l => (l.cinema, l.at, l.films)) shouldBe
        Seq((Multikino, Noon, Seq(fullyPopulated, minimal).map(f => models.LeanListing.leanFilm(f, services.identity.LeanStageWorks.billsStageWork) -> f.showtimes.##)))
      lean.result().flatMap(_.films).map(_._1.showtimes) shouldBe
        Seq(java.time.LocalDate.of(2026, 8, 1), java.time.LocalDate.of(2026, 8, 2)).map(models.LeanListing.seasonOnly)
    }
  }

  // prod 2026-10-06: the lean read left every showtime on the server, so no stage relay screened on any day and the
  // broadcast take never ran. A film billing a stage work keeps its days, read from the server for it alone.
  it should "scan lean a film billing a stage work with the days it screens on, and no other film's" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    val relay = minimal.copy(movie = Movie("OPERA-SAMSON I DALILA"), showtimes = Seq(
      Showtime(LocalDateTime.of(2026, 12, 5, 18, 0), Some("https://example.org/a")), Showtime(LocalDateTime.of(2026, 12, 5, 21, 0), None),
      Showtime(LocalDateTime.of(2026, 12, 26, 18, 0), None)))
    purging {
      repository.record(scraped(Noon, Seq(fullyPopulated, relay, minimal)))
      val leanFilms = leanFilmsOfMultikino(repository)
      leanFilms shouldBe Seq(fullyPopulated, relay, minimal).map(f => models.LeanListing.leanFilm(f, services.identity.LeanStageWorks.billsStageWork) -> f.showtimes.##)
      leanFilms.map(_._1.showtimes.map(_.dateTime.toLocalDate)) shouldBe
        Seq(Seq(models.LeanListing.SeasonOnlyDay, java.time.LocalDate.of(2026, 8, 1)),
          Seq(java.time.LocalDate.of(2026, 12, 5), java.time.LocalDate.of(2026, 12, 26)),
          Seq(models.LeanListing.SeasonOnlyDay, java.time.LocalDate.of(2026, 8, 2)))
    }
  }

  it should "scan lean whole when the relays' days cannot be read, their days unknown and counted, then read them next" in {
    var failing = true
    var unread  = 0
    val repository = new MongoScrapeArchiveRepository(Some(db), daysUnread = () => unread += 1) {
      override protected def screeningDays(films: Seq[(String, Int, String)]) =
        if failing then throw new RuntimeException("injected: the days' aggregate timed out") else super.screeningDays(films)
    }
    val relay = minimal.copy(movie = Movie("OPERA-SAMSON I DALILA"), showtimes = Seq(Showtime(LocalDateTime.of(2026, 12, 5, 18, 0), None)))
    def scanned() = leanFilmsOfMultikino(repository).map(_._1)
    purging {
      repository.record(scraped(Noon, Seq(fullyPopulated, relay)))
      val august = models.LeanListing.seasonOnly(java.time.LocalDate.of(2026, 8, 1))
      scanned().map(_.showtimes) shouldBe Seq(august, models.LeanListing.unread)
      unread shouldBe 1
      failing = false
      thePoint {
        scanned().map(_.showtimes) shouldBe Seq(august, Seq(Showtime(LocalDateTime.of(2026, 12, 5, 0, 0), None)))
        unread shouldBe 1
      }
    }
  }

  // A first-day read that fails costs the season, never the listing: the identity rules read the film without a season
  // until the next scan dates it.
  it should "scan lean a listing whose films' first days cannot be read, each film without its season" in {
    val repository = new MongoScrapeArchiveRepository(Some(db)) {
      override protected def firstDays(venues: Seq[String]) = throw new RuntimeException("injected: the first days' aggregate timed out")
    }
    purging {
      repository.record(scraped(Noon, Seq(fullyPopulated, minimal)))
      leanFilmsOfMultikino(repository).map(_._1.showtimes) shouldBe Seq(Nil, Nil)
    }
  }

  it should "scan whole a listing stored before its films carried a showtimes digest" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Noon, Seq(fullyPopulated, minimal)))
      Await.result(db.getCollection(ScrapeArchiveRepository.Collection).updateOne(Filters.eq("_id", Multikino.displayName),
        org.mongodb.scala.model.Updates.unset("films.$[].showtimesDigest")).toFuture(), SpecTimeouts.Io)
      leanFilmsOfMultikino(repository) shouldBe Seq(fullyPopulated, minimal).map(f => models.LeanListing.leanFilm(f, services.identity.LeanStageWorks.billsStageWork) -> f.showtimes.##)
    }
  }

  // A success is `$set` field by field (the row carries the guard ledger's fields too), and an
  // IgnoreNone field that is None encodes as nothing to set: the previous scrape's value stayed
  // on the row, where the replace it succeeded dropped it.
  it should "clear an optional field the latest scrape no longer carries" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Morning, Seq(minimal)))
      repository.record(scraped(Noon, Seq(minimal)).copy(city = None))
      repository.find(Multikino).map(_.city) shouldBe Some(None)
    }
  }

  // The barren census reads through this projection rather than `findAll`, because
  // an ArchivedScrape carries its whole parsed listing and the census wants one
  // instant per cinema. Worth an integration test because the projection is real
  // BSON: a mis-named field decodes to None, which the census would then publish as
  // "this cinema has never produced anything".
  it should "project the last content timestamp without decoding the archived films" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Noon, Seq(fullyPopulated, minimal)))
      repository.contentStamps().get(Multikino.displayName).flatMap(_.lastContentAt) shouldBe Some(Noon)
    }
  }

  it should "keep reporting the last CONTENT timestamp after the cinema goes blank" in {
    // The whole point: a cinema that keeps scraping cleanly and returning nothing
    // must keep aging from its last real listing, not reset to the blank attempt.
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Morning, Seq(minimal)))
      repository.record(blank(Noon))
      repository.record(blank(Evening))
      repository.contentStamps().get(Multikino.displayName).flatMap(_.lastContentAt) shouldBe Some(Morning)
    }
  }

  it should "report None for a cinema that has only ever come back blank" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(blank(Noon))
      repository.contentStamps().get(Multikino.displayName) shouldBe Some(ContentStamp(None))
    }
  }

  // Real BSON again: the flag is read through a NESTED projection, and a mis-spelled path would
  // decode as false — every closed-for-season venue back in the stale count.
  it should "project the no-schedule stamp of the newest barren attempt, and clear it on the next" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Morning, Seq(minimal)))
      repository.record(blank(Noon).copy(emptyListing = models.EmptyListing.NoScheduleListed))
      repository.contentStamps().get(Multikino.displayName) shouldBe Some(ContentStamp(Some(Morning), emptyListing = EmptyListing.NoScheduleListed))
      repository.find(Multikino).flatMap(_.lastBarren).map(_.noScheduleListed) shouldBe Some(true)

      repository.record(blank(Evening))
      thePoint {
        repository.contentStamps().get(Multikino.displayName) shouldBe Some(ContentStamp(Some(Morning), emptyListing = EmptyListing.Unvouched))
      }
    }
  }

  it should "replace the row on re-scrape rather than accumulate" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Morning, Seq(fullyPopulated, minimal)))
      repository.record(scraped(Noon, Seq(minimal)))

      val stored = repository.find(Multikino).getOrElse(fail("nothing archived"))
      thePoint {
        stored.films.map(_.movie.title) shouldBe Seq("Anora")
        stored.contentAt                shouldBe Some(Noon)
        rowCount()                      shouldBe 1L
      }
    }
  }

  it should "keep the stored listing when a later scrape comes back empty or throws" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Morning, Seq(fullyPopulated)))
      repository.record(blank(Noon))

      val afterBlank = repository.find(Multikino).getOrElse(fail("nothing archived"))
      afterBlank.films.map(_.movie.title) shouldBe Seq("Diuna")
      afterBlank.contentAt                shouldBe Some(Morning)
      afterBlank.outcome                  shouldBe ScrapeOutcome.Empty
      afterBlank.lastBarren.map(_.at)     shouldBe Some(Noon)
      afterBlank.current                  shouldBe false

      repository.record(threw(Evening, "503 from multikino.pl"))
      val afterThrow = repository.find(Multikino).getOrElse(fail("nothing archived"))
      thePoint {
        afterThrow.films.map(_.movie.title)    shouldBe Seq("Diuna")
        afterThrow.outcome                     shouldBe ScrapeOutcome.Failed
        afterThrow.lastBarren.flatMap(_.error) shouldBe Some("503 from multikino.pl")
        afterThrow.lastBarren.map(_.at)        shouldBe Some(Evening)
        rowCount()                             shouldBe 1L
      }
    }
  }

  it should "clear the barren marker when the cinema recovers" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Morning, Seq(fullyPopulated)))
      repository.record(threw(Noon, "503"))
      repository.record(scraped(Evening, Seq(minimal)))

      val stored = repository.find(Multikino).getOrElse(fail("nothing archived"))
      thePoint {
        stored.lastBarren               shouldBe None
        stored.outcome                  shouldBe ScrapeOutcome.Ok
        stored.current                  shouldBe true
        stored.films.map(_.movie.title) shouldBe Seq("Anora")
      }
    }
  }

  it should "ignore a barren attempt older than the stored listing" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(scraped(Noon, Seq(fullyPopulated)))
      repository.record(blank(Morning))

      val stored = repository.find(Multikino).getOrElse(fail("nothing archived"))
      thePoint {
        stored.lastBarren shouldBe None
        stored.current    shouldBe true
      }
    }
  }

  it should "record a cinema that has only ever failed as a listing-less row" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(threw(Noon, "DNS failure"))

      val stored = repository.find(Multikino).getOrElse(fail("nothing archived"))
      stored.lastSuccess                     shouldBe None
      stored.films                           shouldBe empty
      stored.outcome                         shouldBe ScrapeOutcome.Failed
      stored.lastBarren.flatMap(_.error)     shouldBe Some("DNS failure")
      // …and a later real scrape fills it in without leaving a second row.
      repository.record(scraped(Evening, Seq(minimal)))
      thePoint {
        repository.find(Multikino).flatMap(_.contentAt) shouldBe Some(Evening)
        rowCount()                                      shouldBe 1L
      }
    }
  }

  // The field that decides whether a venue is BROKEN or GONE — and it only works
  // if it survives BSON: a `since` that failed to persist would read as "started
  // just now" on every attempt, and no venue would ever be quarantined.
  it should "persist how long a cinema has been failing, across attempts" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      repository.record(threw(Morning, "HttpStatusException: HTTP 404 for GET https://x/"))
      repository.record(threw(Evening, "HttpStatusException: HTTP 404 for GET https://x/"))

      val stored = repository.find(Multikino).getOrElse(fail("nothing archived")).lastBarren
        .getOrElse(fail("no barren marker"))
      thePoint {
        stored.at           shouldBe Evening
        stored.runStartedAt shouldBe Morning
        stored.failedRuns   shouldBe Some(2)
      }
    }
  }

  it should "no-op without a database rather than fail the scrape that fed it" in {
    val repository = new MongoScrapeArchiveRepository(None)
    repository.enabled shouldBe false
    repository.record(scraped(Noon, Seq(minimal)))
    thePoint {
      repository.find(Multikino) shouldBe None
      repository.findAll()       shouldBe empty
    }
  }

  // `read` tells a failed read from an absent row, and the identity intake leaves a scrape undecided on
  // a failure. A row the codec refuses is no failed read: answered as one, it would block its venue's
  // every scrape for good, where read as absent the next scrape's write replaces it.
  it should "read a row the codec refuses as absent, not as a failed read" in {
    val repository = new MongoScrapeArchiveRepository(Some(db))
    purging {
      Await.result(db.getCollection[org.bson.BsonDocument](ScrapeArchiveRepository.Collection).insertOne(
        org.bson.BsonDocument.parse(s"""{"_id": "${Multikino.displayName}", "scrapedAt": {"$$date": "2026-07-28T12:00:00Z"}, "films": "not a list"}""")
      ).toFuture(), SpecTimeouts.Io)

      repository.read(Multikino).isSuccess shouldBe true
      repository.read(Multikino).get shouldBe None

      repository.record(scraped(Evening, Seq(minimal)))
      thePoint {
        repository.find(Multikino).flatMap(_.lastSuccess).map(_.films) shouldBe Some(Seq(minimal))
      }
    }
  }

  "MongoScrapeGuardLedger" should "round-trip a venue's guard state, and read Fresh for one it never saw" in {
    purge()
    purging {
      val ledger = new MongoScrapeGuardLedger(Some(db))
      ledger.get(Multikino) shouldBe Some(ScrapeGuardState.Fresh)
      new MongoScrapeArchiveRepository(Some(db)).record(scraped(Morning, Seq(minimal)))
      ledger.get(Multikino) shouldBe Some(ScrapeGuardState.Fresh)
      val state = ScrapeGuardState(Some("filmweb.pl/cinema/2352"), depthRejections = 2, breadthRejections = 1)
      thePoint {
        ledger.putIf(Multikino, 0L, state) shouldBe VersionedWrite.Landed
        // A second instance: what a restarted worker would read.
        new MongoScrapeGuardLedger(Some(db)).get(Multikino) shouldBe Some(state)
      }
    }
  }

  // The runner hands a scrape to the intake FIRST and archives it after (CinemaScrapeRunner), so a venue's
  // first scrape is judged before its archive row exists: the ledger's update matched nothing and the
  // guard state that scrape decided was silently dropped.
  it should "keep the guard state of a venue's first scrape, judged before its archive row exists" in {
    purge()
    purging {
      val state = ScrapeGuardState(Some("filmweb.pl/cinema/2352"), depthRejections = 1)
      new MongoScrapeGuardLedger(Some(db)).putIf(Multikino, 0L, state) shouldBe VersionedWrite.Landed
      val archive = new MongoScrapeArchiveRepository(Some(db))
      // Until the archive writes, the guard-only row reads as a venue with no scrape on record, not a broken row.
      archive.read(Multikino).map(_.flatMap(_.films.headOption)) shouldBe scala.util.Success(None)
      noException should be thrownBy archive.findAll()
      archive.record(scraped(Morning, Seq(minimal)))

      thePoint {
        new MongoScrapeGuardLedger(Some(db)).get(Multikino) shouldBe Some(state)
        archive.find(Multikino).map(_.films.map(_.movie.title)) shouldBe Some(Seq(minimal.movie.title))
        rowCount() shouldBe 1
      }
    }
  }

  it should "survive the archive recording each scrape into the same row" in {
    // The archive writes EVERY tick (right after the guards run), so a wholesale row
    // replace would wipe the guard state on every scrape and reset the grace again.
    purge()
    purging {
      val archive = new MongoScrapeArchiveRepository(Some(db))
      val ledger  = new MongoScrapeGuardLedger(Some(db))
      archive.record(scraped(Morning, Seq(minimal)))
      val state = ScrapeGuardState(Some("filmweb.pl/cinema/2352"), depthRejections = 1)
      ledger.putIf(Multikino, 0L, state) shouldBe VersionedWrite.Landed

      archive.record(scraped(Noon, Seq(fullyPopulated)))
      archive.record(blank(Evening))

      ledger.get(Multikino) shouldBe Some(state)
      val row = archive.find(Multikino).get
      thePoint {
        row.films.map(_.movie.title) shouldBe Seq("Diuna")
        row.outcome shouldBe ScrapeOutcome.Empty
        archive.findAll().map(_.cinema) should contain(Multikino)
        rowCount() shouldBe 1
      }
    }
  }

  /** An archive where `other` lands once, between a blank scrape's read of its row and its write. */
  private def overtakenBy(other: ScrapeAttempt): MongoScrapeArchiveRepository = {
    var landed = false
    new MongoScrapeArchiveRepository(Some(db)) {
      override protected def barrenGuardRead(cinema: Cinema) = {
        val asRead = super.barrenGuardRead(cinema)
        if !landed then { landed = true; record(other) }
        asRead
      }
    }
  }

  // THE LOST UPDATE. The marker was decided on the row as read and then upserted on `_id` alone, so a
  // listing landing between that read and the write was marked barren behind it: a venue whose newest
  // scrape had films read as blank since a scrape OLDER than its listing.
  it should "not mark barren a listing that landed between the blank scrape's read and its write" in {
    val repository = overtakenBy(scraped(Noon, Seq(minimal)))
    purging {
      repository.record(blank(Morning))
      val stored = repository.find(Multikino).getOrElse(fail("nothing archived"))
      thePoint {
        stored.lastBarren shouldBe None
        stored.lastSuccess.map(_.at) shouldBe Some(Noon)
      }
    }
  }

  it should "continue a blank run another blank scrape wrote in between, rather than overwrite it" in {
    val repository = overtakenBy(blank(Morning))
    purging {
      repository.record(scraped(Morning.minusSeconds(3600), Seq(minimal)))
      repository.record(blank(Noon))
      val run = repository.find(Multikino).flatMap(_.lastBarren).getOrElse(fail("no barren marker"))
      thePoint {
        run.at shouldBe Noon
        run.since shouldBe Some(Morning)
      }
    }
  }
}
