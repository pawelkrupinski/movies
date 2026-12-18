package services.contracts

import java.time.{Instant, LocalDateTime}

import scala.concurrent.Await

import models.{ArchivedScrape, Cinema, CinemaMovie, Movie, Multikino, ScrapeAttempt, Showtime, SuccessfulScrape}
import org.mongodb.scala.SingleObservableFuture
import org.mongodb.scala.model.{Filters, Updates}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.scrapes.{InMemoryScrapeGuardLedger, ScrapeGuardLedger}
import models.ScrapeGuardState
import services.scrapes.{InMemoryScrapeArchiveRepository, MongoScrapeArchiveRepository, MongoScrapeGuardLedger, ScrapeArchiveRepository, VersionedScrapeArchive}
import tools.{IsolatedMongoDatabase, SpecTimeouts, Versioned, VersionedWrite}

/**
 * ONE behaviour suite for the two documents an identity landing reads, decides over and writes back -- a venue's guard
 * ledger entry and its accepted listing -- run against the Mongo stores and the in-memory ones: a write carries the
 * version its decision read and lands only while the document is still there (`VersionedWrite`), every other write
 * taking the version on, and a document stored before versions were kept reads as version 0.
 */
class VersionedListingStoresContractSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private lazy val isolatedDatabase = IsolatedMongoDatabase.open(mongoTarget, "versioned-listing-stores-contract")
  override protected def afterAll(): Unit = try isolatedDatabase.drop() finally super.afterAll()

  private val Morning = Instant.parse("2026-12-02T09:00:00Z")
  private val Noon    = Instant.parse("2026-12-02T12:00:00Z")

  private def film(title: String) = CinemaMovie(Movie(title), Multikino, None, None, None, Seq.empty, Seq.empty,
    Seq(Showtime(LocalDateTime.of(2026, 12, 3, 18, 0), None)))
  private def listing(at: Instant, titles: String*) = SuccessfulScrape(at, listingComplete = true, titles.map(film))
  private def titles(row: Versioned[Option[ArchivedScrape]]) = row.value.toSeq.flatMap(_.films.map(_.movie.title))
  private val city = Cinema.cityOf(Multikino)

  /** The rows a Mongo store keeps, emptied, so each case starts from no document. */
  private def emptied(): Unit =
    Seq(ScrapeArchiveRepository.Collection, "identity_listings").foreach(isolatedDatabase.freshCollection)

  private val ledgers: Seq[(String, () => ScrapeGuardLedger)] = Seq(
    "InMemoryScrapeGuardLedger" -> (() => new InMemoryScrapeGuardLedger),
    "MongoScrapeGuardLedger"    -> (() => { emptied(); new MongoScrapeGuardLedger(Some(isolatedDatabase.database)) }))

  private val archives: Seq[(String, () => VersionedScrapeArchive)] = Seq(
    "InMemoryScrapeArchiveRepository" -> (() => new InMemoryScrapeArchiveRepository),
    "MongoScrapeArchiveRepository"    -> (() => { emptied(); new MongoScrapeArchiveRepository(Some(isolatedDatabase.database), "identity_listings") }))

  ledgers.foreach { case (name, ledger) =>
    s"[$name]" should "read a venue it never saw as fresh at version 0, and take a write expecting 0 to version 1" in {
      val guards = ledger()
      guards.read(Multikino) shouldBe Some(Versioned(ScrapeGuardState.Fresh, 0L))
      val state = ScrapeGuardState(Some("filmweb.pl/cinema/2352"), depthRejections = 2, breadthRejections = 1)
      guards.putIf(Multikino, 0L, state) shouldBe VersionedWrite.Landed
      guards.read(Multikino) shouldBe Some(Versioned(state, 1L))
    }

    it should "refuse a write decided over a version another write has taken on, and keep the state that landed" in {
      val guards = ledger()
      val seen = guards.read(Multikino).map(_.version).getOrElse(fail("unreadable"))
      // Two landings read the venue at the same version; the first lands, the second must decide again.
      guards.putIf(Multikino, seen, ScrapeGuardState(depthRejections = 1)) shouldBe VersionedWrite.Landed
      guards.putIf(Multikino, seen, ScrapeGuardState(depthRejections = 1)) shouldBe VersionedWrite.Moved
      guards.read(Multikino) shouldBe Some(Versioned(ScrapeGuardState(depthRejections = 1), 1L))
      guards.putIf(Multikino, 1L, ScrapeGuardState(depthRejections = 2)) shouldBe VersionedWrite.Landed
      guards.get(Multikino) shouldBe Some(ScrapeGuardState(depthRejections = 2))
    }
  }

  archives.foreach { case (name, archive) =>
    s"[$name]" should "read an absent row at version 0 and take a listing expecting 0 to version 1" in {
      val rows = archive()
      rows.readVersioned(Multikino).get shouldBe Versioned(None, 0L)
      rows.replaceListingIf(0L, Multikino, city, listing(Morning, "Lalka")) shouldBe VersionedWrite.Landed
      val read = rows.readVersioned(Multikino).get
      read.version shouldBe 1L
      titles(read) shouldBe Seq("Lalka")
    }

    it should "refuse a listing decided over a row another listing has replaced" in {
      val rows = archive()
      rows.replaceListingIf(0L, Multikino, city, listing(Morning, "Lalka")) shouldBe VersionedWrite.Landed
      rows.replaceListingIf(0L, Multikino, city, listing(Noon, "Diuna")) shouldBe VersionedWrite.Moved
      titles(rows.readVersioned(Multikino).get) shouldBe Seq("Lalka")
      rows.replaceListingIf(1L, Multikino, city, listing(Noon, "Diuna")) shouldBe VersionedWrite.Landed
      rows.readVersioned(Multikino).get.version shouldBe 2L
    }

    it should "take the version on for every other write too, so a decision made before one is refused" in {
      val rows = archive()
      rows.record(ScrapeAttempt(Multikino, city, Morning, listingComplete = true, Seq(film("Lalka"))))
      val seen = rows.readVersioned(Multikino).get.version
      rows.record(ScrapeAttempt(Multikino, city, Noon, listingComplete = true, Seq.empty, error = Some("blank")))
      rows.readVersioned(Multikino).get.version should be > seen
      rows.replaceListingIf(seen, Multikino, city, listing(Noon, "Diuna")) shouldBe VersionedWrite.Moved
      titles(rows.readVersioned(Multikino).get) shouldBe Seq("Lalka")
    }
  }

  // Rows written before versions were kept have no version field at all: read as 0, with no migration to run.
  "a Mongo row stored before versions were kept" should "read as version 0, and its first conditional write expects 0" in {
    emptied()
    val database = isolatedDatabase.database
    val rows     = new MongoScrapeArchiveRepository(Some(database), "identity_listings")
    val guards   = new MongoScrapeGuardLedger(Some(database))
    def unversioned(collection: String, field: String): Unit = {
      Await.result(database.getCollection(collection).updateOne(Filters.eq("_id", Multikino.displayName), Updates.unset(field)).toFuture(), SpecTimeouts.Io)
      ()
    }
    rows.record(ScrapeAttempt(Multikino, city, Morning, listingComplete = true, Seq(film("Lalka"))))
    unversioned("identity_listings", "version")
    val old = rows.readVersioned(Multikino).get
    old.version shouldBe 0L
    titles(old) shouldBe Seq("Lalka")
    rows.replaceListingIf(0L, Multikino, city, listing(Noon, "Diuna")) shouldBe VersionedWrite.Landed
    rows.readVersioned(Multikino).get.version shouldBe 1L

    val state = ScrapeGuardState(Some("filmweb.pl/cinema/2352"), depthRejections = 1)
    guards.putIf(Multikino, 0L, state) shouldBe VersionedWrite.Landed
    unversioned(ScrapeArchiveRepository.Collection, "guardVersion")
    guards.read(Multikino) shouldBe Some(Versioned(state, 0L))
    guards.putIf(Multikino, 0L, ScrapeGuardState(depthRejections = 2)) shouldBe VersionedWrite.Landed
    guards.read(Multikino).map(_.version) shouldBe Some(1L)
  }
}
