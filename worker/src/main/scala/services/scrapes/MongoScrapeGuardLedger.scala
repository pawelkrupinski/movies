package services.scrapes

import scala.concurrent.Await
import scala.concurrent.duration.*

import models.Cinema
import org.bson.BsonString
import org.mongodb.scala.bson.BsonDocument
import org.mongodb.scala.model.{Filters, Projections, Updates}
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase}
import tools.MongoGuard
import services.scrapes.ScrapeGuardLedger
import models.ScrapeGuardState
import tools.{Versioned, VersionedWrite}

/**
 * [[ScrapeGuardLedger]] kept in `cinema_scrapes`, as a `guard` sub-document on the
 * venue's archive row: the row already exists per venue, is written by the one worker
 * that owns the country, and is where "what did this venue's last scrape look like"
 * already lives. The archive only ever `$set`s its own fields, so the two never
 * overwrite each other.
 *
 * Creates the row when the venue has none: the runner hands a scrape to the intake FIRST
 * and archives it right after (`CinemaScrapeRunner`), so a venue's first scrape is judged
 * before its row exists, and an update matching nothing dropped the state it decided. The
 * archive's write then fills the row in; were it to fail, the row holds the guard alone,
 * which decodes as the content-less row a venue that has only failed already has.
 *
 * A failed read returns None — "could not look", which the listing intake judges as Fresh
 * (conservative: no rewire inferred) but never writes back, so the stored count survives.
 * A failed write logs and the next tick writes again.
 *
 * The guard carries a version (`guardVersion` on the row, absent = 0), every write taking it one on, and a write
 * lands only while it is still the one the decision read: two landings of one venue cannot overwrite each other's
 * count, the later one reads and decides again.
 */
class MongoScrapeGuardLedger(sharedDb: Option[MongoDatabase]) extends ScrapeGuardLedger with BestEffortVenueStore {
  private val ReadTimeout = 10.seconds
  private val GuardedWriteTimeout = 10.seconds
  protected val storeName = "ScrapeGuardLedger"

  private val Field        = "guard"
  // The writes the guard has taken, beside it on the row (not inside it: the archive's own writes of the row never touch it).
  private val VersionField = "guardVersion"

  private lazy val coll: Option[MongoCollection[Document]] =
    sharedDb.map(_.getCollection[Document](ScrapeArchiveRepository.Collection))

  def read(cinema: Cinema): Option[Versioned[ScrapeGuardState]] = coll.fold(Option(Versioned(ScrapeGuardState.Fresh, 0L))) { c =>
    bestEffort(cinema, "get")(Await.result(
      c.find(Filters.eq("_id", cinema.displayName)).projection(Projections.include(Field, VersionField)).headOption(),
      ReadTimeout)).map(row => Versioned(
        row.flatMap(_.get[BsonDocument](Field)).fold(ScrapeGuardState.Fresh)(ScrapeGuardState.decode),
        MongoGuard.versionOf(row.flatMap(_.get(VersionField)))))
  }

  def putIf(cinema: Cinema, expected: Long, state: ScrapeGuardState): VersionedWrite = coll.fold(VersionedWrite.Landed) { c =>
    versionedWrite(cinema, "put")(MongoGuard.updateIfUnchanged(c,
      MongoGuard.atVersion(new BsonString(cinema.displayName), VersionField, expected),
      Updates.combine(Updates.set(Field, ScrapeGuardState.encode(state)), MongoGuard.bumped(VersionField)),
      GuardedWriteTimeout, absent = MongoGuard.AbsentRow.Create))
  }
}
