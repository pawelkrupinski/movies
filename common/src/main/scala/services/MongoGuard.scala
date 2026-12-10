package services

import scala.concurrent.Await
import scala.concurrent.duration.FiniteDuration

import com.mongodb.client.model.{ReplaceOptions, UpdateOptions}
import org.bson.conversions.Bson
import org.bson.{BsonDocument, BsonValue}
import org.mongodb.scala.model.{Filters, Updates}
import org.mongodb.scala.{MongoCollection, SingleObservableFuture}
import tools.{MongoErrors, MongoExpressions, MongoWriteErrors}

/**
 * The Mongo half of a [[tools.GuardedWrite]]: a filter that matches a row only while the fields a
 * writer decided on still hold what it read, and an upserting update that answers whether that
 * guard still matched.
 *
 * A field absent when read must still be absent, and a row absent when read must still be absent
 * — the upsert's insert then meets the row another writer created and fails on the duplicate `_id`,
 * which is the guard working, answered as a mismatch. Sub-documents compare whole, as stored: read
 * them as raw BSON (a projection of the guarded fields) and hand back what came, so the comparison
 * is the server's own.
 */
object MongoGuard {

  /** Matches `id`'s row only while each of `fields` holds the value `asRead` held (absent: still
   *  absent). `asRead` is the row as read, projected to at least `fields`; `None` when there was no
   *  row — which matches only a row that has none of them (and, under an upsert, inserts). */
  def unchanged(id: BsonValue, asRead: Option[BsonDocument], fields: Seq[String]): Bson =
    Filters.and((Filters.eq("_id", id) +: fields.map { field =>
      asRead.flatMap(row => Option(row.get(field))).fold(Filters.exists(field, false))(Filters.eq(field, _))
    })*)

  /** Matches `id`'s row only while it is, whole, the document `asRead` — every field, value and
   *  order as read. For a row whose version stamp alone cannot prove it unchanged: two writers in
   *  different processes can stamp the same instant, and a guard on that stamp then takes the
   *  other writer's row for the one it read. `$literal`, so a stored string that starts with `$`
   *  is compared as the string it is. */
  def wholeUnchanged(id: BsonValue, asRead: BsonDocument): Bson =
    Filters.and(Filters.eq("_id", id), Filters.expr(MongoExpressions.op("$eq", MongoExpressions.field("$ROOT"), MongoExpressions.literal(asRead))))

  /** Matches `id`'s row only while its `field` counts `expected` writes (a document stamped before versions were kept
   *  has no such field, and counts 0): the guard of a write decided over a version read ([[tools.Versioned]]). */
  def atVersion(id: BsonValue, field: String, expected: Long): Bson =
    Filters.and(Filters.eq("_id", id), if (expected == 0L) Filters.exists(field, false) else Filters.eq(field, expected))

  /** The version a row holds in `field`: 0 for none. */
  def versionOf(field: Option[BsonValue]): Long = field.filter(_.isNumber).fold(0L)(_.asNumber.longValue)

  /** The write that takes `field`'s count one on, creating it at 1: what every write of a versioned row carries. */
  def bumped(field: String): Bson = Updates.inc(field, 1L)

  /** What a guarded write does with a row that was absent when read. */
  enum AbsentRow {
    /** Create it; a duplicate `_id` then is the guard's insert meeting a row another writer created since the read. */
    case Create
    /** A row deleted since the read stays deleted. */
    case StayDeleted
  }

  /** `update` only where `guard` matches — whether it landed. With [[AbsentRow.Create]], a row absent when read is
   *  created; a duplicate `_id` then is the guard's insert meeting a row another writer created since
   *  the read: a mismatch, not a failure. With [[AbsentRow.StayDeleted]], a row deleted since the read stays deleted.
   *  Anything else thrown propagates. */
  def updateIfUnchanged[T](collection: MongoCollection[T], guard: Bson, update: Bson, timeout: FiniteDuration,
                           absent: AbsentRow): Boolean =
    landed(MongoWriteErrors.counted(collection)(Await.result(collection.updateOne(guard, update, new UpdateOptions().upsert(absent == AbsentRow.Create)).toFuture(), timeout)))

  /** `document` in place of the row only where `guard` matches — whether it landed; `absent` as for
   *  [[updateIfUnchanged]]. */
  def replaceIfUnchanged[T](collection: MongoCollection[T], guard: Bson, document: T, timeout: FiniteDuration,
                            absent: AbsentRow): Boolean =
    landed(MongoWriteErrors.counted(collection)(Await.result(collection.replaceOne(guard, document, new ReplaceOptions().upsert(absent == AbsentRow.Create)).toFuture(), timeout)))

  private def landed(write: => com.mongodb.client.result.UpdateResult): Boolean =
    MongoErrors.unlessDuplicateKey(write).exists(result => result.getMatchedCount > 0 || Option(result.getUpsertedId).isDefined)
}
