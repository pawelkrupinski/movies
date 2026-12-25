package services.tasks

import java.time.Instant
import java.util.concurrent.TimeUnit

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

import com.mongodb.MongoWriteException
import com.mongodb.client.model.IndexOptions as JIndexOptions
import org.mongodb.scala.bson.{BsonArray, BsonString}
import org.mongodb.scala.model.{Filters, FindOneAndReplaceOptions, Indexes, ReturnDocument, Updates}
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture, documentToUntypedDocument}
import play.api.Logging
import scala.util.control.NonFatal

/**
 * Mongo-backed [[ChunkScrapeStore]] (write concern `{w:1, j:false}`, like the
 * task queue — recoverable bookkeeping, not a system of record). Two collections:
 *
 *  - `scrape_runs`: ONE doc per cinema (`_id = cinema displayName`) — the
 *    per-cinema mutex + active runId + expectedKeys + createdAt. `startRun`
 *    inserts (loser of the unique `_id` race = a fresh run already active → None)
 *    or, on conflict, atomically replaces a STALE run via a `createdAt < threshold`
 *    guard (supersession). TTL on `createdAt` clears a wedged run.
 *  - `scrape_chunks`: one doc per `(cinema, runId, key)` (`_id` is their join) —
 *    the stored slice, whether it read whole, and the attempt that read it. Upsert =
 *    idempotent on chunk retry, never over a later attempt's. TTL on `storedAt`.
 */
class MongoChunkScrapeStore(db: Option[MongoDatabase] = None) extends ChunkScrapeStore with Logging {
  private val IndexTimeout = 10.seconds
  private val WriteTimeout = 10.seconds
  private val ReadTimeout = 10.seconds
  import MongoChunkScrapeStore._

  private val runs: Option[MongoCollection[Document]] =
    db.map(_.getCollection("scrape_runs").withWriteConcern(tools.MongoWriteConcerns.Bookkeeping))
  private val chunks: Option[MongoCollection[Document]] =
    db.map(_.getCollection("scrape_chunks").withWriteConcern(tools.MongoWriteConcerns.Bookkeeping))

  runs.foreach(c => tools.OffThreadInit.start("scrape-runs-init")(createIndexes(c, chunks)))

  private def createIndexes(r: MongoCollection[Document], ch: Option[MongoCollection[Document]]): Unit = {
    val created = Try {
      val _ = Await.result(r.createIndex(Indexes.ascending("createdAt"),
        new JIndexOptions().expireAfter(TtlHours, TimeUnit.HOURS)).toFuture(), IndexTimeout)
      ch.foreach { c =>
        val _ = Await.result(c.createIndex(Indexes.compoundIndex(Indexes.ascending("cinema"), Indexes.ascending("runId"))).toFuture(), IndexTimeout)
        Await.result(c.createIndex(Indexes.ascending("storedAt"),
          new JIndexOptions().expireAfter(TtlHours, TimeUnit.HOURS)).toFuture(), IndexTimeout)
      }
    }
    created.failed.foreach(e => logger.error(s"scrape-run index creation failed: ${e.getMessage}"))
  }

  def startRun(cinema: String, expectedKeys: Seq[String], now: Instant, staleAfter: FiniteDuration): Option[ChunkRunId] =
    runs.flatMap { c =>
      val runId = ChunkRunId(java.util.UUID.randomUUID().toString)
      val doc = runDoc(cinema, runId, expectedKeys, now)
      // 1) Try to claim by inserting the per-cinema doc. Winning the unique-_id
      //    race = no active run existed.
      val inserted = Try { val _ = Await.result(c.insertOne(doc).toFuture(), WriteTimeout); true }.recover {
        case e: MongoWriteException if tools.MongoErrors.isDuplicateKey(e) => false
        case NonFatal(e) => logger.error(s"startRun insert for $cinema failed: ${e.getMessage}"); false
      }.getOrElse(false)
      if (inserted) Some(runId)
      else {
        // 2) A doc exists. Replace it ONLY if it's stale (abandoned) — supersede.
        val staleThreshold = new java.util.Date(now.minusMillis(staleAfter.toMillis).toEpochMilli)
        val filter = Filters.and(Filters.eq("_id", cinema), Filters.lt("createdAt", staleThreshold))
        Try {
          Await.result(c.findOneAndReplace(filter, doc,
            FindOneAndReplaceOptions().returnDocument(ReturnDocument.AFTER)).headOption(), WriteTimeout)
        }.recover { case NonFatal(e) => logger.error(s"startRun replace for $cinema failed: ${e.getMessage}"); None }
          .getOrElse(None)
          .map(_ => runId)
      }
    }

  // READS PROPAGATE a failure. Each answered "nothing" before, and each "nothing" is acted
  // on: no active run reads as superseded (the chunk is skipped) or as room for a new run;
  // no stored chunks let the reduce publish an empty/partial listing and then complete the
  // run, deleting the chunks it never read. A throw fails the task, which retries.
  def activeRun(cinema: String): Option[ChunkRun] = runs.flatMap { c =>
    Await.result(c.find(Filters.eq("_id", cinema)).headOption(), ReadTimeout).map(toRun)
  }

  // A failed write THROWS too: logged and dropped, a lost INCOMPLETE marker let the run reduce as a
  // whole listing and prune what the failed read missed. The throw fails the task, which retries.
  // [[StoredChunk.replaces]] as a filter: the upsert matches the key only while no LATER attempt holds
  // it (a doc without an attempt predates them: attempt 0), and one that does turns the upsert's insert
  // into a duplicate key — that attempt's slice stands.
  def storeChunk(cinema: String, runId: ChunkRunId, key: String, chunk: StoredChunk, now: Instant): Unit = chunks.foreach { c =>
    val id = chunkId(cinema, runId, key)
    val update = Updates.combine(Updates.setOnInsert("_id", id), tools.MongoUpdates.setEach(chunkDoc(cinema, runId, key, chunk, now)))
    try {
      val _ = Await.result(c.updateOne(Filters.and(Filters.eq("_id", id), Filters.not(Filters.gt("attempt", chunk.attempt))), update,
        new com.mongodb.client.model.UpdateOptions().upsert(true)).toFuture(), WriteTimeout)
    } catch {
      case e: MongoWriteException if tools.MongoErrors.isDuplicateKey(e) =>
        logger.info(s"storeChunk($cinema/$runId/$key) attempt ${chunk.attempt} kept out: a later attempt stored it")
    }
  }

  // Only the keys: asked on every chunk that lands, reading each stored chunk's parse (~7 KB) as well
  // made a run's completion checks quadratic in its chunks.
  def storedKeys(cinema: String, runId: ChunkRunId): Set[String] = chunks.toSeq.flatMap { c =>
    Await.result(c.find(Filters.and(Filters.eq("cinema", cinema), Filters.eq("runId", runId.value)))
      .projection(org.mongodb.scala.model.Projections.include("key"))
      .batchSize(tools.MongoReplies.Default).toFuture(), ReadTimeout)
  }.map(_.getString("key")).toSet

  def loadChunks(cinema: String, runId: ChunkRunId): Map[String, StoredChunk] =
    loadDocs(cinema, runId).map(d => d.getString("key") -> toChunk(d)).toMap

  private def loadDocs(cinema: String, runId: ChunkRunId): Seq[Document] = chunks.toSeq.flatMap { c =>
    Await.result(c.find(Filters.and(Filters.eq("cinema", cinema), Filters.eq("runId", runId.value))).batchSize(tools.MongoReplies.Default).toFuture(), ReadTimeout)
  }

  def activeRuns(): Seq[ChunkRun] = runs.toSeq.flatMap { c =>
    Await.result(c.find().batchSize(tools.MongoReplies.Default).toFuture(), ReadTimeout).map(toRun)
  }

  // A failed delete THROWS: swallowed, a run doc left behind kept the venue from being planned again until its deadline,
  // which then reduced a run with nothing stored. The run goes first, so a retry finds no run and the chunks it could
  // not drop go with their TTL.
  def completeRun(cinema: String, runId: ChunkRunId): Unit = {
    runs.foreach(c => Await.result(c.deleteOne(Filters.and(Filters.eq("_id", cinema), Filters.eq("runId", runId.value))).toFuture(), WriteTimeout))
    chunks.foreach(c => Await.result(c.deleteMany(Filters.and(Filters.eq("cinema", cinema), Filters.eq("runId", runId.value))).toFuture(), WriteTimeout))
    ()
  }
}

object MongoChunkScrapeStore {
  private val TtlHours = 1L
  private def chunkId(cinema: String, runId: ChunkRunId, key: String): String = s"$cinema|$runId|$key"

  private[tasks] def runDoc(cinema: String, runId: ChunkRunId, expectedKeys: Seq[String], now: Instant): Document =
    Document("_id" -> cinema, "runId" -> runId.value,
      "expectedKeys" -> BsonArray.fromIterable(expectedKeys.map(BsonString(_))),
      "createdAt" -> new java.util.Date(now.toEpochMilli))

  private[tasks] def toRun(d: Document): ChunkRun = ChunkRun(
    cinema       = d.getString("_id"),
    runId        = ChunkRunId(d.getString("runId")),
    expectedKeys = d.get("expectedKeys").filter(_.isArray)
      .map(_.asArray().getValues.asScala.iterator.map(_.asString().getValue).toVector).getOrElse(Vector.empty),
    createdAt    = Instant.ofEpochMilli(d.getDate("createdAt").getTime))

  /** A chunk's stored fields, `_id` aside. */
  private[tasks] def chunkDoc(cinema: String, runId: ChunkRunId, key: String, chunk: StoredChunk, now: Instant): Document =
    Document("cinema" -> cinema, "runId" -> runId.value, "key" -> key, "value" -> chunk.valueJson, "complete" -> chunk.complete,
      "attempt" -> chunk.attempt, "storedAt" -> new java.util.Date(now.toEpochMilli))

  private[tasks] def toChunk(d: Document): StoredChunk = StoredChunk(
    valueJson = d.getString("value"),
    complete  = d.get("complete").filter(_.isBoolean).forall(_.asBoolean().getValue),
    attempt   = d.get("attempt").filter(_.isInt32).fold(0)(_.asInt32().getValue))
}
