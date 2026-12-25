package services.config

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.util.Try

import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.model.{Filters, ReplaceOptions}
import org.mongodb.scala.{MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}
import play.api.Logging

/** The set of admin config overrides, cached in-memory so [[lookup]] is a cheap
 *  per-read call (it backs [[tools.Env]]'s override source). The cache is the
 *  single source the running process consults; [[refresh]] reloads it so a flip
 *  made on another process (web → worker) is picked up within the refresh tick.
 *
 *  Real impl: Mongo `env_overrides`. Test impl: an in-memory map with the same
 *  caching semantics — so the business logic above the trait (the service's
 *  publish/merge) is exercised identically. */
trait EnvOverrideStore {
  /** The override value for `key`, or None — read live on every Env resolution. */
  def lookup(key: String): Option[String]
  /** All current overrides (for the admin merge). */
  def all(): Map[String, String]
  /** Set/replace an override and make it visible to [[lookup]] immediately: whether it was stored. One that could
   *  not be stored is not applied here either, so no process runs a flip the others never see. */
  def set(key: String, value: String): Boolean
  /** Remove an override ("reset to default / env"), visible immediately: whether the removal was stored, as for
   *  [[set]]. */
  def clear(key: String): Boolean
  /** Reload the cache from the backing store (no-op for the in-memory impl): whether it could be read — the cache is
   *  kept as it was when not. */
  def refresh(): Boolean
}

/** In-memory override store — caching is trivial since there's one process. Each override is written as
 *  [[MongoEnvOverrideStore]] stores it to BSON and read back. */
class InMemoryEnvOverrideStore extends EnvOverrideStore {
  private val map = new java.util.concurrent.ConcurrentHashMap[String, String]()
  def lookup(key: String): Option[String] = Option(map.get(key))
  def all(): Map[String, String] = { import scala.jdk.CollectionConverters._; map.asScala.toMap }
  def set(key: String, value: String): Boolean = {
    val (k, v) = MongoEnvOverrideStore.decode(tools.BsonRoundTrip(MongoEnvOverrideStore.encode(key, value)))
      .getOrElse(throw new IllegalStateException(s"override $key does not read back as stored"))
    map.put(k, v); true
  }
  def clear(key: String): Boolean = { map.remove(key); true }
  def refresh(): Boolean = true
}

/** Mongo-backed override store. Document shape: `{ _id: key, value: String }`.
 *  Takes the shared web/worker database (None → disabled, e.g. in tests/local
 *  without Mongo, where the in-memory impl is used instead). Each write waits up to
 *  10s (a flip is operator-driven, not on a hot path); the local cache is updated
 *  synchronously on a stored set/clear so the writing process sees its own flip
 *  without waiting for the next refresh, and not at all on a failed one: the page
 *  showed a flip as applied that no other process ever read, and the next refresh
 *  quietly reverted it here too. A refresh keeps a flip made after it began (its read may predate it). `backing` is
 *  the collection the overrides live in, or none (disabled: a store of this process alone). */
class MongoEnvOverrideStore private[config] (backing: Seq[OverrideDocuments]) extends EnvOverrideStore with Logging {
  def this(sharedDb: Option[MongoDatabase]) = this(sharedDb.toSeq.map(db => new MongoOverrideDocuments(db.getCollection[Document]("env_overrides"))))

  private val documents: Option[OverrideDocuments] = backing.headOption

  import MongoEnvOverrideStore.State

  // An immutable state swapped atomically: `set` / `clear` from concurrent request threads each apply to the latest
  // state (a `cache = cache + ...` over a volatile read lost one of two racing flips), and every local flip is stamped
  // with a sequence number so a refresh that read the collection BEFORE the flip does not wipe it out.
  // Empty until the first refresh: the boot's, which EnvConfigService.start runs before it installs the store (CLAUDE.md,
  // "No IO at construction").
  private val state = new java.util.concurrent.atomic.AtomicReference(State.empty)

  def lookup(key: String): Option[String] = state.get.overrides.get(key)
  def all(): Map[String, String] = state.get.overrides

  def refresh(): Boolean = documents.forall { d =>
    val startedAt = state.get.sequence
    val read      = d.readAll()
    read.fold(
      e => logger.warn(s"EnvOverrideStore.refresh failed, the overrides kept as last read: ${e.getMessage}"),
      stored => { state.updateAndGet(_.refreshedWith(stored, startedAt)); () })
    read.isSuccess
  }

  def set(key: String, value: String): Boolean =
    stored(s"set($key)")(_.put(key, value)) && { state.updateAndGet(_.flipped(key, Some(value))); true }

  def clear(key: String): Boolean =
    stored(s"clear($key)")(_.remove(key)) && { state.updateAndGet(_.flipped(key, None)); true }

  /** Whether `write` reached the collection (trivially, with no collection to write to). */
  private def stored(what: String)(write: OverrideDocuments => Try[Unit]): Boolean =
    documents.forall { d =>
      write(d).fold(
        e => { logger.error(s"EnvOverrideStore.$what failed, not applied: ${e.getMessage}"); false },
        _ => true)
    }
}

/** The collection the overrides live in: every one read, one written, one removed (each waiting up to 10s). */
private[config] trait OverrideDocuments {
  def readAll(): Try[Map[String, String]]
  def put(key: String, value: String): Try[Unit]
  def remove(key: String): Try[Unit]
}

private[config] final class MongoOverrideDocuments(coll: MongoCollection[Document]) extends OverrideDocuments {
  private val ReadTimeout = 10.seconds
  private val WriteTimeout = 10.seconds
  import MongoEnvOverrideStore.{decode, encode}
  def readAll(): Try[Map[String, String]] =
    Try(Await.result(coll.find().batchSize(tools.MongoReplies.Default).toFuture(), ReadTimeout)).map(_.flatMap(decode).toMap)
  def put(key: String, value: String): Try[Unit] =
    Try(Await.result(coll.replaceOne(Filters.eq("_id", key), encode(key, value), ReplaceOptions().upsert(true)).toFuture(), WriteTimeout)).map(_ => ())
  def remove(key: String): Try[Unit] =
    Try(Await.result(coll.deleteOne(Filters.eq("_id", key)).toFuture(), WriteTimeout)).map(_ => ())
}

object MongoEnvOverrideStore {
  /** The cached overrides, how many local flips there have been, and the sequence number of each key's last one. A
   *  refresh that began at sequence `s` keeps every flip numbered above `s`: the collection it read may not hold it. */
  private[config] final case class State(overrides: Map[String, String], sequence: Long, flippedAt: Map[String, Long]) {
    def flipped(key: String, value: Option[String]): State =
      State(value.fold(overrides - key)(v => overrides + (key -> v)), sequence + 1, flippedAt + (key -> (sequence + 1)))
    def refreshedWith(stored: Map[String, String], startedAt: Long): State = {
      val kept = flippedAt.filter(_._2 > startedAt).keys
      State(kept.foldLeft(stored)((m, k) => overrides.get(k).fold(m - k)(v => m + (k -> v))), sequence, flippedAt)
    }
  }
  private[config] object State { val empty: State = State(Map.empty, 0L, Map.empty) }

  /** An override as stored: `{ _id: key, value }`. */
  private[config] def encode(key: String, value: String): Document = Document("_id" -> key, "value" -> value)

  /** A stored override; None for a malformed document. */
  private[config] def decode(d: Document): Option[(String, String)] =
    for { k <- str(d, "_id"); v <- str(d, "value") } yield k -> v

  private def str(d: Document, key: String): Option[String] =
    d.get(key).filter(_.isString).map(_.asString().getValue)
}
