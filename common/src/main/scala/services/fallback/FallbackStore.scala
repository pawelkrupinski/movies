package services.fallback

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

import com.mongodb.client.model.UpdateOptions
import org.mongodb.scala.bson.{BsonArray, BsonBoolean, BsonDateTime, BsonInt32, BsonNull, BsonString, BsonValue}
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture, documentToUntypedDocument}
import play.api.Logging
import scala.util.control.NonFatal

/**
 * Persistence for per-cinema Filmweb-fallback state. Pure storage — the
 * transition rules (when to enter, when to re-probe, when to recover) live above
 * the trait in `SourceFallbackScraper`, so the fake is a boring `HashMap` and
 * the real impl differs only at the Mongo boundary (CLAUDE.md "share business
 * logic" / "fake is boring").
 */
trait FallbackStore {
  def get(cinema: String): Option[FallbackState]
  def findAll(): Seq[FallbackState]
  def put(state: FallbackState): Unit
  def close(): Unit = ()
}

/** The states as [[MongoFallbackStore]] would hold them: each written as its document to BSON and read back. */
open class InMemoryFallbackStore extends FallbackStore {
  private val map = new ConcurrentHashMap[String, FallbackState]()
  def get(cinema: String): Option[FallbackState] = Option(map.get(cinema))
  def findAll(): Seq[FallbackState] = map.values().asScala.toSeq
  def put(state: FallbackState): Unit = {
    val stored = MongoFallbackStore.fromDocument(tools.BsonRoundTrip(Document("_id" -> state.cinema) ++ MongoFallbackStore.toDocument(state)))
      .getOrElse(throw new IllegalStateException(s"fallback state of ${state.cinema} does not read back as stored"))
    map.put(stored.cinema, stored); ()
  }
}

/**
 * Mongo-backed store with an in-process mirror (mirrors `MongoFreshnessStore`):
 * the worker is the sole writer, so reads come from the mirror — no Mongo
 * round-trip per scrape tick — while the web process constructs its own instance
 * and hydrates the mirror once at boot to render the status page. History rides
 * along as a string-encoded array (`epochMillis\tevent\treason`), reusing the
 * proven string-list idiom rather than nested-document parsing.
 */
class MongoFallbackStore(
  db: Option[MongoDatabase],
  stopwatch: tools.Stopwatch,
  collectionName: String = MongoFallbackStore.CollectionName
) extends FallbackStore with Logging {
  private val WriteTimeout = 10.seconds
  private val ReadTimeout = 10.seconds
  import MongoFallbackStore.*

  private val mirror = new ConcurrentHashMap[String, FallbackState]()
  private val coll: Option[MongoCollection[Document]] = db.map(_.getCollection(collectionName))

  // Whether the mirror holds what Mongo does. A hydrate that FAILED left it empty, and an empty
  // mirror read as "no cinema is on fallback": the scraper then rebuilt each state from nothing
  // and `put` wrote it over the stored one — its failure streak, its history and whether it had
  // already paged, gone. Until a hydrate lands, a read throws — and hydrates again first once
  // `HydrateRetry` has passed since the last attempt: retried on EVERY read, each a 10 s blocking
  // read under one lock, a boot asking once per cinema stalled for cinemas × 10 s and every web
  // /metrics scrape waited 10 s for its 500. Paced on a MONOTONIC clock, not the wiring's: the
  // harnesses pin theirs, and a pinned clock would never let the retry come due.
  // One reader hydrates at a time, the rest wait for the hydrate under way: no lock is held across the read.
  private val hydration = new tools.concurrent.ExpiringSnapshot[Unit]
  private val hydrated = new java.util.concurrent.atomic.AtomicBoolean(coll.isEmpty)
  private val nextHydrateAt = new java.util.concurrent.atomic.AtomicLong(0L)
  private val attempts = new java.util.concurrent.atomic.AtomicInteger(0)
  coll.foreach(c => { val _ = attemptHydrate(c) })

  /** How many hydrates were attempted — for the specs. */
  def hydrateAttempts: Int = attempts.get

  private def attemptHydrate(c: MongoCollection[Document]): Option[Unit] = {
    attempts.incrementAndGet()
    val landed = hydrate(c)
    hydrated.set(landed)
    nextHydrateAt.set(stopwatch.nanoTime() + HydrateRetry.toNanos)
    Option.when(landed)(())
  }

  private def ensureHydrated(): Unit =
    if !hydrated.get then coll.foreach { c =>
      val _ = hydration.get(landed => landed.isEmpty && stopwatch.nanoTime() - nextHydrateAt.get >= 0)(attemptHydrate(c)) // the hydrated flag below says whether it landed
      if !hydrated.get then throw new IllegalStateException(s"$collectionName could not be read — fallback state unknown")
    }

  def get(cinema: String): Option[FallbackState] = { ensureHydrated(); Option(mirror.get(cinema)) }
  def findAll(): Seq[FallbackState] = { ensureHydrated(); mirror.values().asScala.toSeq }

  /** Writes are SYNCHRONOUS (unlike the hot-path freshness store): a cinema
   *  enters/leaves fallback at most a few times a day, so the round-trip cost is
   *  irrelevant, and a deterministic write keeps the state machine + status page
   *  honest. Try-guarded so a Mongo hiccup can never break the scrape tick, and logged at
   *  WARN: the mirror keeps the state, so this pod and Mongo disagree until a restart. */
  def put(state: FallbackState): Unit = {
    mirror.put(state.cinema, state)
    coll.foreach { c =>
      Try {
        Await.result(
          c.updateOne(Filters.eq("_id", state.cinema), tools.MongoUpdates.setEach(toDocument(state)), new UpdateOptions().upsert(true)).toFuture(),
          WriteTimeout
        )
      }.map(_ => ()).recover { case NonFatal(exception) => logger.error(s"Filmweb-fallback write failed for ${state.cinema}: ${exception.getMessage}") }
    }
  }

  /** Load every stored state into the mirror (a state already there — written since — is kept);
   *  whether the read landed. */
  private def hydrate(c: MongoCollection[Document]): Boolean =
    tools.MongoRead(ReadTimeout)(c.find().batchSize(tools.MongoReplies.Default).toFuture()) match {
      case tools.ReadOutcome.Answered(documents) =>
        val states = documents.flatMap(fromDocument)
        states.foreach(s => mirror.putIfAbsent(s.cinema, s))
        if states.nonEmpty then logger.info(s"Hydrated ${states.size} Filmweb-fallback state(s) from Mongo.")
        true
      case other =>
        logger.warn(s"Filmweb-fallback hydrate ${other.explain} — reads hydrate again until it lands")
        false
    }
}

object MongoFallbackStore {
  val CollectionName = "filmwebFallback"

  /** How long after a failed hydrate the next read tries again; reads meanwhile throw at once. */
  val HydrateRetry: FiniteDuration = 1.minute

  private val Sep = "\t"

  private def eventToString(e: FallbackEvent): String =
    s"${e.at.toEpochMilli}$Sep${e.event}$Sep${e.reason}"

  private def eventFromString(s: String): Option[FallbackEvent] =
    s.split(Sep, 3) match {
      case Array(ms, event, reason) => ms.toLongOption.map(m => FallbackEvent(Instant.ofEpochMilli(m), event, reason))
      case _                        => None
    }

  /** A state's stored fields (`_id` aside): a missing value is stored as null, which the read takes as absent. */
  private[fallback] def toDocument(s: FallbackState): Document = {
    def dateOr(i: Option[Instant]): BsonValue = i.fold[BsonValue](BsonNull())(at => BsonDateTime(at.toEpochMilli))
    def textOr(t: Option[String]): BsonValue  = t.fold[BsonValue](BsonNull())(BsonString(_))
    Document(
      "active"                  -> BsonBoolean(s.active),
      "fallbackSource"          -> BsonString(s.fallbackSource),
      "fallbackRef"             -> textOr(s.fallbackRef),
      "failingSince"            -> dateOr(s.failingSince),
      "since"                   -> dateOr(s.since),
      "lastReason"              -> textOr(s.lastReason),
      "consecutiveFailures"     -> BsonInt32(s.consecutiveFailures),
      "lastPrimaryProbeAt"      -> dateOr(s.lastPrimaryProbeAt),
      "nextPrimaryProbeAt"      -> dateOr(s.nextPrimaryProbeAt),
      "updatedAt"               -> BsonDateTime(s.updatedAt.toEpochMilli),
      "history"                 -> BsonArray.fromIterable(s.history.map(e => BsonString(eventToString(e)))),
      "failedRuns"              -> BsonInt32(s.failedRuns),
      "emptyFallbackSince"      -> dateOr(s.emptyFallback.map(_.since)),
      "emptyFallbackLastSeen"   -> dateOr(s.emptyFallback.map(_.lastSeen)),
      "droppedFallbackSince"    -> dateOr(s.droppedFallback.map(_.since)),
      "droppedFallbackLastSeen" -> dateOr(s.droppedFallback.map(_.lastSeen)),
      "droppedFallbackError"    -> textOr(s.droppedFallback.map(_.error)))
  }

  private[fallback] def fromDocument(document: Document): Option[FallbackState] =
    Option(document.getString("_id")).map { id =>
      def instant(key: String): Option[Instant] = Option(document.getDate(key)).map(d => Instant.ofEpochMilli(d.getTime))
      FallbackState(
        cinema              = id,
        active              = tools.BsonField.of(document.getBoolean("active", false)).exists(identity),
        fallbackSource      = Option(document.getString("fallbackSource")).getOrElse(FallbackState.DefaultSource),
        // New generic handle, else the pre-generalisation numeric `filmwebCinemaId`.
        fallbackRef         = Option(document.getString("fallbackRef"))
                                .orElse(document.get("filmwebCinemaId").filter(_.isNumber).map(_.asNumber().intValue().toString)),
        failingSince        = instant("failingSince"),
        since               = instant("since"),
        lastReason          = Option(document.getString("lastReason")),
        consecutiveFailures = tools.BsonField.of(document.getInteger("consecutiveFailures", 0)).fold(0)(_.intValue),
        lastPrimaryProbeAt  = instant("lastPrimaryProbeAt"),
        nextPrimaryProbeAt  = instant("nextPrimaryProbeAt"),
        updatedAt           = instant("updatedAt").getOrElse(Instant.EPOCH),
        history             = tools.BsonField.of(document.getList("history", classOf[String]))
                                .fold[List[FallbackEvent]](Nil)(_.asScala.toList.flatMap(eventFromString)),
        failedRuns          = tools.BsonField.of(document.getInteger("failedRuns", 0)).fold(0)(_.intValue),
        emptyFallback       = for since <- instant("emptyFallbackSince"); lastSeen <- instant("emptyFallbackLastSeen")
                                yield FallbackState.EmptySpell(since, lastSeen),
        droppedFallback     = for since <- instant("droppedFallbackSince"); lastSeen <- instant("droppedFallbackLastSeen");
                                   error <- Option(document.getString("droppedFallbackError"))
                                yield FallbackState.DroppedSpell(since, lastSeen, error)
      )
    }
}
