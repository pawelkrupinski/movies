package services.resolution

import java.time.{Clock, Instant}
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.util.Try

import com.mongodb.client.model.ReplaceOptions
import org.mongodb.scala.model.{Filters, Projections}
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, ObservableFuture, documentToUntypedDocument}
import play.api.Logging
import scala.util.control.NonFatal

/**
 * The durable boundary behind a [[ResolutionCache]]: a string `hintKey` → the
 * resolved value (a TMDB id, IMDb id, or a Filmweb/RT/Metacritic url), with a
 * 24h freshness window. The cache's Caffeine layer sits in front; this is what
 * a cold (just-restarted) process reads on a Caffeine miss, and what gives the
 * resolution its persistence across restarts and across the worker fleet.
 *
 * A store holds whatever its [[ResolutionCache]] hands it. Under
 * [[UnresolvedPolicy.Remember]] that includes an EMPTY value, meaning "the chain
 * ran and found nothing" — an ordinary entry in every other respect, so it
 * expires on the same TTL and the removal methods below drop it too.
 *
 * Both implementations honour the same freshness contract (a value older than
 * [[ResolutionStore.Ttl]] reads as absent), so the cache semantics are
 * identical with or without Mongo.
 */
trait ResolutionStore {
  /** The country whose rules built the hint keys held here. A key embeds
   *  `sanitize`d title fields, so `ResolutionKeys.belongsTo` can only match keys
   *  folded the same way. Defaulted like `MovieRepository.normalizer` so test and
   *  ABSTRACT, so a store cannot inherit a process default by omission. */
  def normalizer: services.titles.TitleNormalizer

  /** The stored value for `hintKey` and how long it has left, or None if never stored or older than the TTL. */
  def stored(hintKey: String): Option[ResolutionStore.Stored]

  /** The stored value for `hintKey`, or None if never stored or older than the TTL. */
  final def get(hintKey: String): Option[String] = stored(hintKey).map(_.value)

  /** Store (or refresh the timestamp of) `hintKey` → `value`. */
  def put(hintKey: String, value: String): Unit

  /** Forget every memoised resolution for the film titled `cleanTitle`,
   *  returning how many were dropped.
   *
   *  An operator's refresh of given films calls this (`ResolutionCache.forget`, from
   *  `services.refresh.RatingRefreshSource`). Without it the refresh is far less fresh
   *  than it looks: re-deriving the rows' links replays THIS cache instead of
   *  re-probing, so a wrong answer comes straight back (prod: Nolan's "Odyseja"
   *  re-resolved to the memoised Cousteau-biopic Metacritic URL for the whole 24h TTL). */
  def removeForFilm(cleanTitle: String): Int

  /** Forget EVERY memoised resolution for this source, returning how many were
   *  dropped. Backs the operator's corpus-wide refresh button: without it the
   *  walk re-derives from the same memoised answers it is meant to re-check, so
   *  a wrong resolution survives the button entirely. Throws when it cannot clear the store. */
  def removeAll(): Int
}

object ResolutionStore {
  /** The shared 24h freshness window for every resolution store — both the
   *  read-side expiry filter and the Mongo TTL index derive from it. */
  val Ttl: FiniteDuration = 24.hours

  /** A stored value and what is left of its TTL. */
  final case class Stored(value: String, expiresIn: FiniteDuration)

  /** `value`, written `at`, as it stands `now`; None once its TTL has run out. */
  def stored(value: String, at: Instant, now: Instant): Option[Stored] = {
    val left = Ttl.toMillis - java.time.Duration.between(at, now).toMillis
    Option.when(left > 0)(Stored(value, left.millis))
  }

  /** An entry as stored: `{ _id: <hintKey>, value, at }`. */
  def encode(hintKey: String, value: String, at: Instant): Document =
    Document("_id" -> hintKey, "value" -> value, "at" -> new java.util.Date(at.toEpochMilli))
}

/** In-memory `ResolutionStore` for tests and Mongo-less local dev. Honours the
 *  same TTL expiry as the Mongo store via an injectable clock, and keeps each entry as
 *  [[MongoResolutionStore]] stores it, written to BSON and read back. */
class InMemoryResolutionStore(
  clock: Clock,
  override val normalizer: services.titles.TitleNormalizer
) extends ResolutionStore {
  private val entries = new ConcurrentHashMap[String, (String, Instant)]()

  override def stored(hintKey: String): Option[ResolutionStore.Stored] =
    Option(entries.get(hintKey)).flatMap { case (value, at) => ResolutionStore.stored(value, at, clock.instant()) }

  override def put(hintKey: String, value: String): Unit = {
    val stored = tools.BsonRoundTrip(ResolutionStore.encode(hintKey, value, clock.instant()))
    entries.put(stored.getString("_id"), (stored.getString("value"), Instant.ofEpochMilli(stored.getDate("at").getTime))); ()
  }

  override def removeForFilm(cleanTitle: String): Int = {
    import scala.jdk.CollectionConverters.*
    val doomed = entries.keySet.asScala.filter(ResolutionKeys.belongsTo(_, cleanTitle, normalizer)).toSeq
    doomed.foreach(entries.remove)
    doomed.size
  }

  override def removeAll(): Int = { val n = entries.size; entries.clear(); n }
}

/**
 * Mongo-backed `ResolutionStore`. Each source gets its OWN collection
 * (`resolve_tmdb`, `resolve_imdb`, `resolve_filmweb`, `resolve_rt`,
 * `resolve_mc`), documents `{ _id: <hintKey>, value: <String>, at: ISODate }`.
 *
 * Expiry is enforced two ways that agree: a Mongo TTL index on `at` reaps old
 * docs in the background, and `get` filters `at >= now - Ttl` so an expired doc
 * the reaper hasn't swept yet (its cadence is ~60s) still reads as absent —
 * which keeps the in-memory fake's semantics exact. Relaxed `{w:1,j:false}`
 * write concern (like the freshness store): a resolution result is a cache, so
 * a lost write just costs a re-resolution.
 *
 * A `null` db disables persistence — `get` always misses and `put` is a no-op,
 * so the in-front Caffeine layer still works, it just doesn't survive a restart.
 */
class MongoResolutionStore(
  db:             Option[MongoDatabase],
  collectionName: String,
  clock:          Clock,
  // See `ResolutionStore.normalizer` — the rules that built the hint keys this
  // collection holds. The worker passes its country's; defaults to the
  // REQUIRED here: a hint key written under one country's rules and read under
  // another's addresses a row that isn't there.
  override val normalizer: services.titles.TitleNormalizer,
  // Where a TTL index this store could not bring into line is recorded.
  ttlMismatches: tools.TtlIndexMismatches
) extends ResolutionStore with Logging {
  private val ReadTimeout5s = 5.seconds
  private val ReadTimeout10s = 10.seconds
  private val WriteTimeout10s = 10.seconds
  private val WriteTimeout30s = 30.seconds


  private val coll: Option[MongoCollection[Document]] =
    db.map(_.getCollection(collectionName).withWriteConcern(tools.MongoWriteConcerns.Bookkeeping))

  // Build the TTL index off-thread so construction never blocks worker boot on Mongo.
  coll.foreach(c => tools.OffThreadInit.start(s"$collectionName-init")(ensureTtlIndex(c)))

  override def stored(hintKey: String): Option[ResolutionStore.Stored] =
    coll.flatMap { c =>
      val now    = clock.instant()
      val cutoff = new java.util.Date(now.minusMillis(ResolutionStore.Ttl.toMillis).toEpochMilli)
      tools.WarnedRead.option(logger, s"Resolution read of $collectionName/$hintKey")(
        Await.result(c.find(Filters.and(Filters.eq("_id", hintKey), Filters.gte("at", cutoff))).headOption(), ReadTimeout5s)).flatten
        .flatMap(document => for
          value <- Option(document.getString("value"))
          at    <- Option(document.getDate("at"))
          held  <- ResolutionStore.stored(value, at.toInstant, now)
        yield held)
    }

  override def put(hintKey: String, value: String): Unit = coll.foreach { c =>
    // Best-effort, fire-and-forget: a write failure must never break the
    // caller's resolution loop — the value is already in the in-front cache.
    Try {
      c.replaceOne(
        Filters.eq("_id", hintKey),
        ResolutionStore.encode(hintKey, value, clock.instant()),
        new ReplaceOptions().upsert(true)
      ).subscribe(
        (_: org.mongodb.scala.result.UpdateResult) => (),
        (exception: Throwable) => logger.debug(s"Resolution write failed for $collectionName/$hintKey: ${exception.getMessage}")
      )
    }.recover { case NonFatal(exception) => logger.debug(s"Resolution write failed for $collectionName/$hintKey: ${exception.getMessage}") }
  }

  /** Reads the collection's ids and deletes those belonging to `cleanTitle`.
   *  A full id scan is fine here: the 24h TTL keeps each of these collections to
   *  a handful of documents, and this runs only on an operator's forced
   *  re-enrich. The segment match can't be expressed as an index-friendly Mongo
   *  filter (the title sits in a different field per source), and duplicating it
   *  as a regex would let it drift from `ResolutionKeys.belongsTo`. */
  override def removeForFilm(cleanTitle: String): Int = coll.fold(0) { c =>
    Try {
      val ids = Await.result(c.find().projection(Projections.include("_id")).batchSize(tools.MongoReplies.Default).toFuture(), ReadTimeout10s)
        .map(_.getString("_id"))
        .filter(ResolutionKeys.belongsTo(_, cleanTitle, normalizer))
      if ids.isEmpty then 0
      else {
        val _ = Await.result(c.deleteMany(Filters.in("_id", ids*)).toFuture(), WriteTimeout10s)
        logger.info(s"Resolution cache: forgot ${ids.size} $collectionName entr(ies) for '$cleanTitle'.")
        ids.size
      }
    }.recover { case NonFatal(exception) =>
      logger.error(s"Resolution forget failed for $collectionName/'$cleanTitle': ${exception.getMessage}"); 0
    }.getOrElse(0)
  }

  /** A failure PROPAGATES: answered as "0 forgotten", an operator's bulk refresh reported itself
   *  dispatched while every stored resolution stayed, to be replayed instead of re-probed. */
  override def removeAll(): Int = coll.fold(0) { c =>
    val n = Await.result(c.countDocuments().toFuture(), ReadTimeout10s).headOption.getOrElse(0L).toInt
    val _ = Await.result(c.deleteMany(Filters.empty()).toFuture(), WriteTimeout30s)
    if n > 0 then logger.info(s"Resolution cache: forgot all $n $collectionName entr(ies) for an operator bulk refresh.")
    n
  }

  /** Bring the TTL index on `at` in line with `Ttl`, creating it when absent.
   *  [[tools.MongoTtlIndex.reconcile]] reads the existing expiry back first —
   *  the same call `UptimeMonitor.ensureIndexes` makes, and its comment explains
   *  why the `collMod` this used to fire unconditionally never worked. */
  private def ensureTtlIndex(c: MongoCollection[Document]): Unit =
    tools.MongoTtlIndex.reconcile(c, "at", ResolutionStore.Ttl.toSeconds, "ResolutionStore", ttlMismatches)
}
