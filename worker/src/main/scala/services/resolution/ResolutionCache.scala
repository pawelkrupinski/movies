package services.resolution

import java.util.concurrent.TimeUnit

import scala.concurrent.duration.FiniteDuration

import com.github.benmanes.caffeine.cache.{Cache, Expiry}

/**
 * Caches the result of an expensive identity resolution — `hintKey` → a TMDB
 * id, an IMDb id, or a Filmweb/RT/Metacritic url — so that two cinema rows (or
 * two scrape cycles) reporting the SAME hints resolve once and reuse the
 * answer, instead of hitting the upstream live each time.
 *
 * The key is a deterministic, order-independent string built by
 * [[ResolutionKeys]] from exactly the hints a source's resolver consumes. Two
 * rows whose hints differ (a different director, year, or title) get different
 * keys and resolve independently — the dedup is PER hint-combination, which is
 * why staging no longer merges hints before resolving (the merge happens later,
 * at fold/settle).
 *
 * Whether an EMPTY resolution is cached too is the caller's choice, made at the
 * composition root via [[UnresolvedPolicy]] — see there for which sources take
 * which and why.
 */
trait ResolutionCache {
  /** The cached value for `hintKey`, or run `resolve` and cache+return its
   *  result. Concurrent calls with the same key collapse to a single `resolve`.
   *  Whether a None result is remembered depends on the cache's
   *  [[UnresolvedPolicy]]. */
  def getOrResolve(hintKey: String)(resolve: => Option[String]): Option[String]

  /** Forget every memoised resolution for the film titled `cleanTitle`, so the
   *  next `getOrResolve` genuinely re-resolves.
   *
   *  Lives on the CACHE, not the store: the write-through implementation fronts
   *  the store with its own Caffeine layer, so clearing only the durable side
   *  would leave the stale value in memory and change nothing. */
  def forget(cleanTitle: String): Unit = ()

  /** Forget EVERY memoised resolution for this source. The operator's
   *  corpus-wide refresh button calls this first, so the walk genuinely
   *  re-derives instead of replaying the answers it is meant to re-check. */
  def forgetAll(): Unit = ()
}

object ResolutionCache {
  /** A cache that never stores — every call resolves live. The default for
   *  tests/scripts that don't wire a real cache, so behaviour is identical to
   *  the pre-cache code path. */
  val passthrough: ResolutionCache = new ResolutionCache {
    def getOrResolve(hintKey: String)(resolve: => Option[String]): Option[String] = resolve
  }
}

/**
 * What a [[ResolutionCache]] does with a probe chain that came back EMPTY.
 * Chosen per source at the composition root, because the two answers are right
 * for genuinely different reasons.
 */
sealed trait UnresolvedPolicy

object UnresolvedPolicy {
  /** Run the chain again next cycle. Right where an empty answer is expected to
   *  turn into a real one without anything about the film changing: TMDB indexes
   *  the film a few hours after we first look for it, and the since-deleted
   *  `UnresolvedTmdbReaper` existed to catch exactly that. Remembering those misses would put a day
   *  between a film appearing upstream and us seeing it. */
  case object Retry extends UnresolvedPolicy

  /** Remember the miss for the store's TTL, so the chain runs once a day rather
   *  than once per refresh.
   *
   *  Right for the rating-link probes (Metacritic, Rotten Tomatoes, Filmweb),
   *  where all three of these hold: the chain is long (up to ~20 sequential GETs
   *  for MC/RT, ~55 for Filmweb), an empty answer is the COMMON answer (97% of
   *  Metacritic resolutions in production), and "this site has no page for this
   *  film" is stable — a day-late rating badge costs nothing.
   *
   *  Untouched by this: an operator's refresh, which goes through
   *  `forget`/`forgetAll` and drops remembered misses along with the hits, so
   *  the escape hatch still genuinely re-probes. */
  case object Remember extends UnresolvedPolicy
}

/**
 * In-memory (Caffeine, 24h `expireAfterWrite`) write-through to a
 * [[ResolutionStore]]. The Caffeine layer absorbs the hot path; the store gives
 * persistence across restarts and the cross-process source of truth.
 *
 * `getOrResolve` leans on Caffeine's `get(key, loader)`: it runs the loader at
 * most once per key even under concurrent misses (collapsing the thundering
 * herd). The loader checks the durable store first (warming a cold Caffeine
 * after a restart), then resolves live and writes through.
 *
 * `unresolved` decides what happens when the chain comes back empty — see
 * [[UnresolvedPolicy]]. Under `Remember`, the miss is stored as an EMPTY value,
 * which both layers hold like any other entry (so it expires on the same TTL and
 * `forget`/`forgetAll` drop it) and which `getOrResolve` maps back to None on
 * the way out. A resolver that hands back `Some("")` is treated as unresolved:
 * an empty id or url is never a usable answer, and letting one through would be
 * indistinguishable from the marker.
 *
 * Every call reports a [[ResolutionOutcome]] to `recorder`, which is how the
 * `kinowo_worker_resolution_total` panel shows what the cache is actually worth
 * per source — chains avoided vs chains run, and how many of the latter came
 * back empty. A remembered miss served from either layer counts as a `hit_*`:
 * what the counter measures is whether a probe chain ran, and it did not.
 */
class WriteThroughResolutionCache(
  store: ResolutionStore,
  recorder: ResolutionOutcomeRecorder = ResolutionOutcomeRecorder.noop,
  unresolved: UnresolvedPolicy = UnresolvedPolicy.Retry,
  maxEntries: Long = WriteThroughResolutionCache.MaxEntries) extends ResolutionCache {

  // Each entry expires when its store row does: a value read back from the store has only what is left of the
  // row's TTL, not a fresh one from the moment this layer loaded it.
  private val cache: Cache[String, ResolutionStore.Stored] =
    tools.BoundedCache.ofSize(maxEntries).expireAfter(new Expiry[String, ResolutionStore.Stored] {
      def expireAfterCreate(key: String, held: ResolutionStore.Stored, currentTime: Long): Long = held.expiresIn.toNanos
      def expireAfterUpdate(key: String, held: ResolutionStore.Stored, currentTime: Long, currentDuration: Long): Long = held.expiresIn.toNanos
      def expireAfterRead(key: String, held: ResolutionStore.Stored, currentTime: Long, currentDuration: Long): Long = currentDuration
    }).build()

  /** How long the in-memory layer still holds `hintKey` — for the spec. */
  private[resolution] def expiresIn(hintKey: String): Option[FiniteDuration] = {
    import scala.jdk.OptionConverters.*
    cache.policy().expireVariably().toScala.flatMap(_.getExpiresAfter(hintKey, TimeUnit.NANOSECONDS).toScala)
      .map(nanos => FiniteDuration(nanos, TimeUnit.NANOSECONDS))
  }

  /** How many hint keys the in-memory layer holds — for the spec. */
  private[resolution] def held: Long = { cache.cleanUp(); cache.estimatedSize() }

  /** The loader runs only on a Caffeine miss, so "loader never ran" IS the
   *  in-memory hit — including for a caller whose concurrent duplicate lost the
   *  race and blocked on the winner's load. Counting that as `hit_memory` is
   *  right for what the counter measures: it did not run a probe chain. */
  override def getOrResolve(hintKey: String)(resolve: => Option[String]): Option[String] = {
    var loaderRan = false
    val held = Option(cache.get(hintKey, _ => {
      loaderRan = true
      loadOrResolve(hintKey, resolve).orNull
    }))
    if !loaderRan then recorder.record(ResolutionOutcome.HitMemory)
    held.map(_.value).filter(_.nonEmpty)
  }

  /** Both layers, in that order: Caffeine first so a concurrent read can't
   *  re-warm it from the row we are about to delete. */
  override def forget(cleanTitle: String): Unit = {
    import scala.jdk.CollectionConverters.*
    cache.invalidateAll(cache.asMap().keySet().asScala.filter(ResolutionKeys.belongsTo(_, cleanTitle, store.normalizer)).toSeq.asJava)
    val _ = store.removeForFilm(cleanTitle)
  }

  override def forgetAll(): Unit = {
    cache.invalidateAll()
    val _ = store.removeAll()
  }

  private def loadOrResolve(hintKey: String, resolve: => Option[String]): Option[ResolutionStore.Stored] =
    store.stored(hintKey) match {
      case warm @ Some(_) => recorder.record(ResolutionOutcome.HitStore); warm
      case None =>
        val settled = WriteThroughResolutionCache.settle(resolve.filter(_.nonEmpty), unresolved)
        settled.entry.foreach(store.put(hintKey, _))
        recorder.record(settled.outcome)
        settled.entry.map(ResolutionStore.Stored(_, ResolutionStore.Ttl))
    }
}

object WriteThroughResolutionCache {
  /** What a chain's answer comes to: the `entry` both layers hold (None: nothing is remembered) and the `outcome` counted. */
  private[resolution] final case class Settled(entry: Option[String], outcome: String)

  /** A chain that ran: its non-empty answer is held; an empty one is held as the empty marker under `Remember` — in BOTH
   *  layers, Caffeine holding what the loader returns, which is what stops the next call in this process from re-probing —
   *  and not at all under `Retry`. */
  private[resolution] def settle(answer: Option[String], unresolved: UnresolvedPolicy): Settled = answer match {
    case Some(value) => Settled(Some(value), ResolutionOutcome.MissResolved)
    case None        => Settled(unresolved match {
      case UnresolvedPolicy.Remember => Some(Unresolved)
      case UnresolvedPolicy.Retry    => None
    }, ResolutionOutcome.MissUnresolved)
  }

  /** The stored stand-in for "this chain ran and found nothing". Empty because no real resolution can be empty, so it can
   *  never be mistaken for one. */
  private val Unresolved = ""

  /** How many hint keys the in-memory layer holds at most. It only ever held what the TTL window
   *  saw, with no count bound: a burst of distinct hints (a re-resolve of the whole corpus) was all
   *  kept for a day. A key past the bound is read back from the durable store on its next ask. */
  val MaxEntries: Long = 50000L
}
