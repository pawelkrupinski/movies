package services.identitymodel

import java.util.concurrent.ConcurrentHashMap

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import play.api.Logging
import services.identity.*
import services.identity.measures.Listing
import services.titles.TitleNormalizer
import services.tmdb.RetainedListingStore

/**
 * The model's kept listings ([[ListingRetention]], R1: a pure function of the inputs): every listing that left, with its
 * last-seen facts and when it left, persisted in `retainedStore`; and the departed ones the model holds as kept, recomputed
 * whole on every drain ([[retaining]]) and take-up ([[resumed]]) of [[IdentityModelService]], on the model's thread.
 */
final class ListingRetainer(retainedStore: RetainedListingStore, heldBefore: () => Seq[Listing], normalizer: TitleNormalizer,
                            retentionWindow: java.time.Duration, metrics: IdentityModelMetrics)
    extends Logging {

  /** Reports the listings billed, kept and departed now ([[IdentityModelMetrics.retention]]). */
  def report(engine: IncrementalResolver): Unit =
    metrics.retention(engine.heldCount - retained.size, retained.size, departed.size)

  /** Every listing that left, with its last-seen facts and when it left ([[ListingRetention.Departed]]): an INPUT,
   *  persisted in `retainedStore` as it moves, and read back by a take-up ([[resumed]]). */
  private val departed = new ConcurrentHashMap[models.ListingKey, ListingRetention.Departed]()
  /** The departed listings the model holds as kept now: a cache of [[ListingRetention.retainedAt]] of the inputs, never
   *  a decision of its own -- each drain recomputes it whole and moves the model by the difference. */
  private val retained = java.util.concurrent.ConcurrentHashMap.newKeySet[models.ListingKey]()
  /** Each held listing's title as [[ListingRetention]] reads it -- by the one title relation ([[TitleRelation]]) -- by the
   *  listing object it was read off (weakly: gone with the listing). A pure function of the listing, so a racing
   *  reader computing it again is harmless; the cache is concurrent, with no lock around the read. */
  private val titles = com.github.benmanes.caffeine.cache.Caffeine.newBuilder().weakKeys()
    .build[Listing, TitleRelation.Forms]()
  private def formsOf(listing: Listing): TitleRelation.Forms = titles.get(listing, TitleRelation.of(_, normalizer))

  /** `seen` and the keys `leaving` as the model is handed them under [[ListingRetention]], a pure function of the inputs
   *  (R1, no stickiness): a listing back is billed again and is no departed one; a billed listing leaving is departed,
   *  with its facts as last held and the drain's time; a departed one past the retention window is no input. Then
   *  the listings kept are recomputed WHOLE from the departed and the billed ones, whatever order they came in -- one a
   *  related arrival bills again is kept again -- and the model moves by the difference from what it held as kept. */
  def retaining(engine: IncrementalResolver, billed: Seq[Listing],
                        leaving: Iterable[models.ListingKey], now: Long): (Seq[Listing], Seq[models.ListingKey]) = {
    val seen     = ListingRetainer.Seen.of(billed)
    val back     = seen.keys.filter(departed.containsKey)
    back.foreach(departed.remove)
    val left     = departing(engine, seen, leaving, now)
    left.foreach((k, d) => departed.put(k, d))
    val aged     = ListingRetainer.aged(departed.asScala, now, retentionWindow)
    aged.foreach(departed.remove)
    val moved    = rekept(engine.listings.iterator, departed.values.asScala.toSeq, retained.asScala.toSet, seen, leaving.toSet, now)
    retained.clear(); moved.keptKeys.foreach(retained.add)
    persistDepartures(left, back, aged, now)
    (billed ++ moved.newly, moved.dropped)
  }

  /** The departures written when any moved: those `left` now, those `back` and those `aged` past the window deleted. */
  private def persistDepartures(left: Map[models.ListingKey, ListingRetention.Departed], back: Set[models.ListingKey],
                                aged: Seq[models.ListingKey], now: Long): Unit =
    ListingRetainer.departureWrite(left, back, aged).foreach((update, deleted) => persist(retainedStore.update(update, deleted, now)))

  /** The billed listings of `leaving` that depart now ([[ListingRetainer.departures]]); the stored twins of a listing
   *  billed again under another key are deleted -- those alone, so the delete never reaches the archive's expired row of an
   *  earlier departure under a key leaving now. */
  private def departing(engine: IncrementalResolver, seen: ListingRetainer.Seen,
                        leaving: Iterable[models.ListingKey], now: Long): Map[models.ListingKey, ListingRetention.Departed] = {
    val found  = ListingRetainer.departures(leaving, seen, departed.values.asScala.toSeq, retained.contains, engine.held, now)
    val stored = found.twins.filter(departed.containsKey)
    stored.foreach(departed.remove)
    deleteTwins(stored, IdentityModelMetrics.Phase.Drain)
    found.left
  }

  /** The listings kept recomputed WHOLE from the departed (`departedNow`) and the billed ones ([[ListingRetention.retainedAt]]),
   *  held as kept from now: those newly kept, and the keys the model lets go -- those `going` or kept before (`retainedNow`),
   *  kept no more and not billed. Nothing departed and nothing kept: the model's listings are not even read. */
  private def rekept(listings: => Iterator[Listing], departedNow: Seq[ListingRetention.Departed], retainedNow: Set[models.ListingKey],
                     seen: ListingRetainer.Seen, going: Set[models.ListingKey], now: Long): ListingRetainer.Rekept =
    if (departedNow.isEmpty && retainedNow.isEmpty) ListingRetainer.Rekept(Nil, going.toSeq, Set.empty)
    else {
      val present  = listings.filterNot(l => going(l.key) || retainedNow(l.key) || seen.keys(l.key)).toSeq ++ seen.listings
      val kept     = ListingRetention.retainedAt(departedNow.sortBy(d => models.ListingKey.serialised(d.listing.key)),
        present, now, normalizer, formsOf, retentionWindow)
      val keptKeys = kept.iterator.map(_.key).toSet
      ListingRetainer.Rekept(kept.filterNot(l => retainedNow(l.key)),
        (going ++ retainedNow).filterNot(k => keptKeys(k) || seen.keys(k)).toSeq, keptKeys)
    }

  /** The kept set a take-up resumes, against `present` (the listings billed now): [[ListingRetention.retainedAt]] of the
   *  departed listings the store holds -- the history's last held listings when it was never written. A departed listing
   *  persisted before departures were dated ([[ListingRetention.Unknown]]) is dated to this take-up and written back so
   *  (the store's migration: nothing it held is lost). Nothing billed read, or the store unread, resumes none and writes
   *  nothing: no read is a reason to forget an input. */
  def resumed(present: Seq[Listing], now: Long): Seq[Listing] = {
    retained.clear(); departed.clear()
    if (present.isEmpty) Nil
    else scala.util.Try(retainedStore.read()).fold(
      failed => { logger.warn(s"identity model: the departed listings could not be read -- none resumed: $failed"); Nil },
      read => resumedFrom(read, present, now))
  }

  /** [[resumed]] of what the store `read` (none: never written). */
  private def resumedFrom(read: Option[Seq[ListingRetention.Departed]], present: Seq[Listing], now: Long): Seq[Listing] = {
    val stored    = read.getOrElse(heldBefore().map(ListingRetention.Departed(_, ListingRetention.Unknown)))
    val resumed   = ListingRetainer.resumption(ListingRetainer.StoreRead.of(read), stored, present, now, retentionWindow)
    deleteTwins(resumed.twins, IdentityModelMetrics.Phase.Boot)
    resumed.live.foreach(d => departed.put(d.listing.key, d))
    if (resumed.rewrite) persist(retainedStore.replace(resumed.live, now))
    val kept = ListingRetention.retainedAt(resumed.live, present, now, normalizer, formsOf, retentionWindow)
    kept.foreach(l => retained.add(l.key))
    ListingRetainer.resumedLine(stored.size, kept.size, resumed, retentionWindow).foreach(line => logger.info(line))
    kept
  }

  /** `twins` (departed listings billed again under another key) deleted from the store, logged and counted: duplicates, so
   *  deleted, never expired. A delete that fails is logged; the next take-up or drain finds them again. */
  private def deleteTwins(twins: Set[models.ListingKey], phase: IdentityModelMetrics.Phase): Unit =
    if (twins.nonEmpty) {
      persist(retainedStore.delete(twins))
      metrics.twinsDeleted(twins.size, phase)
      logger.info(ListingRetainer.twinsLine(twins.size, phase))
    }

  /** A write of the departed listings: one that fails is logged, never the drain's failure -- the next move writes again. */
  private def persist(write: => Unit): Unit =
    try write catch { case NonFatal(e) => logger.error(s"identity model: the departed listings could not be written: $e") }
}

object ListingRetainer {
  /** The line logged for a take-up's resumption of `stored` departed listings, `kept` of them kept: none when the store held none. */
  def resumedLine(stored: Int, kept: Int, resumed: Resumption, window: java.time.Duration): Option[String] =
    Option.when(stored > 0)(s"identity model: $kept kept listing(s) resumed of ${resumed.live.size} departed, ${resumed.aged} past ${window.toDays} days")

  /** The line logged for `count` twins deleted. */
  def twinsLine(count: Int, phase: IdentityModelMetrics.Phase): String =
    s"identity model: $count departed listing(s) deleted as twins of a listing billed again under another key" +
      (if (phase == IdentityModelMetrics.Phase.Boot) " (take-up)" else "")

  /** The listings one drain saw billed, and their keys. */
  final case class Seen(listings: Seq[Listing], keys: Set[models.ListingKey])
  object Seen { def of(listings: Seq[Listing]): Seen = Seen(listings, listings.iterator.map(_.key).toSet) }

  /** The departures of a drain: the billed listings of `leaving` that `left` now, each with its facts as last held and `now`
   *  -- one a venue's page no longer names, held as kept, left before and keeps the departure it has --, and the `twins`:
   *  departed listings (those stored in `departed` and those leaving now) its own venue bills again under another key (a
   *  lent page and year, another case): back, not departed, so one that leaves as its twin arrives is never written. */
  final case class Departures(left: Map[models.ListingKey, ListingRetention.Departed], twins: Set[models.ListingKey])

  def departures(leaving: Iterable[models.ListingKey], seen: Seen,
                 departed: Seq[ListingRetention.Departed], retained: models.ListingKey => Boolean,
                 heldOf: models.ListingKey => Option[Listing], now: Long): Departures = {
    val leftAll = leaving.iterator.filterNot(k => retained(k) || seen.keys(k)).flatMap(k => heldOf(k).map(k -> _))
      .map((k, listing) => k -> ListingRetention.Departed(listing, now)).toMap
    val twins   = if (seen.listings.isEmpty || (departed.isEmpty && leftAll.isEmpty)) Set.empty[models.ListingKey]
                  else ListingRetention.returnedUnderAnotherKey((departed ++ leftAll.values).map(_.listing), seen.listings).iterator.map(_.key).toSet
    Departures(leftAll -- twins, twins)
  }

  /** The keys of the `departed` past the retention `window` at `now`: no input. */
  def aged(departed: Iterable[(models.ListingKey, ListingRetention.Departed)], now: Long, window: java.time.Duration): Seq[models.ListingKey] =
    departed.iterator.filterNot((_, d) => ListingRetention.live(d, now, window)).map(_._1).toSeq

  /** The store's write when any departure moved: the rows to put and the keys to delete. */
  def departureWrite(left: Map[models.ListingKey, ListingRetention.Departed], back: Set[models.ListingKey],
                     aged: Seq[models.ListingKey]): Option[(Seq[ListingRetention.Departed], Set[models.ListingKey])] =
    Option.when(back.nonEmpty || left.nonEmpty || aged.nonEmpty)((left.values.toSeq, back ++ aged))

  /** The kept set recomputed: the listings `newly` kept, the keys `dropped`, and every key kept now. */
  final case class Rekept(newly: Seq[Listing], dropped: Seq[models.ListingKey], keptKeys: Set[models.ListingKey])

  /** What the kept listings are set up with besides the title pipeline, clock and gauges: where every departed listing
   *  is persisted (`store`), the listings the history last saw the model hold (`heldBefore`, [[RetainedListingStore.fromHistory]]:
   *  what a take-up reads the departed listings from when the store was never written), and how long a departed listing
   *  stays an input (`window`, [[ListingRetention.live]]: the worker's typed config `settings.IdentityRetentionWindow`). The
   *  store is always handed in ([[Settings.inMemory]] for none); nothing held before and [[ListingRetention.DefaultMaxAge]] by default. */
  final case class Settings(store: RetainedListingStore,
                            heldBefore: () => Seq[Listing] = () => Nil,
                            window: java.time.Duration = ListingRetention.DefaultMaxAge)
  object Settings {
    /** The departed listings kept in memory, none held before, the default window: a fresh store each call. */
    def inMemory: Settings = Settings(RetainedListingStore.InMemory())
  }

  /** What a take-up read of the departed-listings store: its rows, or nothing (never written). */
  enum StoreRead derives CanEqual { case Written, NeverWritten }
  object StoreRead {
    def of(read: Option[?]): StoreRead = if (read.isDefined) Written else NeverWritten
  }

  /** What a take-up resumes of the departed listings `stored` (as the store holds them, `written`, else the history's last
   *  held, dated [[ListingRetention.Unknown]]) against `present` (the listings billed now) at `now`: the `live` ones --
   *  not billed, within `window`, and not billed again under another key (those are `twins`, deleted) -- how many have
   *  `aged` past the window, and whether the store is to be rewritten with the live ones (never written, any undated,
   *  any aged, billed or a twin). */
  final case class Resumption(live: Seq[ListingRetention.Departed], twins: Set[models.ListingKey], aged: Int, rewrite: Boolean)

  def resumption(store: StoreRead, stored: Seq[ListingRetention.Departed], present: Seq[Listing], now: Long,
                 window: java.time.Duration): Resumption = {
    val dated          = stored.map(d => if (d.at == ListingRetention.Unknown) d.copy(at = now) else d)
    val billed         = present.iterator.map(_.key).toSet
    val (inputs, aged) = dated.filterNot(d => billed(d.listing.key)).partition(ListingRetention.live(_, now, window))
    val twins          = ListingRetention.returnedUnderAnotherKey(inputs.map(_.listing), present).iterator.map(_.key).toSet
    val live           = inputs.filterNot(d => twins(d.listing.key))
    Resumption(live, twins, aged.size,
      rewrite = store == StoreRead.NeverWritten || stored.exists(_.at == ListingRetention.Unknown) || aged.nonEmpty || live.size + twins.size != stored.size)
  }

  /** The kept listings `settings` set up, reading titles with `normalizer`, on `clock`, reporting to `metrics`. */
  def of(settings: Settings, normalizer: TitleNormalizer, metrics: IdentityModelMetrics): ListingRetainer =
    new ListingRetainer(settings.store, settings.heldBefore, normalizer, settings.window, metrics)
}
