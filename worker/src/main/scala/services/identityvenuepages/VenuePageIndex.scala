package services.identityvenuepages

import java.util.concurrent.ConcurrentHashMap

import scala.jdk.CollectionConverters.*

import services.cinemas.common.{FilmDetail, PageReader}
import services.venuepages.{VenuePage, VenuePageKey, VenuePageStore}
import tools.LookupQuery

/**
 * The venue detail pages as the identity model reads them: `venue_pages`, the one place every page read
 * is written (`VenuePageReader`), by page — never fetched here. A page not read yet is a gap (`None`),
 * re-asked when its read is announced (`VenueDetailRead` → [[pageRead]] → [[keyOf]]).
 *
 * Answers between settles stay the ones the model was last told of: an announcement only notes the page,
 * and [[settle]] — which the model calls before each drain — re-reads the noted pages and reports every
 * one whose answer changed. The whole store is read at the first settle (the baseline, which reports
 * nothing), and again at each settle until a scan reaches every page.
 */
final class VenuePageIndex(pages: VenuePageStore, changed: String => Unit = _ => ()) {
  import VenuePageIndex._

  /** What `page` of `reader`'s group said: `None` while unread; `Some(None)` when gone; `Some(Some(detail))` otherwise. */
  def answer(reader: PageReader, page: String): Option[Option[FilmDetail]] = {
    if (state.get().scan == VenuePageIndex.Scan.Unscanned) settle()
    state.get().answers.get((reader.detailGroup, page))
  }

  /** What the index holds of the pages, for a spec to size: the answers alone, not the runner and store beside them. */
  private[identityvenuepages] def held: Held = state.get()

  /** Is `page` of `reader`'s group still unread: no [[answer]] yet, neither a detail nor gone? */
  def unanswered(reader: PageReader, page: String): Boolean = answer(reader, page).isEmpty

  /** `page` of `detailGroup` was written to venue_pages: re-read it at the next [[settle]]. */
  def pageRead(detailGroup: String, page: String): Unit = { pending.add((detailGroup, page)); () }

  /** Take in what was announced since the last settle, telling the model of every page whose answer moved. One settle
   *  at a time, on [[settling]]: a caller waits for its own, run after any under way, no monitor held across the reads. */
  def settle(): Unit = settling.run {
    next() match {
      case Settlement.Rescan => rescan()
      case Settlement.Reread => rereadPending()
      case Settlement.Nothing => ()
    }
  }

  /** What the next settle does, by what the index holds now. */
  private def next(): Settlement = settlement(state.get().complete, noted = !pending.isEmpty)

  private val settling = new tools.concurrent.SerialRunner

  /** The whole store scanned again ([[settle]] while the last scan was not complete): every answer it moved announced. */
  private def rescan(): Unit = {
    // Announcements made before the scan are covered by it; one made while it runs may be of a page
    // it already passed, so it stays noted for the next settle to read again.
    pending.clear()
    val all = Map.newBuilder[(String, String), Option[FilmDetail]]
    val reachedEnd = pages.foreach(p => all += ((p.key.detailGroup, p.key.page) -> answerOf(p)))
    val read = all.result()
    // The first scan is the baseline and reports nothing. A scan a failed read stopped short is not
    // the whole store: the pages past it stay gaps only until the next settle scans again, which
    // reports every answer it moved — a page the model found a gap is re-asked then.
    // announced once in place, as `rereadOne` does: a read at or after a change's position reads its content
    val before = state.getAndSet(Held(read, Scan.Scanned, complete = reachedEnd.isComplete))
    before.movedBy(read).foreach(key => changed(keyOf(key._1, key._2)))
  }

  /** The pages announced since read again, each un-noted as it is read ([[settle]] once a scan was complete). */
  private def rereadPending(): Unit = {
    // Each page is un-noted only as it is read: a read that throws (a Mongo timeout) leaves it and
    // every page after it noted for the next settle, instead of dropping their announcements. One
    // announced again while it is read stays noted, to be read once more.
    pending.asScala.toSeq.foreach(rereadOne)
  }

  private def rereadOne(key: (String, String)): Unit = {
    pending.remove(key)
    val now = try pages.get(VenuePageKey(key._1, key._2)).map(answerOf)
              catch { case scala.util.control.NonFatal(e) => pending.add(key); throw e }
    state.get().reconciled(key, now).foreach { next =>
      state.set(next)
      changed(keyOf(key._1, key._2))
    }
  }

  /** The answers, whether a scan of the whole store has run at all, and whether one reached every page: one immutable
   *  value, swapped whole by [[settle]]'s one writer (the [[settling]] runner) and read from any thread. */
  private val state = new java.util.concurrent.atomic.AtomicReference(Held(Map.empty, Scan.Unscanned, complete = false))
  private val pending = ConcurrentHashMap.newKeySet[(String, String)]()
}

object VenuePageIndex {
  /** What a settle does: the whole store again until a scan reached every page, then the pages announced since. */
  private enum Settlement { case Rescan, Reread, Nothing }

  private def settlement(scanComplete: Boolean, noted: Boolean): Settlement =
    if (!scanComplete) Settlement.Rescan else if (noted) Settlement.Reread else Settlement.Nothing

  /** Whether a scan of the store has been read yet: the first is the baseline. */
  private[identityvenuepages] enum Scan derives CanEqual { case Unscanned, Scanned }

  private[identityvenuepages] final case class Held(answers: Map[(String, String), Option[FilmDetail]], scan: Scan, complete: Boolean) {
    /** The keys whose answer a fresh scan `read` moved: none for the first scan, which is the baseline. */
    def movedBy(read: Map[(String, String), Option[FilmDetail]]): Set[(String, String)] =
      if (scan == Scan.Unscanned) Set.empty else (read.keySet ++ answers.keySet).filter(key => read.get(key) != answers.get(key))

    /** This index with `key`'s answer now read as `now` (None: the page is gone), or None when it already holds it. */
    def reconciled(key: (String, String), now: Option[Option[FilmDetail]]): Option[Held] =
      Option.when(now != answers.get(key))(copy(answers = now.fold(answers - key)(a => answers + (key -> a))))
  }

  /** The key a read of `page` for `detailGroup` files with the model's reads, and a `VenueDetailRead`
   *  re-asks: the same string on both sides is all the model needs. */
  def keyOf(detailGroup: String, page: String): String = LookupQuery.venueDetail(detailGroup, page).key

  private val KeyPrefix = s"${LookupQuery.DetailMethod} "
  /** Is `key` one [[keyOf]] makes — a venue page's, of all an answer feed carries? */
  def isKey(key: String): Boolean = key.startsWith(KeyPrefix)
  /** The page of `detailGroup` a [[keyOf]] key names, if it names one of that group's. */
  def pageOf(key: String, detailGroup: String): Option[String] =
    Option.when(isKey(key) && key.endsWith(s" $detailGroup") && key.length > KeyPrefix.length + detailGroup.length + 1)(
      key.substring(KeyPrefix.length, key.length - detailGroup.length - 1))

  /** The page's answer as the model reads it ([[VenuePageDetails]], [[IndexedVenuePageFacts]]): its facts, not the poster, the
   *  trailer or the language badge, which no reader of the index reads. Held so, a page whose poster alone moved is no
   *  answer that moved, and each held page costs the facts only (UK 2026-12-07: ~5 MB of the worker's heap). */
  private def answerOf(page: VenuePage): Option[FilmDetail] = page.outcome match {
    case VenuePage.Read(detail) => Some(detail.copy(posterUrl = None, trailerUrl = None, format = Nil))
    case VenuePage.Gone(_)      => None
  }
}
