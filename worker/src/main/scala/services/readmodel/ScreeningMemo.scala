package services.readmodel

import models.{CardId, ScreeningId}

import scala.collection.mutable

/**
 * What the projector last wrote for each card's screenings rows ([[WrittenScreening]] by row id),
 * held without a string per row.
 *
 * A row's id is `<card>|<city>|<venue>` (`ReadModelProjection.VenueScreening`): the card is the
 * memo's own key, and `<city>|<venue>` is one of a few thousand venues'. Held whole, the ids were
 * 99k distinct strings — 10.8 MB of the US worker's live heap (dump 2026-09-29). So each row is
 * filed under its `<city>|<venue>` suffix, interned, and its id rebuilt when asked. An id that
 * does not start with its card (none the projector writes, but a stored legacy row could) is
 * kept whole behind [[Whole]], so every id reads back exactly as it was put.
 *
 * Not thread-safe: the projector touches it only on its own writer.
 */
private[readmodel] final class ScreeningMemo {
  import ScreeningMemo.Whole

  private val byCard   = mutable.HashMap.empty[CardId, Map[String, WrittenScreening]]
  private val suffixes = mutable.HashMap.empty[String, String]
  // How many keys hold a whole id, across every card: only while there are any must a lookup by id
  // alone look at every card, rather than just the cards its own `|`-prefixes name.
  private var wholeKeys = 0

  private def isWhole(key: String): Boolean = key.nonEmpty && key.charAt(0) == Whole
  private def wholeCount(rows: Map[String, WrittenScreening]): Int = rows.keysIterator.count(isWhole)

  private def ownsId(card: CardId, id: ScreeningId): Boolean =
    id.value.length > card.value.length + 1 && id.value.startsWith(card.value) && id.value.charAt(card.value.length) == '|'

  /** `id`'s key under `card`, its suffix interned — for a row being stored. */
  private def local(card: CardId, id: ScreeningId): String =
    if ownsId(card, id) then {
      val suffix = id.value.substring(card.value.length + 1)
      suffixes.getOrElseUpdate(suffix, suffix)
    } else s"$Whole$id"

  /** `id`'s key under `card`, for a lookup — nothing interned. */
  private def lookupKey(card: CardId, id: ScreeningId): String =
    if ownsId(card, id) then id.value.substring(card.value.length + 1) else s"$Whole$id"

  private def full(card: CardId, key: String): ScreeningId =
    ScreeningId(if isWhole(key) then key.substring(1) else s"$card|$key")

  /** The cards that may hold `id`: each of its `|`-prefixes that is a card (an id the projector
   *  writes is `<card>|<suffix>`), and — only while some key holds a whole id — every card. */
  private def cardsHolding(id: ScreeningId): Iterator[CardId] = {
    val owners = Iterator.iterate(id.value.indexOf('|'))(at => id.value.indexOf('|', at + 1)).takeWhile(_ > 0)
      .map(at => CardId(id.value.substring(0, at))).filter(card => byCard.get(card).exists(_.contains(lookupKey(card, id))))
    if wholeKeys == 0 then owners
    else {
      val whole = s"$Whole$id"
      (owners ++ byCard.iterator.collect { case (card, rows) if rows.contains(whole) => card }).distinct
    }
  }

  /** The card's rows by id, as last written — empty when it has none. */
  def of(card: CardId): Map[ScreeningId, WrittenScreening] =
    byCard.get(card).fold(Map.empty[ScreeningId, WrittenScreening])(_.map { case (key, written) => full(card, key) -> written })

  /** One row of the card, as last written — [[of]] without rebuilding every id of the card. */
  def get(card: CardId, id: ScreeningId): Option[WrittenScreening] = byCard.get(card).flatMap(_.get(lookupKey(card, id)))

  def contains(card: CardId, id: ScreeningId): Boolean = get(card, id).isDefined

  /** How many rows of the card are remembered. */
  def size(card: CardId): Int = byCard.get(card).fold(0)(_.size)

  /** Replace some of the card's rows, keeping the rest — [[update]] of `of(card) ++ rows` without
   *  rebuilding every id of the card. */
  def updateRows(card: CardId, rows: Iterable[(ScreeningId, WrittenScreening)]): Unit =
    if rows.nonEmpty then {
      val before = byCard.getOrElse(card, Map.empty)
      val added  = rows.iterator.map { case (id, written) => local(card, id) -> written }.toMap
      // Counted over the rows handed in, not the whole card twice: a venue apply touches a few rows of thousands.
      wholeKeys += added.keysIterator.count(key => isWhole(key) && !before.contains(key))
      byCard.update(card, before ++ added)
    }

  def ids(card: CardId): Seq[ScreeningId] = byCard.get(card).fold(Seq.empty[ScreeningId])(_.keys.map(full(card, _)).toSeq)

  def holdsAny(card: CardId): Boolean = byCard.get(card).exists(_.nonEmpty)

  /** Replace what the card's rows were last written as; no rows forgets the card. A row written as it was is kept as the
   *  object held, and the card's rows are moved only where a row came, went or changed: a whole-film reprojection hands
   *  every row of the card anew (~3.9k on worker-us, 321 an hour), almost all as they were, and the card's rows replaced
   *  whole lived until its next one — minutes, so promoted to the old generation each time, to die there. */
  def update(card: CardId, byId: Map[ScreeningId, WrittenScreening]): Unit =
    if byId.isEmpty then forgetCard(card)
    else byCard.get(card) match {
      case None =>
        val rows = byId.map { case (id, written) => local(card, id) -> written }
        wholeKeys += wholeCount(rows)
        byCard.update(card, rows)
      case Some(before) => replaceChanged(card, before, byId)
    }

  /** The card's rows `before` moved to `byId` where a row came, went or changed — and left as they are otherwise. */
  private def replaceChanged(card: CardId, before: Map[String, WrittenScreening], byId: Map[ScreeningId, WrittenScreening]): Unit = {
    val now     = byId.iterator.map { case (id, written) => lookupKey(card, id) -> (id, written) }.toMap
    val gone    = before.keysIterator.filterNot(now.contains).toSeq
    val changed = now.iterator.collect { case (key, (id, written)) if !before.get(key).contains(written) => local(card, id) -> written }.toSeq
    if gone.nonEmpty || changed.nonEmpty then {
      val rows = before -- gone ++ changed
      wholeKeys += wholeCount(rows) - wholeCount(before)
      byCard.update(card, rows)
    }
  }

  def forgetCard(card: CardId): Unit = byCard.remove(card).foreach(rows => wholeKeys -= wholeCount(rows))

  /** Forget one row of a known card. */
  def forget(card: CardId, id: ScreeningId): Unit = {
    val key = lookupKey(card, id)
    byCard.get(card).filter(_.contains(key)).foreach { rows =>
      if isWhole(key) then wholeKeys -= 1
      val rest = rows - key
      if rest.isEmpty then { val _ = byCard.remove(card) } else byCard.update(card, rest)
    }
  }

  /** Forget one row, whichever card holds it. */
  def forget(id: ScreeningId): Unit = cardsHolding(id).toList.foreach(forget(_, id))

  /** Does any card hold this row? */
  def holds(id: ScreeningId): Boolean = cardsHolding(id).hasNext
}

private[readmodel] object ScreeningMemo {
  /** Marks a key holding a whole id — a character no card or venue name carries. */
  private val Whole: Char = '\u0000'
}
