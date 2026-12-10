package services.identity

import models.ListingKey
import services.identity.measures.Listing
import services.titles.TitleForms

import scala.collection.mutable

/** The listings a model is fed as kept for their facts alone ([[ListingRetention]]): a cache of [[ListingRetention.retained]]
 *  of the listings that left and the listings billed, recomputed whole at every arrival and leave, as the worker's drain has
 *  it (R1, no stickiness). For the histories that replay arrivals and leaves over a model of their own. */
final class KeptListings(normalizer: TitleForms) {
  private val kept = mutable.Set.empty[ListingKey]
  /** Every listing that left, with its facts as last billed: the input the kept listings are read from. */
  private val departed = mutable.Map.empty[ListingKey, Listing]

  /** Whether `key` is held for its facts alone. */
  def apply(key: ListingKey): Boolean = kept(key)

  /** `keys` are billed again: their current data replaces what was kept. */
  def back(keys: Iterable[ListingKey]): Unit = { departed --= keys; forget(keys) }

  def left(listings: Iterable[Listing]): Unit = departed ++= listings.map(l => l.key -> l)

  def forget(keys: Iterable[ListingKey]): Unit = kept --= keys

  /** The kept listings read afresh beside `present`: those newly kept, and the keys the model lets go -- `gone`, and one kept
   *  that no present listing relates to any more. */
  def recomputed(present: Seq[Listing], gone: Seq[ListingKey]): KeptListings.Moved = {
    val now     = ListingRetention.retained(departed.values.toSeq.sortBy(l => ListingKey.serialised(l.key)), present, normalizer)
    val keys    = now.iterator.map(_.key).toSet
    val newly   = now.filterNot(l => kept(l.key))
    val dropped = (gone.iterator ++ kept.iterator).filterNot(keys).toSeq.distinct
    kept.clear(); kept ++= keys
    KeptListings.Moved(newly, dropped)
  }
}

object KeptListings {
  final case class Moved(newly: Seq[Listing], dropped: Seq[ListingKey])
}
