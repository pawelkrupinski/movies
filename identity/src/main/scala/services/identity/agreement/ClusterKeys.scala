package services.identity.agreement

import scala.collection.mutable

import models.ListingKey
import services.identity.StoredFamily
import services.identity.measures.{Resolution, ResolverDecision}
import services.identity.vocabulary.StableNames

/**
 * The agreement stage's cluster KEYS ([[StableNames]], docs/design/identity-cluster-identity.md): a counter of its own,
 * assigned by overlap as the projection's film ids are, and kept in `store` with each cluster's first listing, which a
 * restart re-attaches it by — what the staging screen and the drift check name a cluster by. A key only NAMES a cluster:
 * nothing the stage decides is found by it, and no memory goes with it (docs/design/identity-no-drift.md).
 *
 * Concurrency: [[assign]] and [[publish]] run on the applying thread alone (the stage's applies run on one thread: AgreementStage.apply), which
 * owns `live`, `firsts` and the counter. [[keyOf]] is read from any thread, unlocked: it reads one `AtomicReference` of two maps that
 * no one changes once [[publish]] swapped them in — the apply's own keys and the apply's before, which stays readable
 * beside it since the projection's last written takes are that apply's until the projection writes.
 */
final class ClusterKeys(store: AgreementKeys) {
  /** Each decision's cluster key: of the model's decisions the last apply that read anything was handed, and of what it
   *  took them as. Built whole by that apply and never changed after. */
  private val published = new java.util.concurrent.atomic.AtomicReference(ClusterKeys.Published.Empty)
  /** Each live key's model decision, as the last apply was handed it: those the model no longer hands over are the
   *  clusters gone, whose keys the clusters overlapping them take ([[StableNames]]). */
  private val live    = mutable.HashMap.empty[Long, ResolverDecision]
  /** Each live key's first listing as `store` holds it, and the next key the counter hands out. */
  private val firsts  = mutable.HashMap.empty[Long, String]
  private var nextKey = 0L

  /** `decision`'s cluster key when the last apply that read anything served it: none for a decision made after it (a hand
   *  judgement's withdrawal). */
  def servedKeyOf(decision: ResolverDecision): Option[String] = Option(published.get().keyed.get(decision))

  /** `decision`'s cluster key as the last apply left it: of a model decision it was handed, or of what it took one as.
   *  Read from any thread, allocating nothing; a decision no apply was handed is keyed by its first listing
   *  ([[StoredFamily.idOf]]), as nothing the stage keeps is. */
  def keyOf(decision: ResolverDecision): String = {
    val held = published.get()   // both generations from one read: a publish cannot land between them
    val now  = held.keyed.get(decision)
    if now != null then now
    else {
      val before = held.before.get(decision)
      if before != null then before else StoredFamily.idOf(decision.members).value
    }
  }

  /** Keys each decision of `resolution` with listings into `keys`: one the last apply was handed keeps its key; the rest
   *  take the keys of the clusters gone since by overlap — on the `first` apply, the stored key of their first listing
   *  first, every other fresh. Each key a merge absorbed goes into `merged`, beside the survivor's
   *  ([[services.identity.staging.StagingEvent.Merged]]); the keys that moved are stored. Reads the stored keys (on the
   *  first apply), decides the keying ([[ClusterKeys.keying]]), then stores and holds it. */
  def assign(resolution: Resolution, apply: AgreementStage.Apply, keys: java.util.IdentityHashMap[ResolverDecision, String],
             merged: mutable.Buffer[(String, String)]): Unit = {
    val stored = Option.when(apply == AgreementStage.Apply.First)(store.all())
    val keying = ClusterKeys.keying(resolution, published.get().keyed, keys.containsKey, live, firsts, nextKey, stored)
    keying.kept.foreach { case (decision, key) => keys.put(decision, key) }
    nextKey = keying.counter
    keying.rekeying.foreach(held(_, keys, merged))
  }

  /** `rekeying` stored, then held: stored first — a write that fails leaves this apply's keys unheld, and the next apply
   *  keys the same decisions again. */
  private def held(rekeying: ClusterKeys.Rekeying, keys: java.util.IdentityHashMap[ResolverDecision, String],
                   merged: mutable.Buffer[(String, String)]): Unit = {
    rekeying.write.foreach(write => store.replace(write.retired, write.moved, write.next))
    nextKey = rekeying.nextFresh
    rekeying.firsts.foreach { stored => firsts.clear(); firsts ++= stored }
    firsts --= rekeying.retired
    rekeying.moved.foreach(k => firsts(k.key) = k.first)
    live --= rekeying.retired
    merged ++= rekeying.merged
    rekeying.keyed.foreach { case (decision, key) =>
      live(key) = decision
      keys.put(decision, key.toString)
    }
  }

  /** `keys`, the apply's (what [[assign]] filled, and what the apply took each keyed decision as), are the keys
   *  [[keyOf]] reads from now; the last apply's stay readable beside them. `keys` must not change after. */
  def publish(keys: java.util.IdentityHashMap[ResolverDecision, String]): Unit = {
    published.updateAndGet(held => ClusterKeys.Published(keys, held.keyed)): Unit
  }
}

object ClusterKeys {
  /** The apply's keys and those of the apply before, swapped in together. */
  private final case class Published(keyed: java.util.IdentityHashMap[ResolverDecision, String],
                                     before: java.util.IdentityHashMap[ResolverDecision, String])
  private object Published {
    val Empty: Published = Published(new java.util.IdentityHashMap(), new java.util.IdentityHashMap())
  }

  /** One apply's keying, decided over what the stage holds and the store held ([[keying]]): each decision handed over
   *  again with its key (`kept`), the counter past every stored key (`counter`), and the rest keyed ([[Rekeying]]) when
   *  there is anything to key, a cluster gone, or a stored key to re-attach. */
  private[agreement] final case class Keying(kept: Seq[(ResolverDecision, String)], counter: Long, rekeying: Option[Rekeying])

  /** The decisions no key named, keyed (`keyed`); the keys `retired` and `moved`, the counter past them (`nextFresh`), the
   *  stored first listings that replace the held ones on the first apply (`firsts`), each merge's younger half beside the
   *  key absorbing it (`merged`), and the store's write when anything it holds moved. */
  private[agreement] final case class Rekeying(keyed: Seq[(ResolverDecision, Long)], retired: Set[Long], moved: Seq[StoredKey],
                                               nextFresh: Long, firsts: Option[Map[Long, String]], merged: Seq[(String, String)],
                                               write: Option[KeyWrite])

  /** What [[AgreementKeys.replace]] is asked to store. */
  private[agreement] final case class KeyWrite(retired: Set[Long], moved: Seq[StoredKey], next: Long)

  /** `resolution`'s decisions with listings keyed: each one `before` keyed keeps that key; the rest, and the `live` keys
   *  of the clusters gone (whose decisions neither `alreadyKeyed` nor the kept ones name), go to [[rekeying]]. On a
   *  `stored` read, the counter moves past every stored key — retired ones are never handed out again, nor a stored one
   *  past the counter: the keys are written before the counter, and a write that stored the keys and lost the counter left
   *  it below them. */
  private[agreement] def keying(resolution: Resolution, before: java.util.IdentityHashMap[ResolverDecision, String],
                                alreadyKeyed: ResolverDecision => Boolean, live: collection.Map[Long, ResolverDecision],
                                firsts: collection.Map[Long, String], nextKey: Long, stored: Option[AgreementKeys.Held]): Keying = {
    val counter = stored.fold(nextKey)(held => nextKey max held.next max held.keys.map(_.key + 1).maxOption.getOrElse(0L))
    val withMembers = resolution.decisions.filter(_.members.nonEmpty)
    val (kept, unkeyed) = withMembers.partition(before.containsKey)
    val keptSet = new java.util.IdentityHashMap[ResolverDecision, Unit]()
    kept.foreach(keptSet.put(_, ()))
    val gone = live.toSeq.collect { case (key, decision) if !alreadyKeyed(decision) && !keptSet.containsKey(decision) => key -> decision.members }
    Keying(kept.map(decision => decision -> before.get(decision)), counter,
      Option.when(unkeyed.nonEmpty || gone.nonEmpty || stored.exists(_.keys.nonEmpty))(rekeying(unkeyed, gone, stored, firsts, counter)))
  }

  /** The decisions no key named (`unkeyed`) keyed: re-attached by first listing to a key `stored` holds (the first
   *  apply's), else named by overlap with the clusters `gone` ([[StableNames.assign]]); the keys retired and moved, and
   *  each merge's younger half. */
  private[agreement] def rekeying(unkeyed: Seq[ResolverDecision], gone: Seq[(Long, Seq[ListingKey])], stored: Option[AgreementKeys.Held],
                                  firsts: collection.Map[Long, String], counter: Long): Rekeying = {
    val storedFirsts = stored.fold[collection.Map[Long, String]](firsts)(held => held.keys.iterator.map(k => k.key -> k.first).toMap)
    val firstOf  = unkeyed.map(decision => StoredFamily.idOf(decision.members).value)
    val attached = mutable.LongMap.empty[Int]
    stored.foreach { held =>
      val byFirst = held.keys.iterator.map(k => k.first -> k.key).toMap
      unkeyed.indices.foreach(i => byFirst.get(firstOf(i)).foreach(key => attached(key) = i))
    }
    val open     = unkeyed.indices.filterNot(attached.valuesIterator.toSet)
    val assigned = StableNames.assign(gone, open.map(unkeyed(_).members), counter)
    val keyOfIndex = Array.fill(unkeyed.size)(-1L)
    attached.foreachEntry((key, i) => keyOfIndex(i) = key)
    open.indices.foreach(j => keyOfIndex(open(j)) = assigned.names(j))
    val retired = (gone.iterator.map(_._1) ++ stored.iterator.flatMap(_.keys.map(_.key))).toSet -- keyOfIndex
    val moved   = unkeyed.indices.collect { case i if !storedFirsts.get(keyOfIndex(i)).contains(firstOf(i)) => StoredKey(keyOfIndex(i), firstOf(i)) }
    // a merge's younger half, named to the staging screen beside the cluster holding most of its listings
    val merged  = assigned.absorbed.map { case (from, j) => keyOfIndex(open(j)).toString -> from.toString }
    Rekeying(unkeyed.indices.map(i => unkeyed(i) -> keyOfIndex(i)), retired, moved, assigned.nextFresh,
      stored.map(_ => storedFirsts.toMap), merged,
      Option.when(retired.nonEmpty || moved.nonEmpty || assigned.nextFresh != counter)(KeyWrite(retired, moved, assigned.nextFresh)))
  }
}
