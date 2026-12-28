package services.identity.agreement

import scala.collection.concurrent.TrieMap
import scala.collection.mutable

import services.identity.measures.{Resolution, ResolverDecision}
import services.identity.vocabulary.Question

/**
 * The takes the agreement stage serves while a cluster's take waits ([[served]]): each as decided, but one that would take
 * a film early. R1, no temporary wrong resolves (the owner, 2026-12-04: "keep the last good take or show none, and make
 * every wait end"): a cluster whose take waits on a question -- a candidate's poster or record, a family's answer, a
 * search, opened by an answer filed since (US Alamo "Game" x12, 2026-11-09 and 11-12) -- is served its LAST SETTLED take
 * over its listings, typed Pending ([[StageWaits.outcomeOf]]), until its answers are in; with none, no film. A take
 * whose film is the settled one, or none, is served as it stands. Never a film the cluster was not served settled. A
 * listing JOINING a settled cluster is served its take too (the owner, 2026-12-05: "keep current take for everyone
 * including new one until it changes"): the take stands over the grown cluster until the agreement settles, and every
 * listing then changes once, straight to the settled take -- unless a joiner was served another film settled in another
 * cluster, or a listing left: then nothing stands, and the cluster is served no film until it settles, unless its take
 * waits on the film it was served settled (listings having left, others joined that no other cluster serves another
 * film settled). No bound: the
 * hold ends when its waits do, and every wait does (a question tried and given up on is settled, [[StageWaits.waitsOf]]);
 * past a bound R1 could serve only none, never the new film.
 * A restart holds nothing: what stood before it is not kept -- which cluster has settled since is ([[settledSinceBoot]]), so
 * the projection never writes a waiting cluster's no film over the film the site shows before it settles.
 *
 * Concurrency: [[served]] runs on the applying thread (the stage's applies run on one thread: AgreementStage.apply), the one writer. [[holdOf]]
 * is read from any thread: both maps are concurrent, each entry replaced whole.
 */
final class StandingTakes {
  /** Each cluster's last take served with nothing open -- a film or an IMDb fallback -- by cluster key. */
  private val settledTakes = TrieMap.empty[String, ResolverDecision]
  /** The clusters whose last settled take stands while their take waits, and on what. */
  private val holds = TrieMap.empty[String, StandingTakes.Hold]
  /** The clusters served a take with nothing open since this worker started, by cluster key: one not in it waiting with
   *  no film keeps the film the site shows (the projection's [[services.identity.BlankHolds]]). */
  private val settledOnce = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()

  /** Whether cluster `id` has been served a take with nothing open since this worker started: its take of no film is a
   *  settled one, written over the film the site shows; until then the projection holds that write. */
  def settledSinceBoot(id: String): Boolean = settledOnce.contains(id)

  /** The previous take standing for cluster `id`, one made for `members`. */
  def holdOf(id: String, members: Seq[models.ListingKey]): Option[StandingTakes.Hold] =
    holds.get(id).filter(_.members == members)

  /** Whether `decision`, served for cluster `id`, takes the film the cluster last settled on: while it waits, the take
   *  standing for every listing in it, one that joined since included. */
  def stands(id: String, decision: ResolverDecision): Boolean = settledTakes.get(id).exists(sameFilm(_, decision))

  /** The takes served of `took`, the model's `resolution` as the apply decided it: each keyed decision whose take waits
   *  (`waitsOf` its cluster key and take: [[StageWaits.waitsOf]]) and would take a film other than the cluster's last
   *  settled one served that settled take -- keyed as its cluster in `pass` -- or, with none, no film. */
  def served(resolution: Resolution, took: Seq[ResolverDecision], pass: AgreementPass,
             waitsOf: (String, ResolverDecision) => Set[Question]): Seq[ResolverDecision] = {
    val live = mutable.Set.empty[String]
    val served = resolution.decisions.iterator.zip(took).map { case (model, take) =>
      Option(pass.keys.get(model)).filter(_ => model.members.nonEmpty).fold(take) { id =>
        live += id
        val waits = take.awaits ++ waitsOf(id, take)
        if waits.isEmpty then settled(id, take) else standing(id, take, waits, pass)
      }
    }.toVector
    settledTakes.filterInPlace((id, _) => live(id))
    holds.filterInPlace((id, _) => live(id))
    settledOnce.removeIf(id => !live(id))
    served
  }

  private def filmed(d: ResolverDecision) = d.film.isDefined || d.fallback.isDefined

  /** `take`, of cluster `id`, waits on nothing: its hold ends, and a filmed take is the cluster's settled one. */
  private def settled(id: String, take: ResolverDecision): ResolverDecision = {
    holds -= id
    settledOnce.add(id)
    if !filmed(take) then settledTakes -= id else if !settledTakes.get(id).exists(_ eq take) then settledTakes(id) = take
    take
  }

  /** `take`, of cluster `id`, waits on `waits`: served as it stands when it takes no film or the cluster's last settled
   *  film -- over listings that were all served it, some having left (DE "SPIONE UNTER UNS", Identity takes #750: no
   *  none in between the film they were served and the same film settled again); else the last settled take over the
   *  same listings stands in its place, or with none the cluster is served no film ([[undecided]]) until its answers
   *  are in. */
  private def standing(id: String, take: ResolverDecision, waits: Set[Question], pass: AgreementPass): ResolverDecision = {
    val before = standingOver(id, take.members)
    if before.fold(!filmed(take) || keepsSettledFilm(id, take))(sameFilm(_, take)) then { holds -= id; take }
    else before match {
      case None         => holds -= id; undecided(id, take, pass)
      case Some(before) =>
        holds(id) = StandingTakes.Hold(waits, take.members)
        pass.keys.put(before, id)
        before
    }
  }

  private def sameFilm(a: ResolverDecision, b: ResolverDecision) = a.film == b.film && a.fallback == b.fallback

  /** Whether `take` takes the film cluster `id` last settled on, over listings served that film settled and joiners no
   *  other cluster serves another film settled: some listings having left, others joined (prod UK 2026-12-06, "The Hunger
   *  Games: Sunrise on the Reaping": one listing left as another joined, and 584 listings went 1300968 -> none -> 1300968). */
  private def keepsSettledFilm(id: String, take: ResolverDecision): Boolean =
    settledTakes.get(id).exists(settled => sameFilm(settled, take) && !joinsAnotherFilm(id, settled, take.members))

  /** Whether a listing of `members` not in cluster `id`'s settled take `before` is served another film settled in another
   *  cluster: then no take of `id` stands for it. */
  private def joinsAnotherFilm(id: String, before: ResolverDecision, members: Seq[models.ListingKey]): Boolean = {
    val joined = members.filterNot(before.listings).toSet
    joined.nonEmpty && settledTakes.exists { case (other, theirs) =>
      other != id && !sameFilm(theirs, before) && theirs.members.exists(joined) }
  }

  /** Cluster `id`'s settled take over `members`: its own, or -- listings having joined it, none left -- the same take
   *  over them all, now its settled one, unless a joiner is another cluster's with another film settled. */
  private def standingOver(id: String, members: Seq[models.ListingKey]): Option[ResolverDecision] =
    settledTakes.get(id).flatMap { before =>
      if members.forall(before.listings) then Option.when(before.members == members)(before)
      else if !before.members.forall(members.contains) || joinsAnotherFilm(id, before, members) then None
      else {
        val grown = before.copy(members = members)(before.trace)
        settledTakes(id) = grown
        Some(grown)
      }
    }

  /** `take` with no film, keyed as its cluster: what a cluster waiting on answers is served when no settled take can stand
   *  for it -- Pending on what it waits ([[StageWaits.outcomeOf]]), never a film the full data may not take. */
  private def undecided(id: String, take: ResolverDecision, pass: AgreementPass): ResolverDecision =
    if !filmed(take) then take
    else {
      val none = take.copy(film = None, fallback = None)(take.trace)
      pass.keys.put(none, id)
      none
    }
}

private[agreement] object StandingTakes {
  /** A cluster's previous take standing while its take waits on `waits`, over its `members` (what a reader compares: a
   *  reshaped cluster under the key is no hold of this one). */
  final case class Hold(waits: Set[Question], members: Seq[models.ListingKey])
}
