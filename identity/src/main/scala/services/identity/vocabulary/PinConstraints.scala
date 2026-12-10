package services.identity.vocabulary

import models.{ListingKey, TmdbId}
import services.evidence.ListingConstraints.{CannotLink, MustLink}
import services.identity.vocabulary.FamilyClosure.Edge

/**
 * The pin set as the resolver reads it — HARD constraints, stronger than every derived rule
 * (docs/design/identity-resolver.md, "Phase 3: curation"): pins enter the one constraint model
 * like every other rule, their reasons named by `ListingConstraints.CannotLink.PinnedNotFilm` and
 * `MustLink.Pinned`.
 *
 * What the resolver does with it:
 *  - [[filmOf]] is a listing's film whatever its lookups answered (`Families.pinnedFilm`), and a
 *    [[deniedFilms]] film is denied it (`FamilyScope`);
 *  - [[blockKeys]] are added to the listing's family block keys, so every pin edge joins two
 *    listings of one family (the closure stays complete, `FamilyClosure.crossings`);
 *  - [[mustLinks]] go in as the strongest tier, [[cannotLinks]] beside the derived ones;
 *  - [[admits]] filters the DERIVED edges: a cannot-link inside a pinned group, or a must-link
 *    onto a film the pins deny, is dropped — the pin overrides the rule.
 *
 * A pure function of the pin SET: groups and edges come out sorted, whatever order the pins do.
 */
final case class PinConstraints(pins: Seq[Pin]) {

  /** The ids of the pins naming any of `listings`: what a family's model entry holds its pins by ([[FamilyIndex]]). */
  def idsTouching(listings: Set[ListingKey]): Set[String] = pins.filter(_.listings.exists(listings)).map(_.id).toSet

  /** Listings pinned together (by a same-film pin, or pinned to one film), each group sorted,
   *  keyed by its smallest listing. */
  private val groupOf: Map[ListingKey, ListingKey] = {
    val parent = scala.collection.mutable.HashMap.empty[Either[TmdbId, ListingKey], Either[TmdbId, ListingKey]]
    def find(x: Either[TmdbId, ListingKey]): Either[TmdbId, ListingKey] = {
      val p = parent.getOrElseUpdate(x, x)
      if (p == x) x else { val r = find(p); parent(x) = r; r }
    }
    def union(a: Either[TmdbId, ListingKey], b: Either[TmdbId, ListingKey]): Unit = { val (ra, rb) = (find(a), find(b)); if (ra != rb) parent(ra) = rb }
    pins.foreach { pin =>
      val keys = pin.listings.map(Right(_))
      keys.foreach(find)
      pin.claim match {
        case PinClaim.IsFilm(id)   => keys.foreach(union(_, Left(id)))
        case PinClaim.SameFilm     => keys.headOption.foreach(first => keys.drop(1).foreach(union(_, first)))
        case PinClaim.NeverFilm(_) => ()
      }
    }
    val listings = parent.keys.collect { case Right(k) => k }.toSeq
    listings.groupBy(k => find(Right(k))).values.flatMap { members =>
      val head = members.min
      members.map(_ -> head)
    }.toMap
  }

  private val groups: Map[ListingKey, Seq[ListingKey]] =
    groupOf.toSeq.groupMap(_._2)(_._1).view.mapValues(_.sorted).toMap

  private def members(k: ListingKey): Seq[ListingKey] = groupOf.get(k).fold(Seq(k))(groups)

  private val pinnedFilms: Map[ListingKey, Set[TmdbId]] =
    pins.flatMap(p => p.claim match {
      case PinClaim.IsFilm(id) => p.listings.map(groupOf(_) -> id)
      case _                   => Nil
    }).groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap

  private val deniedByGroup: Map[ListingKey, Set[TmdbId]] =
    pins.flatMap(p => p.claim match {
      case PinClaim.NeverFilm(id) => p.listings.map(k => groupOf.getOrElse(k, k) -> id)
      case _                      => Nil
    }).groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap

  /** The film the pins say `k` is — when they name exactly one. */
  def filmOf(k: ListingKey): Option[TmdbId] =
    groupOf.get(k).flatMap(pinnedFilms.get).flatMap(_.toSeq match { case Seq(only) => Some(only); case _ => None })

  /** The films the pins say `k` never is (its whole group's). */
  def deniedFilms(k: ListingKey): Set[TmdbId] = deniedByGroup.getOrElse(groupOf.getOrElse(k, k), Set.empty)

  /** Extra family block keys: the group's own key, and the pinned and denied films' TMDB keys
   *  (the same `id:` form [[Families]] gives a resolved listing). */
  def blockKeys(k: ListingKey): Set[String] =
    groupOf.get(k).map(head => s"pin:$head").toSet ++ (filmOf(k).toSet ++ deniedFilms(k)).map(id => s"id:$id")

  /** Every pinned group as a star from its smallest listing. */
  lazy val mustLinks: Seq[Edge[ListingKey]] =
    groups.toSeq.sortBy(_._1).flatMap { case (head, ms) =>
      ms.filterNot(_ == head).map(Edge(head, _, must = true, reason = MustLink.Pinned.toString))
    }

  /** Each listing a pin denies film X, cannot-linked from every one of `keys` whose film
   *  (`filmOf`, the resolver's per-listing answer, pins applied) is X. */
  def cannotLinks(keys: Seq[ListingKey], filmOf: ListingKey => Option[TmdbId]): Seq[Edge[ListingKey]] = {
    val sorted = keys.distinct.sorted
    for {
      k    <- sorted if deniedFilms(k).nonEmpty
      j    <- sorted if j != k && filmOf(j).exists(deniedFilms(k))
    } yield Edge(k, j, must = false, reason = CannotLink.PinnedNotFilm.toString)
  }

  /** Whether a DERIVED edge survives the pins. */
  def admits(edge: Edge[ListingKey]): Boolean =
    if (!edge.must) !(groupOf.contains(edge.a) && groupOf.get(edge.a) == groupOf.get(edge.b))
    else {
      val (fa, fb) = (filmOf(edge.a), filmOf(edge.b))
      !(fa.isDefined && fb.isDefined && fa != fb) &&
        !fa.exists(deniedFilms(edge.b)) && !fb.exists(deniedFilms(edge.a))
    }

  /** Pins that contradict each other, in words: a group pinned to two films, or to a film one of
   *  its listings is pinned never to be. Empty for a consistent set. */
  lazy val conflicts: Seq[String] =
    groups.keys.toSeq.sorted.flatMap { head =>
      val films  = pinnedFilms.getOrElse(head, Set.empty)
      val denied = deniedFilms(head)
      Option.when(films.sizeIs > 1)(s"${members(head).mkString(", ")} pinned to films ${films.toSeq.sorted.mkString(" and ")}") ++
        Option.when((films & denied).nonEmpty)(
          s"${members(head).mkString(", ")} pinned both to and never to film ${(films & denied).toSeq.sorted.mkString(", ")}")
    }
}

object PinConstraints {
  /** No pins: every take the rules make stands. */
  val None: PinConstraints = PinConstraints(Nil)
}
