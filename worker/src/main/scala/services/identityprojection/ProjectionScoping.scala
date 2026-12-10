package services.identityprojection

import models.{Cinema, FilmId, ListingKey, StoredMovieRecord}
import services.evidence.LatestTitleYear
import services.identity.*
import services.identity.measures.ResolverDecision
import services.titles.TitleNormalizer

/** The SCOPE stage of THE IDENTITY PROJECTION ([[IdentityProjection]]): the index of listings, stored films and clusters,
 *  kept from one projection to the next and moved where its inputs moved ([[LiveProjectionIndex]]), and what those moves
 *  reach — the scope a projection drafts ([[ProjectionScope.close]]). What moved under a projection refused and never
 *  written is carried to the next. `pagesMoved`: the venue pages whose read moved since the last call
 *  (`IndexedVenuePageFacts.takeMoved`), None when the feed no longer holds every filing since. */
final class ProjectionScoping(normalizer: TitleNormalizer, pagesMoved: () => Option[Seq[(Cinema, String)]]) {
  private var index = new LiveProjectionIndex(normalizer)
  /** What moved under projections that were refused and wrote nothing: still to project. */
  private var carried = ProjectionScope.Changes.none

  /** The index as it stands: what a written projection's change list is read off ([[LiveProjectionIndex.written]]), and
   *  the take reports read the listings and their prior takes off. */
  def live: LiveProjectionIndex = index

  /** The kept index over `counters`: what a spec holds to the index built afresh from the same corpus. */
  def keptIndex(counters: FilmIdCounters): ProjectionIndex = index.index(counters)

  /** What a venue re-published with a poster, days or names the model's decisions do not move with. */
  def republished(byVenue: Seq[(String, Seq[ProjectedListing])]): Seq[ListingKey] = index.republished(byVenue)

  /** Nothing written to build on: the next scope is read afresh. */
  def reset(): Unit = { index = new LiveProjectionIndex(normalizer); carried = ProjectionScope.Changes.none }

  /** The index moved under `venues` as the resolution decided them (`decisions`, of the listings `held`; a waiting take of
   *  no film of a cluster `unsettled` since the worker started held on the film the store shows, [[BlankHolds]]), and — when
   *  built on what the last projection wrote — the scope what moved reaches, closed over every film a moved one's
   *  draft can move. Exactly the listings the resolution decided: one that reached the intake after the model's snapshot
   *  is projected by the next tick, never left out of its film by this one. `at`: the projection's one read of the clock,
   *  which the latest year a title may name is read off. */
  def apply(venues: Seq[(Cinema, Seq[ProjectedListing])], byVenue: Seq[(String, Seq[ProjectedListing])], held: Iterable[ListingKey],
            decisions: Seq[ResolverDecision], stored: Seq[StoredMovieRecord], counters: FilmIdCounters, build: ProjectionScoping.Build,
            phases: ProjectionPhases, at: java.time.Instant,
            unsettled: ResolverDecision => Boolean = _ => false): ProjectionScoping.Scoped = {
    val updated = phases("index")(index.update(byVenue, held, decisions, stored, LatestTitleYear.at(at).value, unsettled) ++ pageChanges(venues))
    val now     = index.index(counters)
    // None when the last projection did not write all it planned, the FilmId map is not the one it left, or a stored
    // film is not numbered yet — each re-decided only by projecting the whole corpus.
    val changes = Option.when(build == ProjectionScoping.Build.OnLastWrite && now.additions.isEmpty)(carried ++ updated ++ ProjectionScope.standing(now))
    ProjectionScoping.Scoped(updated, now, changes, changes.map(c => phases("scope")(ProjectionScope.close(now, c))))
  }

  /** The index moved by the films written ([[LiveProjectionIndex.written]]), under the projection's instant `at`. */
  def written(films: Seq[ProjectedFilm], retired: Seq[models.FilmId], at: java.time.Instant): Seq[TakeChange] =
    index.written(films, retired, LatestTitleYear.at(at).value)

  /** The guard held the projection back: what moved under it is still to project. */
  def carry(updated: ProjectionScope.Changes): Unit = carried = carried ++ updated

  /** Every write of the projection was taken: nothing is carried to the next. */
  def committed(): Unit = carried = ProjectionScope.Changes.none

  /** The listings whose venue page moved since the last projection took them ([[pagesMoved]]): each one's slot is built
   *  from the page as it is read now. Taken before the draft reads a page, so a page moving after is the next one's. */
  private def pageChanges(venues: Seq[(Cinema, Seq[ProjectedListing])]): ProjectionScope.Changes =
    ProjectionScoping.pageChanges(pagesMoved(), venues)
}

object ProjectionScoping {
  /** What a scope is built on: what the last projection wrote, or (nothing to build on) the whole corpus. */
  enum Build { case OnLastWrite, WholeCorpus }
  object Build {
    def of(previous: ProjectionProgress, counters: FilmIdCounters): Build = if (previous.buildsOn(counters.size)) OnLastWrite else WholeCorpus
  }

  /** The listings of `venues` whose page `moved` (`None`: the feed no longer holds every filing since, so any page may have
   *  moved), as changes; none when the feed holds filings and none moved. */
  def pageChanges(moved: Option[Seq[(Cinema, String)]], venues: Seq[(Cinema, Seq[ProjectedListing])]): ProjectionScope.Changes = {
    val byCinema = moved.map(_.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap)
    if (byCinema.exists(_.isEmpty)) ProjectionScope.Changes.none
    else ProjectionScope.Changes(venues.iterator.flatMap { case (cinema, listings) =>
      val pages = byCinema.fold(Option[String => Boolean](_ => true))(_.get(cinema))
      pages.fold(Iterator.empty[ListingKey])(onPage => listings.iterator.map(_.listing.key).filter {
        case ListingKey.Native(_, page, _) => onPage(page)
        case _                             => false
      })
    }.toSet, Set.empty)
  }

  /** One projection's scope: what the index moved (`updated`), the index, the changes it builds on (none: the whole corpus
   *  is projected) and the scope they close over. */
  final case class Scoped(updated: ProjectionScope.Changes, index: ProjectionIndex, changes: Option[ProjectionScope.Changes],
                          moved: Option[ProjectionScope]) {
    /** How a projection that reconciles (is to project the whole corpus) goes on: with a scope to measure its drift against
     *  when the changes closed over one, else unmeasured. */
    def reconciled: IdentityProjectionMetrics.Reconciliation =
      if (moved.isDefined) IdentityProjectionMetrics.Reconciliation.Measured else IdentityProjectionMetrics.Reconciliation.Unmeasured
    /** The scope to draft: the whole corpus when it reconciles with a scope to measure, else what the changes reach (the whole corpus when none). */
    def draftScope(reconciliation: IdentityProjectionMetrics.Reconciliation): ProjectionScope =
      moved.filterNot(_ => reconciliation == IdentityProjectionMetrics.Reconciliation.Measured).getOrElse(ProjectionScope.Whole)
    /** The changes the scope was closed over (none: the whole corpus is projected): the film keys they freed and the listings they name. */
    def changed: ProjectionScope.Changes = changes.getOrElse(ProjectionScope.Changes.none)
    /** The stored films another writer moved. */
    def movedElsewhere: Set[FilmId] = changes.fold(Set.empty[FilmId])(_.films)
  }
}
