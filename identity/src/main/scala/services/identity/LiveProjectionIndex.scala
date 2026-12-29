package services.identity

import scala.collection.mutable

import models.{FilmId, LeanRecords, ListingKey, Source, SourceData, StoredMovieRecord}
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.StoredSlots
import services.titles.TitleNormalizer

/**
 * The [[ProjectionIndex]] kept from one projection to the next and moved only where its inputs moved, so a projection
 * pays for what changed rather than for the corpus: a venue whose listing is another object than last time (the intake
 * holds a venue's listing until it is scraped again), a listing the model took up or let go, a decision that is another
 * object (the model keeps an unmoved family's), a stored film another writer changed. [[update]] returns exactly what
 * it moved, as [[ProjectionScope.Changes]] — the tick's changes, with nothing diffed whole.
 *
 * The index it keeps is the one [[ProjectionIndexing.index]] builds from the same inputs, entry for entry; the
 * rules — one listing per key, a listing's previous film, the clusters — are that builder's own, called from here
 * ([[ProjectionIndexing.oneByKey]], [[StoredFilmRef.ownerOf]], [[StoredFilmSlots.pick]],
 * [[Cluster.of]]). `ScopedProjectionEquivalenceSpec` checks the two equal after every tick.
 *
 * What it knows per listing key — the listing published under it, its previous film, its cluster, the decision naming
 * it, the stored films whose slot it is — is one entry in one map ([[ListingEntries]]). The index's per-key maps are
 * views of it, as of the last [[update]] or [[written]].
 *
 * Single-threaded: the projection's tick holds it.
 */
final class LiveProjectionIndex(normalizer: TitleNormalizer) {
  import ProjectionIndexing.oneByKey

  // Listings: each venue's listing as last read (the object, to tell it unmoved) — one listing per key at it is worked
  // out again only for a venue an update reads by key (a key's venue is its own, `ListingKey.venue`).
  private val venueListings = mutable.HashMap.empty[String, Seq[ProjectedListing]]
  // Per listing key, everything the index knows of it ([[ListingEntries]]).
  private val entries       = new ListingEntries
  private var heldMark = 0                         // the updates so far: an entry's `heldAt` is the last that held it

  // Each venue slot (a listing's own is `StoredFilmSlots.slotOf` it): the published listings at it — whose previous film a
  // slot moves — and the stored films with a slot there, by where it is and its source only: a slot's data is read off
  // the stored record as it is now, so a record read again is not kept.
  private val slots         = mutable.HashMap.empty[(String, String), LiveProjectionIndex.Slot]

  private var storedById    = Map.empty[FilmId, StoredMovieRecord]
  private var listingsOf    = Map.empty[FilmId, Set[ListingKey]]

  // Decisions, by identity: the model hands back an unmoved family's own objects.
  private val decisions     = new java.util.IdentityHashMap[ResolverDecision, ClusterId]()
  private val decisionsOf   = mutable.HashMap.empty[ClusterId, List[ResolverDecision]]
  private var clusters      = Map.empty[ClusterId, Cluster]
  // Of the listings whose decision the last update replaced with one taking another film, the decision replaced: the
  // take before, which the take-change log names beside the new one. As many as the tick's moved takes — none on a
  // quiet tick — and only its basis, confidence, last reason and its trace of the listing, never the decision itself.
  private var replaced      = Map.empty[ListingKey, TakeChange.Prior]
  private var unplacedLast  = Seq.empty[TakeChange.Unplaced]   // [[unplaced]]: of the last [[written]]
  // The listings the last update read published otherwise than the one before: what a take's cause reads ([[TakeCauses]]).
  private var reread        = (_: ListingKey) => false
  // Of the listings whose venue re-published them with other facts (a runtime, an original title, a page's), each one's
  // facts before the last such change ([[formerly]]): the newest FormerlyKept, without its screenings, names and words.
  private val former = new java.util.LinkedHashMap[ListingKey, Listing](256, 0.75f, false) {
    override def removeEldestEntry(eldest: java.util.Map.Entry[ListingKey, Listing]): Boolean = size > LiveProjectionIndex.FormerlyKept
  }

  import LiveProjectionIndex.Slot

  private def slotAt(at: (String, String)): Slot = slots.getOrElseUpdate(at, new Slot)
  private def tidySlot(at: (String, String)): Unit = slots.get(at).filter(_.holdsNothing).foreach(_ => slots.remove(at))

  /** The listing published under `key`, as the last [[update]] read it. */
  def listing(key: ListingKey): Option[Listing] = entries.listingAt(key).map(_.listing)

  /** The decision the last [[update]] replaced for `key` with one taking another film: the take before, as far as this
   *  index saw it — none after it was built afresh, or when the film moved without the decision taking another. */
  def priorTake(key: ListingKey): Option[TakeChange.Prior] = replaced.get(key)

  /** The listings still published (not [[Listing.isKept]]: one that left its venue is no listing of the site) that the last
   *  [[written]] moved off a stored film onto none: no take change, each a take the site lost all the same ([[TakeChange.Unplaced]]). */
  def unplaced: Seq[TakeChange.Unplaced] = unplacedLast

  /** The listing published under `key` before its venue last re-published it with other facts, as far as this index
   *  saw it ([[LiveProjectionIndex.FormerlyKept]] the newest) — none after it was built afresh, or when only its
   *  screenings, names or words moved. */
  def formerly(key: ListingKey): Option[Listing] = Option(former.get(key))

  /** The listings the last [[update]] read published otherwise than the update before: new to their venue, gone from it,
   *  their facts moved, or only their poster, screening days, names or words ([[Listing.movedOutsideEquality]]). Every
   *  listing, of an index built afresh. */
  def lastRepublished: ListingKey => Boolean = reread

  /** How many listings the last [[update]]'s stored films left to re-point: none for a film read again with the same slots,
   *  each picked alike — the work [[restore]]'s fast path saves, which no take shows, so a test reads it here. */
  private[identity] def reslotted: Int = lastReslotted
  private var lastReslotted = 0
  private[identity] def slotsHeld: Int = slots.size   // a slot nothing is published at and no film is at is let go
  /** Whether the last [[update]] read a listing published at venue slot `at` ([[StoredFilmSlots.slotOf]]). */
  def publishedAt(at: (String, String)): Boolean = slots.get(at).exists(_.keys.nonEmpty)

  /** The index as it stands, over `counters`: its listings, previous films and listings' clusters are views of this
   *  index, which read what the next [[update]] or [[written]] moves — a projection's, read before the two. */
  def index(counters: FilmIdCounters): ProjectionIndex = {
    val (covered, additions) =
      counters.cover(listingsOf.iterator.collect { case (id, ls) if counters.counterOf(id).isEmpty => IdSeeding.Film(id, ls) }.toSeq)
    ProjectionIndex(entries.byKey, storedById, entries.previousOf, listingsOf, covered, additions, clusters, entries.clusterOf)(normalizer)
  }

  /** The keys of `venues`' listings published equal to the one this index holds but for a field the model's equality
   *  leaves out ([[Listing.movedOutsideEquality]]): what the agreement reads afresh. Only a venue whose listing is
   *  another object is looked at; nothing is updated. */
  def republished(venues: Seq[(String, Seq[ProjectedListing])]): Seq[ListingKey] =
    venues.flatMap { case (venue, listings) =>
      venueListings.get(venue).filterNot(_ eq listings).toSeq.flatMap { was =>
        val before = oneByKey(was)
        listings.flatMap { now =>
          before.get(now.listing.key).filter(old => (old.listing ne now.listing) && old.listing == now.listing &&
            Listing.movedOutsideEquality(old.listing, now.listing)).map(_ => now.listing.key)
        }
      }
    }

  /** Move the index to what these inputs say, and say what moved. `held`: the keys of the listings the model holds;
   *  `latestYear`: the latest year a title may name, as the projection read it once; `unsettled`: whether a take with no
   *  film is of a cluster not settled since the worker started, its listings kept on the film the store shows ([[BlankHolds]]). */
  def update(venues: Seq[(String, Seq[ProjectedListing])], held: Iterable[ListingKey], resolved: Seq[ResolverDecision],
             stored: Seq[StoredMovieRecord], latestYear: Int,
             unsettled: ResolverDecision => Boolean = _ => false): ProjectionScope.Changes = {
    val keys = mutable.HashSet.empty[ListingKey]   // whose published listing (or whether it is published) moved
    val heldUnindexed = markHeld(held, keys)
    val byKeyAt = mutable.HashMap.empty[String, Map[ListingKey, ProjectedListing]]
    val outside = mutable.HashSet.empty[ListingKey]   // equal, but moved where the model's equality does not look
    readVenues(venues, keys, byKeyAt, outside)
    val republished = republish(keys, byKeyAt, heldUnindexed)
    reread = k => republished(k) || outside(k)
    val (films, freed, reslot) = restoreStored(stored)
    lastReslotted = reslot.size

    // 3. Previous films: of every listing whose publication, slot or film moved.
    val moved = repoint(republished.iterator ++ reslot.iterator, latestYear)

    // 4. Clusters: of the decisions as they are served, a waiting take of no film held on the film the store shows (3.)
    val regrouped = recluster(entries.heldOverPrevious(resolved, unsettled, storedById.get(_)), republished)
    val changed = ProjectionScope.Changes((republished ++ moved ++ regrouped ++ afterWrites).toSet, films.toSet, freed.toSet)
    afterWrites.clear()
    changed
  }

  /** 0. Held: a listing the model took up that is not published, or let go that is — published, held and indexed must
   *  agree. Each entry marks the update it was last held at, so neither side is walked against the other as a set. Adds
   *  to `keys` each such listing; returns the held keys no entry holds. */
  private def markHeld(held: Iterable[ListingKey], keys: mutable.HashSet[ListingKey]): mutable.HashSet[ListingKey] = {
    heldMark += 1
    val heldUnindexed = mutable.HashSet.empty[ListingKey]
    held.foreach { k =>
      entries.get(k) match {
        case Some(e) => e.heldAt = heldMark; if e.listing == null then { keys += k; () }
        case None    => heldUnindexed += k; keys += k; ()
      }
    }
    entries.valuesIterator.foreach(e => if e.listing != null && e.heldAt != heldMark then keys += e.key)
    heldUnindexed
  }

  private def isHeld(k: ListingKey, heldUnindexed: mutable.HashSet[ListingKey]): Boolean =
    entries.get(k).exists(_.heldAt == heldMark) || heldUnindexed(k)

  /** One listing per key at `venue`, as this update has read it so far. */
  private def at(venue: String, byKeyAt: mutable.HashMap[String, Map[ListingKey, ProjectedListing]]): Map[ListingKey, ProjectedListing] =
    byKeyAt.getOrElseUpdate(venue, oneByKey(venueListings.getOrElse(venue, Nil)))

  /** 1. Listings: a venue whose listing is another object, or gone — the keys whose listing moved added to `keys`, and
   *  those equal but moved outside the model's equality to `outside`. */
  private def readVenues(venues: Seq[(String, Seq[ProjectedListing])], keys: mutable.HashSet[ListingKey],
                         byKeyAt: mutable.HashMap[String, Map[ListingKey, ProjectedListing]], outside: mutable.HashSet[ListingKey]): Unit = {
    val live = venues.iterator.map(_._1).toSet
    venues.foreach { case (venue, listings) =>
      if !venueListings.get(venue).exists(_ eq listings) then readVenue(venue, listings, keys, byKeyAt, outside)
    }
    venueListings.keys.filterNot(live).toSeq.foreach { venue =>
      keys ++= at(venue, byKeyAt).keys
      venueListings.remove(venue): Unit
      byKeyAt.remove(venue): Unit
    }
  }

  /** [[readVenues]] of one venue whose listings are another object: the keys moved, gone or new to it added to `keys`. */
  private def readVenue(venue: String, listings: Seq[ProjectedListing], keys: mutable.HashSet[ListingKey],
                        byKeyAt: mutable.HashMap[String, Map[ListingKey, ProjectedListing]], outside: mutable.HashSet[ListingKey]): Unit = {
    val was = at(venue, byKeyAt)
    val now = oneByKey(listings)
    was.foreach { case (k, l) => if !now.get(k).exists(n => (n eq l) || n == l) then keys += k }
    now.keysIterator.foreach(k => if !was.contains(k) then keys += k)   // new to its venue
    now.foreach { case (k, n) => entries.listingAt(k).foreach(rereadUnmoved(k, _, n, outside)) }
    venueListings(venue) = listings
    byKeyAt(venue) = now
  }

  /** An unmoved listing read again is a new object of the same value: index that one, so the old read is not kept — its
   *  key added to `outside` when it moved where the model's equality does not look. */
  private def rereadUnmoved(k: ListingKey, l: ProjectedListing, n: ProjectedListing, outside: mutable.HashSet[ListingKey]): Unit =
    if (l ne n) && l == n then {
      if Listing.movedOutsideEquality(l.listing, n.listing) then outside += k
      rekey(l, n)
    }

  /** Each of `keys` published as its venue and the model now hold it, or unpublished: the keys whose published listing
   *  moved, each moved between the slots it is at. */
  private def republish(keys: mutable.HashSet[ListingKey], byKeyAt: mutable.HashMap[String, Map[ListingKey, ProjectedListing]],
                        heldUnindexed: mutable.HashSet[ListingKey]): mutable.HashSet[ListingKey] = {
    val republished = mutable.HashSet.empty[ListingKey]   // whose published listing moved
    keys.foreach { k =>
      val listing = (if venueListings.contains(k.venue) then at(k.venue, byKeyAt).get(k) else None).filter(_ => isHeld(k, heldUnindexed))
      val was = entries.listingAt(k)
      if listing != was then {
        republished += k
        for old <- was; now <- listing do keepFormer(k, old, now)
        was.foreach(unslot(k, _))
        listing.fold(entries.unpublish(k))(place(k, _))
      }
    }
    republished
  }

  /** The facts `k` was published with before, kept ([[formerly]]) when its venue re-published it with other facts or
   *  another poster. */
  private def keepFormer(k: ListingKey, old: ProjectedListing, now: ProjectedListing): Unit = {
    val before = Listing.factsAlone(old.listing)
    if before != Listing.factsAlone(now.listing) || old.listing.poster != now.listing.poster then { former.put(k, before): Unit }
  }

  /** `k` out of the slot its `old` listing was at. */
  private def unslot(k: ListingKey, old: ProjectedListing): Unit = {
    val at = StoredFilmSlots.slotOf(old.listing, normalizer)
    slots.get(at).foreach { slot => slot.keys -= k; tidySlot(at) }
  }

  /** `l` published under `k`, held as of this update, at its slot. */
  private def place(k: ListingKey, l: ProjectedListing): Unit = {
    entries.publish(l)
    entries(k).heldAt = heldMark
    val slot = slotAt(StoredFilmSlots.slotOf(l.listing, normalizer))
    slot.keys += k
  }

  /** 2. Stored films: another object is another film unless its content is the same (the cache re-reads a film it
   *  wrote; a film this index was told was written is held as written). Its slots move the listings at them. Returns the
   *  films changed or gone (as the changes name them), their freed plain keys, and the listings whose previous film may
   *  have moved. */
  private def restoreStored(stored: Seq[StoredMovieRecord]): (mutable.HashSet[FilmId], mutable.HashSet[String], mutable.HashSet[ListingKey]) = {
    val films   = mutable.HashSet.empty[FilmId]          // changed or gone, as the changes name them
    val freed   = mutable.HashSet.empty[String]
    val reslot  = mutable.HashSet.empty[ListingKey]      // whose previous film may have moved
    val now     = stored.iterator.map(r => r.id -> r).toMap
    storedById.foreach { case (id, was) =>
      if !restoredAsWas(id, was, now.get(id)) then {
        films += id
        freed += ProjectionScope.plainKey(was.key(normalizer))
        now.get(id).fold(unstore(id, reslot))(is => restore(is, reslot))
      }
    }
    now.foreach { case (id, is) => if !storedById.contains(id) then restore(is, reslot) }
    (films, freed, reslot)
  }

  /** Is the film `id`, stored as `was`, still the same film as it `is` stored now — held as it is when another object of
   *  it? */
  private def restoredAsWas(id: FilmId, was: StoredMovieRecord, is: Option[StoredMovieRecord]): Boolean = is match {
    case Some(is) if is eq was => true
    // The cache wraps the record it holds anew on every snapshot: the same record, the film held as it was.
    case Some(is) if (is.record eq was.record) && sameFilm(is, was) => true
    case Some(is) if sameFilm(is, was) => storedById = storedById.updated(id, is); true
    case _ => false
  }

  /** 4. Clusters: of every decision that is another object, and of every listing whose publication moved. Returns the
   *  listings of every cluster that moved. */
  private def recluster(resolved: Seq[ResolverDecision], republished: mutable.HashSet[ListingKey]): mutable.HashSet[ListingKey] = {
    val touched = mutable.HashSet.empty[ClusterId]
    val gone    = dropGone(resolved, touched)
    fileResolved(resolved, touched)
    replaced = if gone.isEmpty then Map.empty else gone.iterator.flatMap { d =>
      d.members.iterator.filter(k => entries.get(k).exists(e => e.decision != null && e.decision.film != d.film))
        .map(k => k -> TakeChange.Prior.of(d, k))
    }.toMap
    republished.foreach(k => entries.get(k).flatMap(e => Option(e.decision)).foreach(d => touched += decisions.get(d)))
    regroup(touched)
  }

  /** The decisions held that `resolved` no longer holds, let go, their clusters added to `touched`. */
  private def dropGone(resolved: Seq[ResolverDecision], touched: mutable.HashSet[ClusterId]): mutable.ArrayBuffer[ResolverDecision] = {
    val current = new java.util.IdentityHashMap[ResolverDecision, java.lang.Boolean](resolved.size * 2)
    resolved.foreach(d => current.put(d, java.lang.Boolean.TRUE))
    val gone    = mutable.ArrayBuffer.empty[ResolverDecision]
    decisions.forEach((d, _) => if !current.containsKey(d) then gone += d)
    gone.foreach { d =>
      val id = decisions.remove(d)
      touched += id
      decisionsOf(id) = decisionsOf.getOrElse(id, Nil).filterNot(_ eq d)
      d.members.foreach(k => entries.get(k).filter(_.decision eq d).foreach { e => e.decision = null; entries.tidy(e) })
    }
    gone
  }

  /** Every decision of `resolved` new to the index filed, its cluster added to `touched`. */
  private def fileResolved(resolved: Seq[ResolverDecision], touched: mutable.HashSet[ClusterId]): Unit =
    resolved.foreach { d =>
      if !decisions.containsKey(d) then {
        val id = ClusterId.of(d)
        decisions.put(d, id)
        touched += id
        decisionsOf(id) = d :: decisionsOf.getOrElse(id, Nil)
        d.members.foreach(k => entries.entry(canonical(k)).decision = d)
      }
    }

  /** Each `touched` cluster worked out again from its decisions: the listings of those that moved. */
  private def regroup(touched: mutable.HashSet[ClusterId]): mutable.HashSet[ListingKey] = {
    val regrouped = mutable.HashSet.empty[ListingKey]
    touched.foreach { id =>
      val was  = clusters.get(id)
      val next = Cluster.of(id, decisionsOf.getOrElse(id, Nil), entries.isPublished).map(c => c.copy(members = c.members.map(canonical)))
      if next != was then {
        refile(id, was, next)
        next.foreach(regrouped ++= _.members)
      }
      if decisionsOf.get(id).exists(_.isEmpty) then { decisionsOf.remove(id): Unit }
    }
    regrouped
  }

  /** Cluster `id` moved from `was` to `next`: its listings re-filed. A listing that left it is gone, or in a cluster
   *  that moved too: the clusters partition. */
  private def refile(id: ClusterId, was: Option[Cluster], next: Option[Cluster]): Unit = {
    was.foreach(_.members.foreach(k => if entries.get(k).exists(_.cluster == id) then entries.uncluster(k)))
    next match {
      case Some(c) => clusters = clusters.updated(id, c); c.members.foreach(entries.cluster(_, id))
      case None    => clusters = clusters - id
    }
  }

  /** A projection wrote `films` and retired `retired`: the stored films are those now — the next update counts a film it
   *  wrote as moved only if another writer has moved it since. Returns the projection's CHANGE LIST, read off what the
   *  writes did to each listing's stored film — what the site shows for it, before and after: a listing on a stored film
   *  of another TMDB film than before (`lost`, `gained`, `changed`), or on one now and on none before (`decided`, or
   *  `joined` when another listing of its cluster was on one). A listing re-pointed to another film of the same TMDB
   *  film, or onto none (it left), changed no take. Only the listings the writes re-pointed are read: none on a quiet
   *  tick. */
  def written(films: Seq[ProjectedFilm], retired: Seq[models.FilmId], latestYear: Int): Seq[TakeChange] = {
    unplacedLast = Nil
    val reslot = mutable.HashSet.empty[ListingKey]
    retired.foreach(id => unstore(id, reslot))
    films.foreach(f => restore(StoredMovieRecord(f.title, f.year, f.record, f.id, Some(f.key)), reslot, f.touched))
    // A listing the store, as written, puts on the film it was written into is where the writes meant it to be. Any other
    // listing they moved, and any written into a film the store does not put it on, is moved for the next projection: a
    // written slot is not always the slot of the listing it was built from (a director carried forward from its prior is
    // part of the slot's own listing key), and a whole projection reading the store afresh finds the listing on another
    // film — and drafts its cluster again.
    val writtenInto = films.iterator.flatMap(f => f.members.iterator.map(_ -> f.id)).toMap
    val before      = mutable.HashMap.empty[ListingKey, Option[StoredFilmRef]]
    val moved       = repoint(reslot.iterator, latestYear, Some(before))
    def placedAsWritten(k: ListingKey): Boolean = writtenInto.get(k).exists(id => entries.previousAt(k).exists(_.id == id))
    afterWrites ++= moved.filterNot(placedAsWritten)
    afterWrites ++= writtenInto.keysIterator.filterNot(placedAsWritten)
    unplacedLast = moved.iterator.filter(k => entries.previousAt(k).isEmpty && entries.listingAt(k).exists(!_.listing.isKept))
      .flatMap(k => before.get(k).flatten.map(was => TakeChange.Unplaced(k, was.id, was.tmdbId))).toSeq.sortBy(_.listing)
    def wasPlaced(k: ListingKey): Boolean = before.get(k).fold(entries.previousAt(k).isDefined)(_.isDefined)
    // Whether a listing of a cluster was on a film before the writes, worked out once per cluster: a listing on none before
    // is not placed itself, so "another member was" is "a member was" — the same for every newly placed listing of the
    // cluster. Asked per listing, it scanned the whole cluster each time: 12% of a US order row's CPU (JFR, run 41302893834).
    val clusterPlaced = mutable.HashMap.empty[ClusterId, Boolean]
    moved.iterator.flatMap { k =>
      entries.previousAt(k).flatMap { now =>
        before(k) match {
          case Some(was) if was.tmdbId == now.tmdbId => None
          case Some(was)                             => Some(TakeChange(k, Some(was.id), was.tmdbId, now.tmdbId))
          case None                                  =>
            val joined = entries.get(k).flatMap(e => Option(e.cluster)).exists { id =>
              clusterPlaced.getOrElseUpdate(id, clusters.get(id).exists(_.members.exists(wasPlaced)))
            }
            Some(TakeChange(k, None, None, now.tmdbId, placing = if joined then TakeChange.Placing.JoinedPlaced else TakeChange.Placing.NewCluster))
        }
      }
    }.toSeq.sortBy(_.listing)
  }

  /** `k` as the listing published under it holds it: one key object per listing, not one per map that names it — a stored
   *  slot's and a decision's are read anew from the store (worker-us held ~4.8 per listing). */
  private def canonical(k: ListingKey): ListingKey = entries.listingAt(k).fold(k)(_.listing.key)

  /** Index `now` — an equal listing, another object — in place of `was`, under ITS key: the entry and every set holding
   *  the key hold the new object (a map or set keeps the key object it was first given), so a listing read again, or
   *  taken as the identity model's object, leaves no older key behind it (worker-us grew to ~2.6 key objects per listing). */
  private def rekey(was: ProjectedListing, now: ProjectedListing): Unit = {
    val k = now.listing.key
    entries.publish(now)
    if k ne was.listing.key then {
      entries.previousAt(k).foreach(ref => listingsOf = listingsOf.updatedWith(ref.id)(_.map(_ - k + k)))
      slots.get(StoredFilmSlots.slotOf(now.listing, normalizer)).filter(_.keys.contains(k)).foreach(slot => slot.keys = slot.keys - k + k)
      entries.get(k).flatMap(e => Option(e.cluster)).foreach { id =>
        clusters.get(id).foreach(c => clusters = clusters.updated(id, c.copy(members = c.members - k + k)))
      }
    }
  }

  /** Listings the last writes moved to another film: changes for the next [[update]]. */
  private val afterWrites = mutable.HashSet.empty[ListingKey]

  /** Work out `keys`' previous films again: the film whose slot each is, else the one whose slot it folds into — the
   *  builder's rule ([[ProjectionIndexing.index]]). The ones that moved. */
  private def repoint(keys: Iterator[ListingKey], latestYear: Int, before: Option[mutable.HashMap[ListingKey, Option[StoredFilmRef]]] = None)
      : mutable.HashSet[ListingKey] = {
    val moved = mutable.HashSet.empty[ListingKey]
    keys.foreach { k =>
      val next = entries.get(k).filter(_.listing != null).flatMap { e =>
        val l = e.listing
        Option.when(e.owners.nonEmpty)(e.owners).flatMap(StoredFilmRef.ownerOf).orElse(
          slots.get(StoredFilmSlots.slotOf(l.listing, normalizer)).filter(_.films.nonEmpty).flatMap(at => StoredFilmSlots.pick(l.listing,
            at.films.values.toSeq.flatMap { case (ref, source) => storedById.get(ref.id).flatMap(_.record.data.get(source)).map(ref -> _) }, normalizer, latestYear)))
      }
      val was = entries.previousAt(k)
      if next != was then {
        moved += k
        before.foreach(_.getOrElseUpdate(k, was))
        was.foreach(r => listingsOf = listingsOf.updatedWith(r.id)(_.map(_ - k).filter(_.nonEmpty)))
        next match {
          case Some(r) => entries.place(k, r); listingsOf = listingsOf.updated(r.id, listingsOf.getOrElse(r.id, Set.empty) + k)
          case None    => entries.unplace(k)
        }
      }
    }
    moved
  }

  /** Whether every venue slot of `is` reads to a listing's pick ([[StoredFilmSlots.pick]]: the slot's year, as its
   *  titles may carry it, and its directors) as the same slot of `was` does. */
  private def pickedAlike(was: StoredMovieRecord, is: StoredMovieRecord, at: Option[Set[Source]]): Boolean =
    (was.record eq is.record) || sourcesOf(is, at).forall { case (source, sd) => StoredFilmSlots.pickedAlike(was.record, source, sd) }

  /** Content alike: the same identity fields and the same record, showtimes by digest. */
  private def sameFilm(is: StoredMovieRecord, was: StoredMovieRecord): Boolean =
    is.storedKey == was.storedKey && is.title == was.title && is.year == was.year &&
      LeanRecords.equal(is.record, was.record)

  private def unstore(id: FilmId, reslot: mutable.HashSet[ListingKey]): Unit = {
    storedById.get(id).foreach(r => reslot ++= listingsOf.getOrElse(r.id, Set.empty))
    // Each slot of the film as stored: where it is and the listing it is — worked out from the record, not kept beside it.
    storedById.get(id).map(layoutOf(_)).foreach(_.foreach { case (at, key) =>
      // What it moves by leaving is a listing it was on (above): another film's listing at its slot was not picked
      // over it, and stays picked without it.
      at.foreach(at => slots.get(at).foreach { slot => slot.films -= id; tidySlot(at) })
      key.foreach(k => entries.get(k).foreach { e => e.owners = e.owners.filterNot(_.id == id); entries.tidy(e) })
    })
    storedById = storedById - id
  }

  private def layoutOf(r: StoredMovieRecord, at: Option[Set[Source]] = None): Seq[(Option[(String, String)], Option[ListingKey])] =
    sourcesOf(r, at).toSeq.map { case (source, sd) => val slot = StoredSlots.slotOf(source, sd); slot.at -> slot.key }

  /** `r`'s slots, or only those at `at`'s sources. */
  private def sourcesOf(r: StoredMovieRecord, at: Option[Set[Source]]): Iterator[(Source, SourceData)] =
    at.fold(r.record.data.iterator)(_.iterator.flatMap(s => r.record.data.get(s).map(s -> _)))

  private def restore(r: StoredMovieRecord, reslot: mutable.HashSet[ListingKey], touched: Option[Set[Source]] = None): Unit = {
    val id     = r.id
    // The same film at the same slots, each read the same by a listing's pick: no listing's previous film can move, so
    // only the record is replaced — most films written are written for their showtimes, and the wide ones (thousands of
    // slots) re-pointed every listing at every slot of theirs for nothing. Of a film written as patched from its last
    // draft, only the `touched` sources can differ from the record held (the written one, as nothing else wrote it since:
    // [[ProjectedFilm.touched]]), and only they are compared — the same on them, the same everywhere.
    if storedById.get(id).exists(was => was.record.tmdbId == r.record.tmdbId && pickedAlike(was, r, touched) &&
        layoutOf(was, touched).toSet == layoutOf(r, touched).toSet) then {
      storedById = storedById.updated(id, r)
    } else {
      val slots  = r.record.data.toSeq.map { case (source, sd) => source -> StoredSlots.slotOf(source, sd) }
      unstore(id, reslot)
      storedById = storedById.updated(id, r)
      val ref   = StoredFilmRef.of(r)
      slots.foreach { case (source, slot) =>
        slot.at.foreach { at =>
          val slot = slotAt(at)
          slot.films = slot.films.updated(id, ref -> source)
          reslot ++= slot.keys
        }
        // The listing the slot is — at the slot's own title almost always (re-pointed above), but a slot folded under
        // another title than its listing's is reached only here.
        slot.key.map(canonical).foreach { k =>
          val e = entries.entry(k)
          e.owners = e.owners.filterNot(_.id == id) + ref
          reslot += k
        }
      }
    }
  }
}

private object LiveProjectionIndex {
  /** How many listings' former facts [[LiveProjectionIndex.formerly]] keeps: a listing held so is a shallow copy
   *  (its strings shared), ~200 bytes. */
  val FormerlyKept = 5000

  /** One venue slot: the published listings at it, and the stored films with a slot there (by id: the film and its source). */
  private final class Slot {
    var keys: Set[ListingKey]                         = Set.empty
    var films: Map[FilmId, (StoredFilmRef, Source)] = Map.empty
    def holdsNothing: Boolean = keys.isEmpty && films.isEmpty
  }
}
