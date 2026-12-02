package services.identity

import java.time.Clock

import scala.util.{Failure, Success, Try}

import models.{Cinema, CinemaMovie, LeanListing, ScrapeAttempt, VenueClock, ListingKey}
import services.identity.measures.Listing
import services.identity.vocabulary.{ListingIntake, ListingValuePool}
import tools.StripedLocks
import services.movies.{ScrapeGuardLedger, ScrapeGuardState, ListingIntakeMetrics, ScrapeSink}
import services.scrapes.{ScrapeArchiveReader, ScrapeArchiveRepository}
import services.titles.TitleNormalizer

/**
 * A cut-over country's scrape sink (docs/design/identity-resolver.md §8, phase 5): each venue's
 * scrape becomes the venue's ACCEPTED listing by [[ListingIntake]]'s rules — the old landing's
 * scrape-health guards, deciding the evidence rather than which slots to write — and nothing is
 * written to `movies`: the identity projection makes the films from the accepted listings.
 *
 * `accepted` keeps one listing per venue (`identity_listings`, the scrape archive's own rules and
 * shape). A venue with none yet — every venue, the first time a country is cut over — reads the
 * scrape archive's last listing (`archive`), which is what the old path last landed from.
 * `guards` is the landing's own ledger, so a country switched back and forth keeps one count.
 */
final class IdentityListingIntake(
  accepted:      ScrapeArchiveRepository,
  archive:       ScrapeArchiveReader,
  guards:        ScrapeGuardLedger,
  normalizer:    TitleNormalizer,
  maxRejections: Int,
  clock:         Clock,
  metrics:       ListingIntakeMetrics,
  published:     (Cinema, Seq[CinemaMovie]) => Unit = (_, _) => ()
) extends ScrapeSink with play.api.Logging {

  /** The listing `cinema` is taken to publish now. */
  def listingOf(cinema: Cinema): Seq[CinemaMovie] = knownListing(cinema).getOrElse(Nil)

  /** [[listingOf]], or the failure of a read it rests on: an accepted listing that could not be read
   *  is not an absent one, and judged against the archive's copy in its place, a scrape the guards
   *  held back from it would replace it. */
  private def knownListing(cinema: Cinema): Try[Seq[CinemaMovie]] =
    accepted.read(cinema).flatMap(_.flatMap(_.lastSuccess) match {
      case Some(scrape) => Success(scrape.films)
      case None         => archive.read(cinema).map(_.flatMap(_.lastSuccess).fold(Seq.empty[CinemaMovie])(_.films))
    })

  /** Every venue of `live` with the listing it is taken to publish, venues publishing nothing left out.
   *
   *  Both archives are read a page at a time, each page reduced to the live venues' listings before
   *  the next: the rows of venues no longer live, and the
   *  archive's copy of a venue that already has an accepted listing, are never fetched. An archive that
   *  could not be read whole counts as empty — a partial read is not a smaller archive. The
   *  listings share their repeated values ([[ListingValuePool]]). */
  def listings(live: Seq[Cinema]): Seq[(Cinema, Seq[CinemaMovie])] = read(live, lean = false)

  /** [[listings]] without their showtimes — a stage relay's days and every other film's season kept
   *  ([[models.LeanListing.leanFilm]]): what the identity model takes up. Left on the server, the showtimes
   *  were ~11 CPU-s of a US boot's take-up decoding them (`ShowtimeCodec.read`, JFR). */
  def identities(live: Seq[Cinema]): Seq[(Cinema, Seq[CinemaMovie])] = {
    // The boot's take-up reads, row for row, what the projection's first read would read whole: until the projection
    // has read for itself, the rows are kept for it too ([[Held.seed]]), and its first read is by stamp, re-reading
    // only what moved since. Read twice, the boot decoded the archives twice within seconds (worker-us: ~100k
    // listings each time, beside the model's take-up).
    // The seed is projected here and handed to the projection's next read, never waited for: a take-up never waits on a
    // projection's archive reads. Taken after the projection's first read, it finds `calls` moved and seeds nothing.
    val boot = calls.get == 0
    val (accepted, archived) = (Vector.newBuilder[LeanListing], Vector.newBuilder[LeanListing])
    val listings = read(live, lean = true, onAccepted = if (boot) accepted += _ else _ => (), onArchived = if (boot) archived += _ else _ => ())
    if (boot && listings.nonEmpty) {
      def projectAll(rows: Seq[LeanListing]) = rows.map(row => row.cinema -> (row.at, project(row.cinema, row.films)))
      seeded.set(Some((projectAll(accepted.result()), projectAll(archived.result()))))
    }
    listings
  }

  /** [[listings]] as the projection holds them: each listing without its row or showtimes, only their digests
   *  ([[ProjectedListing]]), each venue's rows reduced as its page is read.
   *
   *  Held between calls, and read again only for the venues whose listing moved since the last: their row's stamp
   *  in either archive (`contentStamps`, `_id` and `scrapedAt` alone), a scrape this intake took since (a listing is
   *  stamped by the clock that filed it, which can file two at one instant), or a venue whose roster entry is
   *  another object now. Read whole, the two archives were the most of Mongo's outbound traffic — the US's 308 MB
   *  every five minutes — for the one venue in twelve that re-scrapes between projections. Read whole anyway every
   *  [[IdentityListingIntake.WholeReadEvery]] calls, and whenever a stamp or keyed read could not be completed: a
   *  partial read is not a smaller archive.
   *
   *  By venue, each venue's listing the SAME object as last time while the venue was not read again — how the
   *  projection tells a venue that did not move from one that did without comparing their listings
   *  (`LiveProjectionIndex`). */
  def projectedByVenue(live: Seq[Cinema]): Seq[(Cinema, Seq[ProjectedListing])] = {
    takeSeed()
    val read = if (calls.getAndIncrement() % IdentityListingIntake.WholeReadEvery == 0) IdentityListingIntake.Read.Whole else IdentityListingIntake.Read.Stamped
    projectedBy(live, read)
  }

  /** The boot's seed, taken by the projection's first read: held as a whole read would have held it, unless a read came
   *  first -- then the seed is of rows the projection has read for itself, and dropped. */
  private def takeSeed(): Unit = seeded.getAndSet(None).foreach { case (acceptedRows, archivedRows) =>
    if (calls.get == 0) {
      heldAccepted.seed(acceptedRows)
      heldArchived.seed(archivedRows)
      calls.set(1)
    }
  }

  /** [[projectedByVenue]] reading again only the venues this intake took a scrape of since the last read, a venue now
   *  another roster object, and a venue it holds nothing of: no archive's stamps are read. What another process filed
   *  meanwhile is read by the next [[projectedByVenue]] — what a projection run on this intake's own scrapes, between
   *  two of those, reads its listings by. */
  def projectedChanged(live: Seq[Cinema]): Seq[(Cinema, Seq[ProjectedListing])] = {
    takeSeed()
    projectedBy(live, IdentityListingIntake.Read.Changed)
  }

  private def projectedBy(live: Seq[Cinema], read: IdentityListingIntake.Read): Seq[(Cinema, Seq[ProjectedListing])] = {
    val wanted  = live.distinct.map(c => c.displayName -> c).toMap
    val written = Iterator.continually(dirty.poll()).takeWhile(_ != null).toSet
    val acceptedNow = heldAccepted.refresh(accepted, wanted, written, read, project)
    val archivedNow = heldArchived.refresh(archive, wanted.filter { case (name, _) => !acceptedNow.contains(name) }, written, read, project)
    IdentityListingIntake.acceptedElseArchived(live, c => acceptedNow.get(c.displayName), c => archivedNow.get(c.displayName))
  }

  /** `films` of `cinema`, as the projection holds them. A listing the identity model holds the same takes the model's
   *  object at the next [[adopt]], not here: a read needs no lookup of the model's 100k listings. A listing read again as
   *  it was keeps the object the venue held (`Held.heldAgain`), so only what moved since is not yet adopted. */
  private def project(cinema: Cinema, films: Seq[(CinemaMovie, Int)]): Seq[ProjectedListing] =
    films.map { case (cm, showtimes) => ProjectedListing.of(Listing.of(cinema, cm, normalizer), cm, showtimes) }

  /** The listings the identity model holds, as the projection last read them: each venue re-read from now on is projected
   *  with the model's object for a listing it holds the same, and each venue already held takes it now. Projected anew
   *  from every scrape, the projection held a second copy of every listing beside the model's (worker-us: 100k listings,
   *  their keys and catalogue ids) — and from a worker's first read, taken before the model reached the intake, until the
   *  whole read an hour later. A venue that takes one is another object, which the projection reads as unmoved by value. */
  def adopt(held: Seq[Listing]): Unit = {
    // Only the venues not yet holding the model's objects throughout — those read since, and those with a listing the
    // model had not taken in — look the model's listings up: on a quiet tick, a few dozen keys, not a 100k-entry map.
    val wanted = (heldAccepted.unadopted ++ heldArchived.unadopted).toSet
    if (wanted.nonEmpty) {
      val modelled = held.iterator.filter(l => wanted(l.key)).map(l => l.key -> l).toMap
      heldAccepted.adopt(modelled)
      heldArchived.adopt(modelled)
    }
  }

  // The projection's held listings, by venue name, one set per archive, and how many reads they have served: the
  // projection's alone -- [[projectedByVenue]], [[projectedChanged]] and [[adopt]] run on its one writer thread -- never
  // under a monitor held across the archives' reads, which a take-up's seed waited behind. The take-up's seed is handed
  // over ([[seeded]]), never waited for; the venues written since the last read are what scrapes hand the next read.
  private val seeded       = new java.util.concurrent.atomic.AtomicReference[Option[(IdentityListingIntake.Seed, IdentityListingIntake.Seed)]](None)
  private val heldAccepted = new IdentityListingIntake.Held
  private val heldArchived = new IdentityListingIntake.Held
  private val dirty        = new java.util.concurrent.ConcurrentLinkedQueue[String]
  private val calls        = new java.util.concurrent.atomic.AtomicLong

  /** The rows each of `venues` publishes now, showtimes and all — what the projection builds a venue's slots from. */
  def rowsOf(venues: Set[Cinema]): Map[Cinema, Seq[CinemaMovie]] = listings(venues.toSeq).toMap

  /** Each venue of `live` publishing something, with its listing: its accepted one, else the archive's; `lean`: without showtimes. */
  private def read(live: Seq[Cinema], lean: Boolean, onAccepted: LeanListing => Unit = _ => (),
                   onArchived: LeanListing => Unit = _ => ()): Seq[(Cinema, Seq[CinemaMovie])] = {
    val wanted          = live.toSet
    val values          = new ListingValuePool
    val acceptedByVenue = IdentityListingIntake.lastListings(accepted, wanted, values, lean, onAccepted)
    val archivedByVenue = IdentityListingIntake.lastListings(archive, c => wanted(c) && !acceptedByVenue.contains(c), values, lean, onArchived)
    IdentityListingIntake.acceptedElseArchived(live, acceptedByVenue.get, archivedByVenue.get)
  }

  // A venue's guard state and accepted listing are its own, so one venue's scrape waits only for
  // another of the SAME venue — never for the whole country's: a US scrape walk lands 4,462 venues.
  // Why a lock, held across the landing's reads and writes: the guard ledger and the accepted archive are two
  // Mongo documents read, decided over and written back, and neither store has a version a conditional write
  // could check -- no compare-and-set spans them. The way out is optimistic: a version on each, written only if
  // unmoved, the landing retried on a conflict (concurrency review L9).
  private val venueLocks = new StripedLocks()

  override def recordCinemaScrape(cinema: Cinema, movies: Seq[CinemaMovie], listingIsComplete: Boolean, sourceKey: Option[String],
                                  viaFallback: Boolean): Unit = venueLocks.locking(Seq(cinema.displayName)) {
    knownListing(cinema) match {
      case Failure(exception) =>
        // Nothing decided, written or published: the venue's next scrape judges against what it holds.
        logger.warn(s"Identity intake: ${cinema.displayName}'s listing could not be read (${exception.getMessage}) — " +
          "leaving its scrape undecided")
      case Success(known) => land(cinema, known, ListingIntake.Offer(movies, listingIsComplete, sourceKey, viaFallback))
    }
  }

  private def land(cinema: Cinema, known: Seq[CinemaMovie], offer: ListingIntake.Offer): Unit = {
    val stored = guards.get(cinema)
    val guard  = stored.getOrElse(ScrapeGuardState.Fresh)
    val verdict = ListingIntake.decide(cinema, known, offer, guard, new VenueClock(clock).nowAt(cinema, clock.getZone), maxRejections, normalizer)
    verdict.guarded.foreach(g => metrics.recordGuardVerdict(g.guard, g.verdict))
    // An unreadable ledger is judged as fresh, and its state is never written back over it.
    if (stored.isDefined && verdict.guard != guard) guards.put(cinema, verdict.guard)
    val recorded = verdict.outcome != ListingIntake.Outcome.Kept && verdict.accepted != known
    if (recorded)
      accepted.record(ScrapeAttempt(cinema, Cinema.cityOf(cinema), clock.instant(), listingComplete = true, verdict.accepted, error = None))
    // Read the venue again at the next projection, whatever was recorded: a scrape archived at the instant of the
    // one before it — a pinned clock — moves no stamp, and the archive's copy is what a venue with no accepted
    // listing publishes.
    dirty.add(cinema.displayName)
    // What the venue is taken to publish now — its accepted listing, or the archive's when the intake
    // kept none of its own — to whoever keeps a model of it (the identity model). Unrecorded, that is
    // still the listing just read: read again only when the archive's own rules decided what landed.
    published(cinema, if (recorded) listingOf(cinema) else known)
  }
}

object IdentityListingIntake {
  /** Every how many projection reads the listings are read whole, whatever their stamps say: at the projection's
   *  five minutes, hourly — what bounds a staleness no stamp or write could tell. */
  val WholeReadEvery = 12

  /** One archive's listings as the projection last read them, by venue name: the venue as it was then, the row's
   *  stamp, and its listings (`None`: it listed nothing). */
  private[identity] final class Held {
    // `adopted`: every listing is the identity model's own object ([[adopt]]) — a venue [[adopt]] need not look at again.
    private final case class Entry(cinema: Cinema, stamp: Option[java.time.Instant], listings: Option[Seq[ProjectedListing]],
                                   adopted: Boolean = false)
    private var entries = Map.empty[String, Entry]

    /** The listings of `wanted`'s venues in `repository` now, re-read for those whose stamp moved, whose venue is
     *  another object or that were `written`, or all of them when `whole`; empty when a read could not complete. */
    def refresh(repository: ScrapeArchiveReader, wanted: Map[String, Cinema], written: Set[String], read: Read,
                project: (Cinema, Seq[(CinemaMovie, Int)]) => Seq[ProjectedListing]): Map[String, Option[Seq[ProjectedListing]]] = {
      val (keep, reread) = read match {
        case Read.Whole   => (Map.empty[String, Entry], isWanted(wanted))
        case Read.Changed => changedRead(wanted, written)
        case Read.Stamped => stampedRead(repository, wanted, written)
      }
      val fresh    = Map.newBuilder[String, Entry]
      // Nothing to read again — the usual tick — is no scan at all: even one that fetches no row first reads every
      // venue's id to pick the rows (`scanLean`), half of a quiet read's documents.
      val complete =
        if (!wanted.valuesIterator.exists(reread)) tools.ScanOutcome.complete
        else repository.scanLean(reread, LeanStageWorks.billsStageWork)(_.foreach { row =>
          val name = row.cinema.displayName
          fresh += name -> heldAgain(entries.get(name), Entry(row.cinema, Some(row.at), Option.when(row.films.nonEmpty)(project(row.cinema, row.films))))
        })
      entries = if (complete.isComplete) keep ++ fresh.result() else Map.empty
      entries.map { case (name, entry) => name -> entry.listings }
    }

    /** Is a venue's object the one `wanted` names it by? */
    private def isWanted(wanted: Map[String, Cinema]): Cinema => Boolean = c => wanted.get(c.displayName).exists(_ eq c)

    /** The entries a [[Read.Changed]] keeps, and the venues it reads again: only what this intake knows moved — what it
     *  took a scrape of, a venue now another roster object, one it holds nothing of (a venue the archive has no row of is
     *  never fetched, `scanLean` reading by id). */
    private def changedRead(wanted: Map[String, Cinema], written: Set[String]): (Map[String, Entry], Cinema => Boolean) = {
      val keep = entries.filter { case (name, entry) => wanted.get(name).exists(_ eq entry.cinema) && !written(name) && !unread(entry) }
      (keep, (c: Cinema) => isWanted(wanted)(c) && !keep.contains(c.displayName))
    }

    /** The entries a [[Read.Stamped]] keeps — those whose row's stamp has not moved — and the venues it reads again. No
     *  stamps is a read that failed or an empty archive: either way read it whole, which answers both. */
    private def stampedRead(repository: ScrapeArchiveReader, wanted: Map[String, Cinema], written: Set[String]): (Map[String, Entry], Cinema => Boolean) = {
      val stamps = repository.contentStamps()
      if (stamps.isEmpty) (Map.empty[String, Entry], isWanted(wanted))
      else {
        val present = stamps.collect { case (name, models.ContentStamp(Some(at), _)) if wanted.contains(name) => name -> at }
        val keep = entries.filter { case (name, entry) =>
          present.get(name).exists(at => entry.stamp.contains(at)) && (entry.cinema eq wanted(name)) && !written(name) && !unread(entry)
        }
        (keep, (c: Cinema) => present.contains(c.displayName) && !keep.contains(c.displayName) && isWanted(wanted)(c))
      }
    }

    /** `read`, a venue read again, holding the object `held` holds for each listing read as it was — the same row and
     *  showtimes, and the listing [[modelledAs]] would take for it — and `held`'s own entry (its stamp moved on) when that
     *  is every listing. Projected anew, a venue read again is a copy of what it held, which is the identity model's own
     *  object once adopted: the hourly whole read held a second copy of every listing beside the model's through its
     *  projection (worker-us: ~96k listings, its old gen full and OOM-killed, 2026-10-24) — until the next [[adopt]] took
     *  each back to the very object it had replaced. */
    private def heldAgain(held: Option[Entry], read: Entry): Entry =
      (held.flatMap(_.listings), read.listings) match {
        case (Some(was), Some(now)) =>
          val byKey = was.groupBy(_.listing.key)
          val kept  = now.map(p => byKey.get(p.listing.key).flatMap(_.find(h => sameRead(h, p))).getOrElse(p))
          if (kept.corresponds(was)(_ eq _)) read.copy(listings = Some(was), adopted = held.exists(_.adopted))
          else read.copy(listings = Some(kept))
        case _ => read
      }

    /** Is `held` what holding `read` comes to: the same row and showtimes, and its listing one [[modelledAs]] would take —
     *  but never over days the read could not read, which read the venue again next time ([[unread]]). */
    private def sameRead(held: ProjectedListing, read: ProjectedListing): Boolean =
      held.row == read.row && held.showtimes == read.showtimes && !read.listing.screenings.isUnknown &&
        publishesAsRead(held.listing, read.listing)

    /** Does a venue hold a stage relay whose days its read could not read? It is read again, however still its row. */
    private def unread(entry: Entry): Boolean = entry.listings.exists(_.exists(_.listing.screenings.isUnknown))

    /** Hold `rows` — each venue read whole, with its row's stamp and its listings — as a whole read would have. */
    def seed(rows: Seq[(Cinema, (java.time.Instant, Seq[ProjectedListing]))]): Unit =
      entries = rows.iterator.map { case (cinema, (at, listings)) =>
        cinema.displayName -> Entry(cinema, Some(at), Option.when(listings.nonEmpty)(listings)) }.toMap

    /** Each held venue with the model's object for a listing it holds the same; a venue with none to take is kept as is. */
    def adopt(modelled: Map[ListingKey, Listing]): Unit =
      entries = entries ++ entries.iterator.filterNot(_._2.adopted).map { case (name, entry) =>
        val taken = entry.listings.filter(_.exists(p => modelledAs(modelled, p.listing) ne p.listing))
        val now   = taken.fold(entry)(ls => entry.copy(listings = Some(ls.map { p =>
          val listing = modelledAs(modelled, p.listing)
          if (listing eq p.listing) p else p.copy(listing = listing)
        })))
        name -> now.copy(adopted = now.listings.forall(_.forall(p => modelled.get(p.listing.key).exists(_ eq p.listing))))
      }

    /** The listing keys of the venues not yet holding the model's objects throughout. */
    def unadopted: Iterator[ListingKey] =
      entries.valuesIterator.filterNot(_.adopted).flatMap(_.listings.iterator.flatten.map(_.listing.key))
  }

  /** The model's object for `listing` when it holds one the same, else `listing` — but never over the days this read
   *  gave a stage relay ([[models.LeanListing.leanFilm]]): they are outside a listing's equality, and the
   *  model's may be older, or unknown where this read knows them. (Another film's lean read gives no days at all.) */
  private def modelledAs(modelled: Map[ListingKey, Listing], listing: Listing): Listing =
    modelled.get(listing.key).filter(publishesAsRead(_, listing)).getOrElse(listing)

  /** Does `held` publish what `read` does — its poster and names too, which the listing's equality leaves out (one taken in
   *  place of a re-published poster put the old one back before the model held the new) — and its days, where the read
   *  gives any? */
  private def publishesAsRead(held: Listing, read: Listing): Boolean =
    held == read && held.poster == read.poster && held.names == read.names &&
      (read.screenings.isEmpty || held.screenings == read.screenings)

  /** A boot's seed of one archive: each venue read whole, with its row's stamp and its listings ([[Held.seed]]). */
  private type Seed = Seq[(Cinema, (java.time.Instant, Seq[ProjectedListing]))]

  /** How a projection read takes the archives: whole, by their rows' stamps, or only what this intake took since. */
  private[identity] enum Read { case Whole, Stamped, Changed }

  /** Each venue of `live` publishing something, in venue-name order, with its listing: its accepted one, else the
   *  archive's — each lookup `None` for a venue it holds no row of, `Some(None)` for one that listed nothing. */
  private def acceptedElseArchived[A](live: Seq[Cinema], accepted: Cinema => Option[Option[A]],
                                      archived: Cinema => Option[Option[A]]): Seq[(Cinema, A)] =
    live.distinct.sortBy(_.displayName).flatMap(c => accepted(c).orElse(archived(c)).flatten.map(c -> _))

  /** Where each venue's accepted listing is kept. */
  val Collection = "identity_listings"

  /** Each `keep` venue's last successful listing in `repository`, scanned a page at a time, its values held
   *  in `values` (`None`: it listed nothing) — `lean`, without showtimes; empty when the scan could not complete. */
  private def lastListings(repository: ScrapeArchiveReader, keep: Cinema => Boolean, values: ListingValuePool,
                           lean: Boolean, onRow: LeanListing => Unit): Map[Cinema, Option[Seq[CinemaMovie]]] = {
    val byVenue = Map.newBuilder[Cinema, Option[Seq[CinemaMovie]]]
    def add(cinema: Cinema, films: Seq[CinemaMovie]): Seq[CinemaMovie] = {
      val pooled = films.map(values.film)
      byVenue += cinema -> Option.when(films.nonEmpty)(pooled)
      pooled
    }
    val complete =
      if (lean) repository.scanLean(keep, LeanStageWorks.billsStageWork)(_.foreach { row =>
        val pooled = add(row.cinema, row.films.map(_._1))
        onRow(LeanListing(row.cinema, row.at, pooled.zip(row.films.map(_._2))))
      })
      else repository.scanVenues(keep)(_.foreach(row => row.lastSuccess.foreach(s => add(row.cinema, s.films))))
    if (complete.isComplete) byVenue.result() else Map.empty
  }
}
