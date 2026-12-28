package services.identity

import java.time.{Instant, LocalDateTime}

import scala.util.{Failure, Success, Try}

import models.{Cinema, CinemaMovie, SuccessfulScrape}
import services.identity.vocabulary.{ListingIntake, ListingLanding}
import services.movies.ListingIntakeMetrics
import services.scrapes.ScrapeGuardLedger
import services.scrapes.{ScrapeArchiveReader, VersionedScrapeArchive}
import services.titles.TitleNormalizer
import tools.{GuardedWrite, Versioned, VersionedWrite}

/**
 * One scrape's landing in a venue's two documents -- its guard ledger entry and its accepted listing -- for
 * [[IdentityListingIntake]]. Each document carries a version its write is conditional on
 * ([[ScrapeGuardLedger.putIf]], [[VersionedScrapeArchive.replaceListingIf]]): a landing reads both, decides (pure,
 * [[ListingLanding.of]]) and writes the listing, then the guard, each only while unmoved. A landing that finds either
 * moved by another of the SAME venue reads and decides again over what is there -- no lock held across the Mongo round
 * trips, so a US scrape walk's 4,462 venues, and two scrapes of one venue, never wait for each other.
 *
 * The order is the repair. The listing goes first: a crash (or a failed write) between the two leaves the new listing
 * beside the old guard, and the venue's next scrape -- the same offer again judged against the listing it holds -- files
 * the guard it would have filed. The other way round, a guard counted ahead of a listing never filed would accept a
 * degraded scrape one round early.
 */
final class ScrapeLanding(
  accepted:      VersionedScrapeArchive,
  archive:       ScrapeArchiveReader,
  guards:        ScrapeGuardLedger,
  normalizer:    TitleNormalizer,
  maxRejections: Int,
  metrics:       ListingIntakeMetrics
) extends play.api.Logging {

  /** The listing `cinema` is taken to publish now. */
  def listingOf(cinema: Cinema): Seq[CinemaMovie] = known(cinema).map(_.value).getOrElse(Nil)

  /** [[listingOf]] with the version its accepted row was read at, or the failure of a read it rests on: an accepted
   *  listing that could not be read is not an absent one, and judged against the archive's copy in its place, a scrape
   *  the guards held back from it would replace it. */
  private def known(cinema: Cinema): Try[Versioned[Seq[CinemaMovie]]] =
    accepted.readVersioned(cinema).flatMap { row =>
      row.value.flatMap(_.lastSuccess) match {
        case Some(scrape) => Success(Versioned(scrape.films, row.version))
        case None         => archive.read(cinema).map(copy => Versioned(copy.flatMap(_.lastSuccess).fold(Seq.empty[CinemaMovie])(_.films), row.version))
      }
    }

  /** What a landing of `cinema` decides over: the venue's listing and the ledger's entry, each with its version. */
  private def readFor(cinema: Cinema): Try[ListingLanding.Read] =
    known(cinema).map(listing => ListingLanding.Read(guards.read(cinema), listing.value, listing.version))

  /** `offer` landed in `cinema`'s documents, `at` and `now` read once by the caller whatever the retries. */
  def land(cinema: Cinema, offer: ListingIntake.Offer, at: Instant, now: LocalDateTime): ScrapeLanding.Landed = {
    val landed = ScrapeLanding.Landed.of(Try(GuardedWrite(ScrapeLanding.Attempts)(() => readFor(cinema).fold(failure => throw failure, identity))(
      read => Some(ListingLanding.of(cinema, read, offer, now, maxRejections, normalizer)))(
      (_, landing) => filed(cinema, at, landing))))
    report(cinema, landed)
    landed
  }

  /** What the venue is taken to publish after `landed`, when its scrape was filed: its accepted listing, or the archive's
   *  when the intake kept none of its own. Unrecorded, that is still the listing just read: read again only when the
   *  archive's own rules decided what landed. */
  def published(cinema: Cinema, landed: ScrapeLanding.Landed): Option[Seq[CinemaMovie]] =
    landed.filed.map(landing => if landing.listing.isDefined then listingOf(cinema) else landing.known)

  private def report(cinema: Cinema, landed: ScrapeLanding.Landed): Unit = landed match {
    case ScrapeLanding.Landed.Filed(landing) => landing.verdict.guarded.foreach(g => metrics.recordGuardVerdict(g.guard, g.verdict))
    case ScrapeLanding.Landed.Contended(attempts) =>
      logger.warn(s"Identity intake: ${cinema.displayName}'s documents moved under $attempts landings in a row — " +
        "its scrape is not filed; the next one is judged against what they hold now")
    case ScrapeLanding.Landed.Unread(cause) =>
      // Nothing decided, written or published: the venue's next scrape judges against what it holds.
      logger.warn(s"Identity intake: ${cinema.displayName}'s listing could not be read (${cause.getMessage}) — " +
        "leaving its scrape undecided")
  }

  /** `landing`'s writes, the listing first: whether both stand (a store's own failure is logged by it, and files
   *  nothing further: the next scrape decides again), `false` when a document moved since it was read. */
  private def filed(cinema: Cinema, at: Instant, landing: ListingLanding.Landing): Boolean =
    landing.listing.fold(VersionedWrite.Landed)(write =>
      accepted.replaceListingIf(write.expected, cinema, Cinema.cityOf(cinema), SuccessfulScrape(at, listingComplete = true, write.films))) match {
      case VersionedWrite.Moved  => false
      case VersionedWrite.Failed => true
      case VersionedWrite.Landed => landing.guard.forall(write => guards.putIf(cinema, write.expected, write.state) != VersionedWrite.Moved)
    }
}

object ScrapeLanding {
  /** How many times a landing reads and decides again when a document moved under it, before leaving the scrape to the next. */
  val Attempts = 5

  /** How a landing ended. */
  enum Landed {
    /** The scrape was judged and its writes stand. */
    case Filed(landing: ListingLanding.Landing)
    /** A document kept moving under every attempt: nothing of the scrape is filed. */
    case Contended(attempts: Int)
    /** The venue's documents could not be read: nothing decided. */
    case Unread(cause: Throwable)

    def filed: Option[ListingLanding.Landing] = this match {
      case Filed(landing) => Some(landing)
      case _              => None
    }

    /** Was the venue's scrape judged (or its documents moved meanwhile): its row is to be read again. */
    def decided: Boolean = this match {
      case Unread(_) => false
      case _         => true
    }
  }

  object Landed {
    /** From the retried read, decide, write's end. */
    def of(result: Try[GuardedWrite[ListingLanding.Landing]]): Landed = result match {
      case Failure(cause)                                  => Unread(cause)
      case Success(GuardedWrite.Landed(landing))           => Filed(landing)
      case Success(GuardedWrite.ChangedUnderYou(attempts)) => Contended(attempts)
      case Success(GuardedWrite.Unneeded)                  => Unread(new IllegalStateException("a landing always decides"))
    }
  }
}
