package services.identity.vocabulary

import java.time.LocalDateTime

import models.{Cinema, CinemaMovie}
import services.movies.ScrapeGuardState
import services.titles.TitleNormalizer
import tools.Versioned

/**
 * A scrape's landing as VALUES (compute, then commit): what the intake read of a venue, and the writes its decision owes,
 * each carrying the version it was decided over -- the stores execute them only while their documents are still there
 * ([[tools.VersionedWrite]]), and a landing that finds one moved reads and decides again.
 */
object ListingLanding {

  /** What one landing read: the venue's guard ledger entry (`None`: it could not be read), the listing it is taken to
   *  publish (`known`), and the version its accepted row was read at (0: none). */
  final case class Read(guard: Option[Versioned[ScrapeGuardState]], known: Seq[CinemaMovie], acceptedVersion: Long) {
    /** The state the scrape is judged against: an unreadable ledger is judged as fresh. */
    def judged: ScrapeGuardState = guard.fold(ScrapeGuardState.Fresh)(_.value)
  }

  /** The accepted listing to file, expecting its row at `expected`. */
  final case class ListingWrite(expected: Long, films: Seq[CinemaMovie])

  /** The guards' state to file, expecting the ledger entry at `expected`. */
  final case class GuardWrite(expected: Long, state: ScrapeGuardState)

  /** The verdict over `known`, and the writes it owes. */
  final case class Landing(known: Seq[CinemaMovie], verdict: ListingIntake.Verdict, listing: Option[ListingWrite], guard: Option[GuardWrite])

  /** [[ListingIntake.decide]] over what a landing read, and the writes that follow. A listing is filed unless the scrape
   *  was kept or changed nothing; the guards' state only when it was read (an unreadable ledger's state is never written
   *  back over it) and moved. */
  def of(cinema: Cinema, read: Read, scraped: ListingIntake.Offer, now: LocalDateTime, maxRejections: Int, normalizer: TitleNormalizer): Landing = {
    val verdict = ListingIntake.decide(cinema, read.known, scraped, read.judged, now, maxRejections, normalizer)
    Landing(read.known, verdict,
      listing = Option.when(verdict.outcome != ListingIntake.Outcome.Kept && verdict.accepted != read.known)(ListingWrite(read.acceptedVersion, verdict.accepted)),
      guard   = read.guard.filter(_ => verdict.guard != read.judged).map(stored => GuardWrite(stored.version, verdict.guard)))
  }
}
