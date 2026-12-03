package services.closure

import java.time.{Clock, Instant}

import play.api.Logging
import services.scrapes.VenueClosure
import services.scrapes.VenueClosure.{SourceDrop, Verdict}

/**
 * Runs every rostered venue through [[VenueClosure]] once a day.
 *
 *  - A venue newly CLOSED — its sources dropped it and the venue itself shows it has
 *    closed — is paged ONCE with its evidence and, when it sits in a data-driven roster,
 *    handed to [[RetirementDispatch]], which opens the PR that removes it ([[ClosureRetirement]]). One still on the
 *    roster [[RaisedClosures.RetirementOverdue]] after that is paged and handed over again.
 *  - A venue newly SOURCE-DROPPED — its sources dropped it but nothing shows the venue
 *    closed — is paged ONCE as a coverage gap that needs a new source, and kept on the
 *    ledger, which /uptime lists. It is never retired. When the gone-venue alert has already
 *    paged that same page-gone spell ([[ClosureCandidate.pagedWhenGone]],
 *    `GoneUpstream.pagedAsGone`), the gap is recorded but not paged: one cause, one page.
 *  - A raised venue that shows life again is withdrawn and paged; one that has left the
 *    roster (the PR merged) is forgotten quietly.
 *
 * Reads the archive through [[ClosureDrops]]. An incomplete read changes nothing — a venue the read never
 * reached is not a venue with no evidence. The venue checks ([[VenueChecks]]) run only
 * for the few venues whose sources dropped them.
 */
class ClosureSweep(candidates: () => Seq[ClosureCandidate], drops: ClosureDrops, checks: VenueChecks, ledger: ClosureLedger,
                   sendAlert: String => Unit, retirement: ClosureRetirement, clock: Clock)
  extends Logging {

  /** Judge every candidate from the scrape archive: [[tools.TickRun.Incomplete]] when the archive could not be read
   *  in full (nothing judged). */
  def sweep(): tools.TickRun = {
    val now    = clock.instant()
    val byName = candidates().map(c => c.name -> c).toMap
    drops.read(byName, now).fold(skipped())(read => settled(byName, read, now))
  }

  private def skipped(): tools.TickRun = {
    logger.warn("Closure sweep skipped: the scrape archive could not be read in full.")
    tools.TickRun.Incomplete
  }

  private def settled(byName: Map[String, ClosureCandidate], read: (Map[String, Either[String, SourceDrop]], Set[String]),
                      now: Instant): tools.TickRun = {
    settle(byName, read._1, read._2, now)
    tools.TickRun.Completed
  }

  /** `pagedGone`: the venues whose current page-gone spell the gone-venue alert has already paged. */
  private def settle(byName: Map[String, ClosureCandidate], drops: Map[String, Either[String, SourceDrop]], pagedGone: Set[String],
                     now: Instant): Unit = {
    val raised = RaisedClosures.of(ledger, now)
    (raised.names -- byName.keySet).foreach(ledger.withdraw)
    val verdicts = byName.map((name, candidate) =>
      name -> VenueClosure.judge(drops.getOrElse(name, Left("no scrape on record")), checks.signals(candidate, _)))
    retirement.retire(verdicts.toSeq.flatMap((name, verdict) =>
      ruled(name, verdict, raised, pagedGone).map((drop, signals) => (byName(name), drop, signals))), raised)
  }

  /** Carry out one venue's [[ClosureRuling]]: withdraw it, record (and page) a coverage gap, or hand back the evidence
   *  of a closure to retire. */
  private def ruled(name: String, verdict: Verdict, raised: RaisedClosures,
                    pagedGone: Set[String]): Option[(SourceDrop, Seq[VenueClosure.VenueSignal])] =
    ClosureRuling.of(name, verdict, raised, pagedGone) match {
      case ClosureRuling.Withdraw(page) =>
        ledger.withdraw(name)
        sendAlert(page)
        None
      case ClosureRuling.RecordGap(page, line) =>
        page.foreach(sendAlert)
        ledger.sourceDropped(name, raised.now, line)
        None
      case ClosureRuling.Retire(drop, signals) => Some((drop, signals))
      case ClosureRuling.Keep                  => None
    }
}
