package services.closure

import scala.util.{Failure, Success, Try}

import services.scrapes.VenueClosure.{SourceDrop, VenueSignal}

/** The closed venues a sweep found, retired: a venue in a data-driven roster handed to [[RetirementDispatch]] (one
 *  request per roster directory), one off the roster -- or with no dispatch wired -- recorded and paged to be retired
 *  by hand. */
final class ClosureRetirement(ledger: ClosureLedger, sendAlert: String => Unit, dispatch: Option[RetirementDispatch],
                              checks: VenueChecks) {

  def retire(closed: Seq[(ClosureCandidate, SourceDrop, Seq[VenueSignal])], raised: RaisedClosures): Unit = {
    val plan = ClosureRetirement.planOf(closed.map(asked))
    plan.byHand.foreach(retireByHand(_, _, raised))
    plan.requests.foreach(requestRetirement(_, _, raised))
  }

  /** A closed venue with its evidence and the retirement request its checks make for it (none: off the roster, or no dispatch). */
  private def asked(closed: (ClosureCandidate, SourceDrop, Seq[VenueSignal])): (ClosureCandidate, String, Option[RetirementRequest]) = {
    val (candidate, drop, signals) = closed
    val evidence = ClosureEvidence.line(drop, signals)
    (candidate, evidence, dispatch.flatMap(_ => checks.retirement(candidate, drop, evidence)))
  }

  /** A closed venue no retirement can be requested for (off the roster, or no dispatch wired): page it, then record it
   *  -- recorded first, a page that failed was never sent again. */
  private def retireByHand(candidate: ClosureCandidate, line: String, raised: RaisedClosures): Unit = {
    sendAlert(s"${raised.closedLead(candidate.name)} — retire by hand. $line")
    ledger.closed(candidate.name, raised.now, line)
  }

  /** Ask for one roster directory's closed venues to be retired, in one request: paged, then recorded, once asked (a
   *  page that fails leaves the rest unrecorded, asked and paged again on the next sweep), or paged as failed, to be
   *  asked again on the next sweep. */
  private def requestRetirement(directory: RosterDirectory, requests: Seq[RetirementRequest], raised: RaisedClosures): Unit = {
    // requests are only made where a dispatch is wired (`dispatch.flatMap` above), so there is always one here
    dispatch.foreach { wired =>
      Try(wired.request(directory, requests)) match {
        case Failure(e) =>
          sendAlert(s"🪦 ${requests.map(_.name).mkString(", ")} look closed, but the retirement request failed (${e.getMessage}); retrying tomorrow.")
        case Success(_) =>
          requests.foreach { request =>
            sendAlert(ClosureRetirement.requestedPage(request, raised))
            ledger.closed(request.name, raised.now, request.evidence)
          }
      }
    }
  }
}

object ClosureRetirement {
  /** Where each closed venue goes: paged to be retired by hand (no request could be made), or asked for per roster directory. */
  final case class Plan(byHand: Seq[(ClosureCandidate, String)], requests: Map[RosterDirectory, Seq[RetirementRequest]])

  /** PURE: the `asked` venues (candidate, evidence, the request made for it if any) split by hand / by directory. */
  def planOf(asked: Seq[(ClosureCandidate, String, Option[RetirementRequest])]): Plan =
    Plan(
      byHand   = asked.collect { case (candidate, evidence, None) => (candidate, evidence) },
      requests = asked.flatMap(_._3).groupBy(_.directory))

  /** The page for a venue whose retirement was just requested; a request for one still overdue says so. */
  def requestedPage(request: RetirementRequest, raised: RaisedClosures): String = {
    val requested =
      if raised.overdue(request.name) then "retirement PR requested again (close any older one still open)" else "retirement PR requested"
    s"${raised.closedLead(request.name)} — $requested. ${request.evidence}"
  }
}
