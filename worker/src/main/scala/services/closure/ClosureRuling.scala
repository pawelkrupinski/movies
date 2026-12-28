package services.closure

import services.scrapes.VenueClosure
import services.scrapes.VenueClosure.{SourceDrop, Verdict}

/** What a sweep does with one venue's [[Verdict]], given what the ledger already holds for it: a value, carried out by
 *  [[ClosureSweep]]. */
enum ClosureRuling {
  /** Take the venue off the ledger, paging `page`: a closure or a coverage gap it is listed again past. */
  case Withdraw(page: String)
  /** Record a new coverage gap with its evidence `line`, paging `page` when there is news to tell. */
  case RecordGap(page: Option[String], line: String)
  /** Hand the closure's evidence to the retirement: a new closure, or one whose retirement is overdue. */
  case Retire(drop: SourceDrop, signals: Seq[VenueClosure.VenueSignal])
  /** Nothing changed. */
  case Keep
}

object ClosureRuling {
  /** `pagedGone`: the venues whose current page-gone spell the gone-venue alert has already paged. */
  def of(name: String, verdict: Verdict, raised: RaisedClosures, pagedGone: Set[String]): ClosureRuling =
    verdict match {
      case Verdict.Listed(why) if raised.closed(name) =>
        Withdraw(s"↩️ $name no longer looks closed ($why): its retirement is withdrawn. Close its retirement PR if one is open.")
      case Verdict.Listed(why) if raised.sourceDropped(name) =>
        Withdraw(s"↩️ $name is listed again ($why): its coverage gap has closed.")
      case Verdict.SourceDropped(drop, signals) if !raised.sourceDropped(name) =>
        val line = ClosureEvidence.line(drop, signals)
        RecordGap(gapPage(name, line, wasClosed = raised.closed(name), pagedGone), line)
      case Verdict.Closed(drop, signals) if !raised.closed(name) || raised.overdue(name) =>
        Retire(drop, signals)
      case _ => Keep
    }

  /** The page for a venue its sources dropped but nothing shows closed -- none when the gone-venue alert already paged
   *  this 404 and there is no withdrawn closure to tell, which is news it never said. */
  private def gapPage(name: String, line: String, wasClosed: Boolean, pagedGone: Set[String]): Option[String] =
    Option.when(wasClosed || !pagedGone(name)) {
      val opening =
        if wasClosed then s"↩️ $name no longer looks closed: its retirement is withdrawn (close its PR if one is open). It"
        else s"📡 $name"
      s"$opening is dropped by its sources but not shown closed — a coverage gap that needs a new source. $line"
    }
}
