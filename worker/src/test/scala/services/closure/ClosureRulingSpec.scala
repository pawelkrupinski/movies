package services.closure

import java.time.Instant
import java.time.temporal.ChronoUnit.DAYS

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.scrapes.VenueClosure.{FallbackEvidence, SourceDrop, Verdict, VenueSignal}

/** What a sweep does with one venue's verdict against the ledger: a value, no ledger or pager involved. */
class ClosureRulingSpec extends AnyFlatSpec with Matchers {

  private val now     = Instant.parse("2026-09-27T09:00:00Z")
  private val drop    = SourceDrop(now.minus(20, DAYS), "HTTP 404", now, None, FallbackEvidence.NoFallback)
  private val signals = Seq(VenueSignal.Closure("own site answered HTTP 404"))
  private val line    = ClosureEvidence.line(drop, signals)

  private def raised(entries: (String, LedgerEntry)*) = RaisedClosures(entries.toMap, now)
  private def closedAgo(days: Long)  = LedgerEntry(LedgerKind.Closed, now.minus(days, DAYS), "evidence")
  private val gap                    = LedgerEntry(LedgerKind.SourceDropped, now.minus(3, DAYS), "evidence")

  "a listed venue" should "withdraw a raised closure and a raised coverage gap, and keep an unraised one" in {
    ClosureRuling.of("Kino", Verdict.Listed("listed today"), raised("Kino" -> closedAgo(1)), Set.empty) shouldBe
      ClosureRuling.Withdraw("↩️ Kino no longer looks closed (listed today): its retirement is withdrawn. Close its retirement PR if one is open.")
    ClosureRuling.of("Kino", Verdict.Listed("listed today"), raised("Kino" -> gap), Set.empty) shouldBe
      ClosureRuling.Withdraw("↩️ Kino is listed again (listed today): its coverage gap has closed.")
    ClosureRuling.of("Kino", Verdict.Listed("listed today"), raised(), Set.empty) shouldBe ClosureRuling.Keep
  }

  "a newly source-dropped venue" should "be recorded and paged, unless the gone alert already paged it" in {
    ClosureRuling.of("Kino", Verdict.SourceDropped(drop, signals), raised(), Set.empty) shouldBe
      ClosureRuling.RecordGap(Some(s"📡 Kino is dropped by its sources but not shown closed — a coverage gap that needs a new source. $line"), line)
    ClosureRuling.of("Kino", Verdict.SourceDropped(drop, signals), raised(), Set("Kino")) shouldBe ClosureRuling.RecordGap(None, line)
  }

  it should "page the withdrawn closure even when the gone alert paged the 404" in {
    ClosureRuling.of("Kino", Verdict.SourceDropped(drop, signals), raised("Kino" -> closedAgo(1)), Set("Kino")) match {
      case ClosureRuling.RecordGap(Some(page), `line`) => page should startWith("↩️ Kino no longer looks closed: its retirement is withdrawn")
      case other                                       => fail(s"expected a paged gap, got $other")
    }
  }

  it should "keep a coverage gap already on the ledger" in {
    ClosureRuling.of("Kino", Verdict.SourceDropped(drop, signals), raised("Kino" -> gap), Set.empty) shouldBe ClosureRuling.Keep
  }

  "a closed venue" should "be retired when new or overdue, and kept while its retirement is pending" in {
    ClosureRuling.of("Kino", Verdict.Closed(drop, signals), raised(), Set.empty) shouldBe ClosureRuling.Retire(drop, signals)
    ClosureRuling.of("Kino", Verdict.Closed(drop, signals), raised("Kino" -> closedAgo(14)), Set.empty) shouldBe ClosureRuling.Retire(drop, signals)
    ClosureRuling.of("Kino", Verdict.Closed(drop, signals), raised("Kino" -> closedAgo(13)), Set.empty) shouldBe ClosureRuling.Keep
  }
}
