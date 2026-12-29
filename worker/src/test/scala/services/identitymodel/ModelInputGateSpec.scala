package services.identitymodel

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.ListingReadiness
import services.identity.measures.Listing
import services.identity.vocabulary.Question
import services.identitymodel.ListingFixtures.listing
import services.tmdb.PendingListingStore
import services.tmdb.PendingListingStore.Pending
import ratchets.testsupport.ThePoint.thePoint

/** What a take-up of the input gate tells its metrics and its store: the held rows read back, one resumed. */
class ModelInputGateSpec extends AnyFlatSpec with Matchers {
  private val questions = Seq(4, 3, 2, 1).map(n => Question.Record(TmdbId(n)))

  /** Readiness that awaits `questions` of every listing, and records what it was asked. */
  private final class Awaiting(waits: Set[Question]) extends ListingReadiness {
    var asked = Seq.empty[(Listing, Set[Question])]
    def awaiting(listing: Listing): Set[Question] = waits
    def ask(listing: Listing, questions: Set[Question]): Unit = asked :+= (listing -> questions)
  }

  /** A store of `rows` that counts its updates, or whose read fails. */
  private final class CountingStore(rows: Seq[Pending], failRead: Boolean = false) extends PendingListingStore {
    var updates = Seq.empty[(Seq[Pending], Seq[models.ListingKey])]
    def read(): Seq[Pending] = if failRead then throw new RuntimeException("store down") else rows
    def update(pending: Seq[Pending], released: Iterable[models.ListingKey]): Unit = updates :+= (pending -> released.toSeq)
  }

  "a take-up over no held rows" should "tell nothing was promoted and write nothing" in {
    val store   = new CountingStore(Nil)
    val metrics = new GateReports
    val present = Seq(listing(1), listing(2))
    val taken   = new ModelInputGate(ListingReadiness.Always, store, metrics).resume(present, now = 5000L)
    thePoint {
      taken shouldBe present
      (store.updates, metrics.promotions, metrics.bounds) shouldBe (Nil, Nil, Nil)
      metrics.heldReports.last shouldBe (0 -> 0.0)
    }
  }

  "a take-up over an unreadable store" should "hold nothing back" in {
    val store   = new CountingStore(Nil, failRead = true)
    val present = Seq(listing(1))
    new ModelInputGate(new Awaiting(questions.toSet), store, new GateReports).resume(present, now = 0L) shouldBe present
  }

  "a take-up past the bound" should "take a row still waiting in at once and count its wait as bounded, not promoted" in {
    val store   = new CountingStore(Seq(Pending(listing(1).key, None, 0L)))
    val metrics = new GateReports
    val gate    = new ModelInputGate(new Awaiting(questions.toSet), store, metrics, java.time.Duration.ofMinutes(1))
    gate.resume(Seq(listing(1)), now = 61000L) shouldBe Seq(listing(1))
    thePoint {
      metrics.bounds shouldBe Seq(Seq(61.0))
      metrics.promotions shouldBe Nil
      store.updates.map(_._2) shouldBe Seq(Seq(listing(1).key))
    }
  }

  "a take-up of a row still waiting" should "hold it again, ask its questions again and keep the stored version meanwhile" in {
    val waits = new Awaiting(Set(questions.head))
    val store = new CountingStore(Seq(Pending(listing(1).key, Some(listing(2)), 0L)))
    val gate  = new ModelInputGate(waits, store, new GateReports)
    gate.resume(Seq(listing(1)), now = 1000L) shouldBe Seq(listing(2))
    thePoint {
      waits.asked shouldBe Seq(listing(1) -> Set(questions.head))
      gate.heldVersions shouldBe Seq(listing(1))
    }
  }

  "a gate given no metrics" should "take a listing up all the same" in {
    new ModelInputGate(ListingReadiness.Always, new CountingStore(Nil)).resume(Seq(listing(1)), now = 0L) shouldBe Seq(listing(1))
  }
}
