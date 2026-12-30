package services.identitymodel

import models.ListingKey
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{IncrementalResolver, InMemoryIdentityModelStore, ListingRetention, NoFilmLookups, IdentityCalibration}
import services.identity.ListingRetention.Departed
import services.identity.measures.Listing
import services.identitymodel.ListingFixtures.*
import services.tmdb.RetainedListingStore
import ratchets.testsupport.ThePoint.thePoint

/** The kept listings' bookkeeping over a store that records what it was asked: what a take-up reads and writes, and
 *  what a drain writes only when a departure moved. */
class ListingRetainerSpec extends AnyFlatSpec with Matchers {
  /** A store holding `rows` that records every call; `failWrites` makes each write throw. */
  private final class Recording(rows: Option[Seq[Departed]], failReads: Boolean = false, failWrites: Boolean = false) extends RetainedListingStore {
    var calls = Seq.empty[String]
    var replaced = Seq.empty[Departed]
    def read(): Option[Seq[Departed]] = { calls :+= "read"; if failReads then throw new RuntimeException("boom") else rows }
    def update(departed: Seq[Departed], released: Iterable[ListingKey], at: Long): Unit = { calls :+= "update"; if failWrites then throw new RuntimeException("boom") }
    def replace(departed: Seq[Departed], at: Long): Unit = { calls :+= "replace"; replaced = departed; if failWrites then throw new RuntimeException("boom") }
    def delete(keys: Iterable[ListingKey]): Unit = { calls :+= "delete"; if failWrites then throw new RuntimeException("boom") }
  }
  private def retainerOver(store: RetainedListingStore): ListingRetainer =
    ListingRetainer.of(ListingRetainer.Settings(store, window = window), normalizer, IdentityModelMetrics.Silent)

  "a store read" should "be written when anything was read, never written when nothing was" in {
    (ListingRetainer.StoreRead.of(Some(Nil)), ListingRetainer.StoreRead.of(None)) shouldBe
      (ListingRetainer.StoreRead.Written, ListingRetainer.StoreRead.NeverWritten)
  }

  "a take-up of a written store" should "rewrite it for a listing departed before departures were dated, whatever else it holds" in {
    val stored = Seq(Departed(listing(1), daysAgo(2)), Departed(listing(2), ListingRetention.Unknown))
    val resumed = ListingRetainer.resumption(ListingRetainer.StoreRead.Written, stored, Nil, now, window)
    thePoint {
      resumed.live shouldBe Seq(Departed(listing(1), daysAgo(2)), Departed(listing(2), now))
      resumed.rewrite shouldBe true
    }
  }

  "a take-up with nothing billed" should "resume nothing, read nothing and write nothing" in {
    val store  = new Recording(Some(Seq(Departed(listing(1), daysAgo(9)))))
    val kept   = retainerOver(store).resumed(Nil, now)
    thePoint {
      kept shouldBe Nil
      store.calls shouldBe Nil
    }
  }

  "a take-up over an unreadable store" should "resume none" in {
    val store  = new Recording(None, failReads = true)
    retainerOver(store).resumed(Seq(listing(1)), now) shouldBe Nil
  }

  "a take-up that finds the store as it should be" should "write nothing back" in {
    val store = new Recording(Some(Seq(Departed(listing(1), daysAgo(2)))))
    retainerOver(store).resumed(Seq(listing(3)), now)
    store.calls shouldBe Seq("read")
  }

  "a take-up whose rewrite fails" should "carry on" in {
    val store  = new Recording(None, failWrites = true)
    retainerOver(store).resumed(Seq(listing(3)), now)
    store.calls shouldBe Seq("read", "replace")
  }

  // WorkerErrorLogRate counts this line: departed listings the store did not keep are gone after the next restart.
  "a write of the departed listings that fails" should "be logged at ERROR with its cause" in {
    val store = new Recording(None, failWrites = true)
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[ListingRetainer].getName)(retainerOver(store).resumed(Seq(listing(3)), now))
    thePoint {
      lines shouldBe Seq("identity model: the departed listings could not be written: java.lang.RuntimeException: boom")
    }
  }

  "a drain that bills only listings never departed" should "write nothing to the store" in {
    val store  = new Recording(Some(Nil))
    val engine = new IncrementalResolver(NoFilmLookups, normalizer, IdentityCalibration.resolver, store = new InMemoryIdentityModelStore)
    val (seen, gone) = retainerOver(store).retaining(engine, Seq(listing(1), listing(2)), Nil, now)
    thePoint {
      (seen, gone) shouldBe (Seq(listing(1), listing(2)), Nil)
      store.calls shouldBe Nil
    }
  }

  "the kept set of a drain with nothing departed or kept" should "let the leaving keys go without reading the model's listings" in {
    val retainer = retainerOver(new Recording(Some(Nil)))
    val seen     = ListingRetainer.Seen.of(Seq(listing(1)))
    def unread: Iterator[Listing] = throw new IllegalStateException("the model's listings were read")
    retainer.rekept(unread, Nil, Set.empty, seen, Set(listing(2).key), now) shouldBe ListingRetainer.Rekept(Nil, Seq(listing(2).key), Set.empty)
    retainer.rekept(Iterator.empty, Nil, Set(listing(4).key), seen, Set(listing(2).key), now).dropped.toSet shouldBe Set(listing(2).key, listing(4).key)
  }

  "a take-up of a store never written" should "date the departed listings the history last held now, and write them" in {
    val store    = new Recording(None)
    val retainer = ListingRetainer.of(ListingRetainer.Settings(store, heldBefore = () => Seq(listing(1)), window = window), normalizer, IdentityModelMetrics.Silent)
    retainer.resumed(Seq(listing(2)), now)
    thePoint {
      store.calls shouldBe Seq("read", "replace")
      store.replaced shouldBe Seq(Departed(listing(1), now))
    }
  }
}
