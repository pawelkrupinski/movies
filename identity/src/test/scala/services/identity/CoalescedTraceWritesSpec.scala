package services.identity

import services.identity.vocabulary.RuleId
import tools.SpecTimeouts

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.ListingKey

import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.collection.mutable
import scala.util.Random
import tools.ThePoint.thePoint

/** A trace store's writer, slow while the model keeps updating: what waits is one hand-over per family, never one per
 *  update — and what lands is what writing every hand-over in turn would have left. */
class CoalescedTraceWritesSpec extends AnyFlatSpec with Matchers {

  private def writerThread() = tools.ThreadPools.Unmanaged.singleThreadExecutor("identity-traces", CoalescedTraceWrites.Queued)

  private def trace(listing: Int, family: String, rule: String) =
    ListingTrace(ListingKey.Published("Kino Muza", s"Film $listing", None, Nil), StoredFamilyId(family), None, "OwnMatch", Seq(RuleId(rule)), None)

  /** Writes into `held` as `identity_traces` does: drop the removed families' documents, then upsert by listing. */
  private final class Collection {
    val held = mutable.LinkedHashMap.empty[ListingKey, ListingTrace]
    private val serial = new tools.concurrent.SerialRunner
    def write(removed: Set[StoredFamilyId], added: Iterator[ListingTrace]): Unit = serial.run {
      held.filterInPlace((_, t) => !removed(t.family)); added.foreach(t => held(t.listing) = t)
    }
  }

  "a slow store's pending writes" should "hold one hand-over per family, however many updates re-resolve it" in {
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val collection = new Collection
    val writes = new CoalescedTraceWrites((removed, added) => { started.countDown(); release.await(); collection.write(removed, added) },
      (_, e) => throw e, writerThread())
    writes.replace(Set.empty, FamilyTraces.of(Seq(trace(0, "f0", "first"))))
    started.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    (1 to 1000).foreach { update =>
      val family = s"f${update % 10}"
      writes.replace(Set(StoredFamilyId(family)), FamilyTraces.of(Seq(trace(update % 10, family, s"update $update"))))
    }
    withClue("hand-overs waiting behind the blocked write: ")(writes.waiting shouldBe 10)
    release.countDown()
    writes.flush()
    thePoint {
      collection.held.values.map(t => t.family -> t.rules).toMap shouldBe (991 to 1000).map(u => StoredFamilyId(s"f${u % 10}") -> Seq(RuleId(s"update $u"))).toMap
    }
  }

  they should "land what writing every hand-over in turn would, whenever the writer catches up" in {
    thePoint {
      (1 to 40).foreach { seed =>
        val random     = new Random(seed)
        val coalesced  = new Collection
        val inTurn     = new Collection
        val writes     = new CoalescedTraceWrites((removed, added) => { Thread.sleep(seed % 2L); coalesced.write(removed, added) },
          (_, e) => throw e, writerThread())
        (1 to 60).foreach { update =>
          val added   = Seq.fill(random.nextInt(3))(random.nextInt(8)).distinct.map { family =>
            val traces = (0 to random.nextInt(3)).map(i => trace(family * 10 + i, s"f$family", s"u$update"))
            FamilyTraces(StoredFamilyId(s"f$family"), () => traces)
          }
          // as the model hands them over: a family handed over again was re-resolved, so its earlier traces are removed
          val removed = Seq.fill(random.nextInt(3))(StoredFamilyId(s"f${random.nextInt(8)}")).toSet ++ added.map(_.family)
          writes.replace(removed, added)
          inTurn.write(removed, added.iterator.flatMap(_.build()))
          if (random.nextInt(10) == 0) writes.flush()
        }
        writes.flush()
        withClue(s"seed $seed: ")(coalesced.held.toMap shouldBe inTurn.held.toMap)
      }
    }
  }

  they should "be dropped on close, and nothing handed over after it be built or written" in {
    val release    = new CountDownLatch(1)
    val collection = new Collection
    val writes     = new CoalescedTraceWrites((removed, added) => { release.await(); collection.write(removed, added) }, (_, _) => (), writerThread())
    writes.replace(Set.empty, FamilyTraces.of(Seq(trace(0, "f0", "first"))))
    writes.replace(Set.empty, FamilyTraces.of(Seq(trace(1, "f1", "queued"))))
    writes.close()
    var built = false
    writes.replace(Set.empty, Seq(FamilyTraces(StoredFamilyId("f2"), () => { built = true; Nil })))
    release.countDown()
    writes.flush()
    thePoint {
      writes.waiting shouldBe 0
      built shouldBe false
      collection.held.values.map(_.family).toSet should not contain "f1"
    }
  }

  // The writer was interrupted at close and not waited for (the concurrency review's T3/E3): the store's connection,
  // closed right after, could still be written through. Its write ends only once close is waiting for it, so a close
  // that does not wait returns with the writer still alive.
  they should "be waited for at close: a write under way ended, when close returns" in {
    val started = new CountDownLatch(1)
    val unwind  = new java.util.concurrent.Semaphore(0)
    val ended   = new java.util.concurrent.atomic.AtomicBoolean(false)
    val writes  = new CoalescedTraceWrites((_, _) => {
      started.countDown()
      try new CountDownLatch(1).await() finally { unwind.acquireUninterruptibly(); ended.set(true) }
    }, (_, _) => (), writerThread())
    writes.replace(Set.empty, FamilyTraces.of(Seq(trace(0, "f0", "first"))))
    started.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
    val closer   = Thread.currentThread
    val returned = new java.util.concurrent.atomic.AtomicBoolean(false)
    // lets the interrupted write end once close waits for it -- or has returned without waiting
    java.util.concurrent.CompletableFuture.runAsync { () =>
      while (!returned.get && closer.getState != Thread.State.TIMED_WAITING) Thread.onSpinWait()
      unwind.release()
    }
    writes.close()
    val endedAtReturn = ended.get
    returned.set(true)
    thePoint {
      endedAtReturn shouldBe true
    }
  }
}
