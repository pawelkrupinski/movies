package tools

import org.bson.{BsonDocument, BsonInt32, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `uniqueBy`'s refusal in `insertAll` holds when batches race: of two batches that clash, one lands whole. */
class InMemoryStoreDocumentsUniqueSpec extends AnyFlatSpec with Matchers {
  private def doc(id: String, counter: Int) = new BsonDocument("_id", new BsonString(id)).append("counter", new BsonInt32(counter))

  "insertAll" should "refuse a document whose unique field another holds" in {
    val store = InMemoryStoreDocuments.uniqueBy("counter")
    store.insertAll(Seq(doc("a", 1))) shouldBe 1
    store.insertAll(Seq(doc("b", 1), doc("c", 2))) shouldBe 1
  }

  it should "let exactly one of two racing clashing batches land, however many rounds" in {
    (1 to 300).foreach { round =>
      val store = InMemoryStoreDocuments.uniqueBy("counter")
      val start = new java.util.concurrent.CyclicBarrier(2)
      val landed = new java.util.concurrent.atomic.AtomicInteger()
      // A raw thread: the case races or blocks this thread against the test's own, and needs its handle (join, state, interrupt).
      val threads = Seq("x", "y").map(id => Thread.ofPlatform().unstarted(() => { start.await(); landed.addAndGet(store.insertAll(Seq(doc(id, round)))); () }))
      threads.foreach(_.start()); threads.foreach(_.join())
      withClue(s"round $round: ")(landed.get shouldBe 1)
    }
  }
}
