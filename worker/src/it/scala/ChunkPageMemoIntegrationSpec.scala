package services.tasks

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The chunk-page memo on a real Mongo: what is remembered for a (cinema, chunk) is recalled for it,
 *  replaced by a later remember, and nothing is recalled for a chunk never remembered. */
class ChunkPageMemoIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {
  "MongoChunkPageMemo" should "recall the last entry remembered for a chunk, and none for another" in {
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "chunk-page-memo") { db =>
      val memo = new MongoChunkPageMemo(Some(db))
      val at   = tools.MongoTtlSpecClock.Pinned.instant()
      memo.recall("Odeon Norwich", "2026-10-02") shouldBe None
      memo.remember("Odeon Norwich", "2026-10-02", ChunkPageMemo.Entry("abc", "1", """[{"t":1}]"""), at)
      memo.remember("Odeon Norwich", "2026-10-02", ChunkPageMemo.Entry("def", "2", """[{"t":2}]"""), at)
      memo.recall("Odeon Norwich", "2026-10-02") shouldBe Some(ChunkPageMemo.Entry("def", "2", """[{"t":2}]"""))
      memo.recall("Odeon Norwich", "2026-10-03") shouldBe None
    }
  }

  // A memo row is a saving, never an input: a crash losing the last ~100 ms of them only re-parses those pages. Prod's
  // implicit default (w:majority, journaled) held each remember 100-2,700 ms on mongo-1 (2026-12-30 slow log: 2,240
  // writes over 100 ms in 19 h, 870 s waiting for the write concern), so it takes the bookkeeping concern.
  it should "write its rows with the bookkeeping write concern (w:1, j:false)" in {
    val concerns = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    withListener("chunk-page-memo-concern", tools.ListeningMongo.onStarted(event =>
      if event.getCommandName == "update" then { val _ = concerns.add(String.valueOf(event.getCommand.get("writeConcern"))) })) { db =>
      new MongoChunkPageMemo(Some(db)).remember("Odeon Norwich", "2026-10-02", ChunkPageMemo.Entry("abc", "1", "[]"),
        tools.MongoTtlSpecClock.Pinned.instant())
      concerns.toArray.toSeq.distinct shouldBe Seq("""{"w": 1, "j": false}""")
    }
  }
}
