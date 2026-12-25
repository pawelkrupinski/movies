package services.tasks

import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `MongoChunkScrapeStore` against a Mongo it cannot reach (port 1 refuses; ~200ms per op).
 *  Every read must THROW: its empty answer was acted on — a reduce published an empty
 *  listing from chunks it never read, then completed the run and deleted them. */
class MongoChunkScrapeStoreUnreachableSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  private val store  = new MongoChunkScrapeStore(Some(client.getDatabase("unreachable")))

  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  "MongoChunkScrapeStore" should "throw, not answer 'nothing stored', when its reads cannot reach Mongo" in {
    an[Exception] should be thrownBy store.activeRun("Kino X")
    an[Exception] should be thrownBy store.storedKeys("Kino X", ChunkRunId("run-1"))
    an[Exception] should be thrownBy store.loadChunks("Kino X", ChunkRunId("run-1"))
    an[Exception] should be thrownBy store.activeRuns()
  }

  // Logged and dropped, a lost INCOMPLETE marker let the run reduce as a whole listing and prune.
  it should "throw when a chunk's write cannot reach Mongo, so the chunk task retries" in {
    an[Exception] should be thrownBy store.storeChunk("Kino X", ChunkRunId("run-1"), "2026-10-01", StoredChunk("[]", complete = true), java.time.Instant.EPOCH)
  }

  // Swallowed, a run doc whose delete failed stayed active after its reduce: the venue could not be planned again
  // until the run's deadline, which then reduced a run with nothing stored.
  it should "throw when completing a run cannot reach Mongo, so the reduce retries" in {
    an[Exception] should be thrownBy store.completeRun("Kino X", ChunkRunId("run-1"))
  }
}
