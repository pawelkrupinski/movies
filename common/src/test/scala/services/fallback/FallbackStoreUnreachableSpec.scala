package services.fallback

import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A store over a Mongo that cannot be reached (port 1 refuses; the short selection timeout keeps the read to ~200 ms) does not
 *  answer "no state" for a venue: the fallback state is unknown, and a caller deciding on it must be told so. */
class FallbackStoreUnreachableSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")

  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  "MongoFallbackStore.get" should "refuse to answer while its collection has never been read" in {
    val store = new MongoFallbackStore(Some(client.getDatabase("unreachable")), new tools.Stopwatch(() => 0L))

    val refused = the[IllegalStateException] thrownBy store.get("Kino X")

    refused.getMessage shouldBe s"${MongoFallbackStore.CollectionName} could not be read — fallback state unknown"
  }
}
