package services.movies

import org.bson.{BsonDocument, BsonInt32}
import org.mongodb.scala.MongoClient
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ReadOutcome

import scala.concurrent.Await

/** A change stream's saved position with no server to reach: dropped with a warning, never failing the stream. */
class MongoResumeTokenStoreUnreachableSpec extends AnyFlatSpec with Matchers {

  private val stream = ChangeStreamId("movies")
  private def token(position: Int) = new BsonDocument("_data", new BsonInt32(position))

  "A position that cannot be saved or cleared" should "be dropped, the stream carrying on" in {
    val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
    try {
      val store = new MongoResumeTokenStore(client.getDatabase("unreachable"))
      val last  = store.save(stream, token(1), ResumeTokenSave.Now)
      Await.result(last, _root_.tools.SpecTimeouts.Io) shouldBe ()
      noException should be thrownBy store.clear(stream, last)
      store.load(stream) shouldBe a[ReadOutcome.Failed]
    } finally client.close()
  }
}
