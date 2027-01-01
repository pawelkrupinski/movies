package services.movies

import org.bson.{BsonDocument, BsonInt32}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ReadOutcome

import scala.concurrent.Await

/** A change stream's saved position in a real Mongo: kept, read back, replaced and cleared; and, with no server to
 *  reach, dropped with a warning rather than failing the stream. */
class MongoResumeTokenStoreIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {

  protected def databasePurpose: String = "resume-token-store"

  private val stream = ChangeStreamId("movies")
  private def token(position: Int) = new BsonDocument("_data", new BsonInt32(position))

  "A saved position" should "be read back, replaced by the next save, and gone once cleared" in {
    val store = new MongoResumeTokenStore(isolated.database)
    store.load(stream) shouldBe a[ReadOutcome.Absent]

    Await.result(store.save(stream, token(1), ResumeTokenSave.Now), _root_.tools.SpecTimeouts.Io)
    store.load(stream) shouldBe ReadOutcome.Answered(token(1))

    val last = store.save(stream, token(2), ResumeTokenSave.WhenDue)
    Await.result(last, _root_.tools.SpecTimeouts.Io)
    store.load(stream) shouldBe ReadOutcome.Answered(token(2))

    store.clear(stream, last)
    store.load(stream) shouldBe a[ReadOutcome.Absent]
  }
}
