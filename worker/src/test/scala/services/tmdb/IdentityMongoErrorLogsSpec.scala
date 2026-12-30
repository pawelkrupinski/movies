package services.tmdb

import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The identity stores in `services.tmdb` against a Mongo that refuses at once (port 1): each failed write or index is
 *  logged at ERROR, the line infra's WorkerErrorLogRate counts, so someone reads its text and acts on it. */
class IdentityMongoErrorLogsSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {
  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  private def database = client.getDatabase("unreachable")
  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  "an identity history append the store refuses" should "be logged at ERROR with the entries it lost, and its indexes with the ones not made" in {
    val history = new MongoIdentityHistory(database, new _root_.tools.TtlIndexMismatches)
    val lines   = _root_.tools.LogCapture.errors(classOf[MongoIdentityHistory].getName)(
      history.append(Seq(HistoryEntry(HistoryEntry.Failure, "u1", 1L, None, None, "b1", Some("http 429")))))
    thePoint {
      lines.count(_.startsWith("identity_history: index ")) shouldBe 2
      lines.count(_.startsWith("identity_history: 1 entr(ies) not kept: ")) shouldBe 1
    }
  }

  "the retained listings' index the store cannot make" should "be logged at ERROR, the reads still answering" in {
    val lines = _root_.tools.LogCapture.errors(classOf[MongoRetainedListingStore].getName)(new MongoRetainedListingStore(database).ensureIndex())
    thePoint {
      lines should have size 1
      lines.head should startWith("""identity_retained: index {"expiredAt": 1, "updatedAt": 1} not made: """)
    }
  }
}
