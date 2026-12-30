package services.identity

import org.bson.{BsonDocument, BsonString}
import org.mongodb.scala.{Document, MongoClient}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** The ERROR lines of the identity module's Mongo stores, which `identity` itself cannot assert (its tests have no
 *  testkit): a document the store cannot read, and a trace write the Mongo behind it refuses. Each is what infra's
 *  WorkerErrorLogRate counts, so someone reads it and acts on its text. */
class IdentityStoreErrorLogsSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {
  private val unreachable = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  override protected def afterAll(): Unit = try unreachable.close() finally super.afterAll()

  "a pin document that does not decode" should "be ignored and logged at ERROR naming its id" in {
    val lines = _root_.tools.LogCapture.errorsThisThread(KeyedPinStore.getClass.getName.stripSuffix("$")) {
      KeyedPinStore.Codec.decode(Document("_id" -> "pin-1")) shouldBe None
    }
    thePoint {
      lines.map(_.takeWhile(_ != ';')) shouldBe Seq("identity_pins: undecodable pin Some(BsonString{value='pin-1'})")
    }
  }

  "a film-id counter entry that does not decode" should "be skipped and logged at ERROR, saying what was reserved" in {
    val skipped = new BsonDocument("_id", new BsonString("film-1"))
    val lines   = _root_.tools.LogCapture.errorsThisThread(MongoFilmIdCounterStore.getClass.getName.stripSuffix("$")) {
      MongoFilmIdCounterStore.decode(Seq(skipped)) shouldBe Nil
    }
    thePoint {
      lines shouldBe Seq(s"${MongoFilmIdCounterStore.Collection}: entry BsonString{value='film-1'} does not decode " +
        "({\"_id\": \"film-1\"}) — skipped")
    }
  }

  "a trace write the store refuses" should "be logged at ERROR with the families it dropped" in {
    val store = new MongoIdentityTraceStore(unreachable.getDatabase("unreachable"), _root_.tools.ThreadPools.Unmanaged)
    val lines = _root_.tools.LogCapture.errorsAwaiting(classOf[MongoIdentityTraceStore].getName, 1)(store.replace(Set(StoredFamilyId("family-1")), Nil))
    store.close()
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("identity traces")
      lines.head should startWith("identity traces: 1 family drop(s) and their re-resolved traces not written: ")
    }
  }
}
