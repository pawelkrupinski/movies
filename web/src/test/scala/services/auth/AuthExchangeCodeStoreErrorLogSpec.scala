package services.auth

import models.UserId
import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** A code the store could not keep sends the visitor back signed out, with nothing on their side to say why: the ERROR
 *  line (the one WebErrorLogRate counts) is the only trace the handoff was attempted. */
class AuthExchangeCodeStoreErrorLogSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {
  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  "an exchange code the store cannot write" should "be logged at ERROR with the store's reason" in {
    val store = new MongoAuthExchangeCodeStore(Some(client.getDatabase("unreachable")))
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[MongoAuthExchangeCodeStore].getName)(
      store.put(PendingExchangeCode("code-1", UserId("u1"), java.time.Instant.EPOCH)))
    thePoint {
      lines.map(_.takeWhile(_ != ':')) shouldBe Seq("Auth exchange code not stored — the handoff will land signed out")
    }
  }
}
