package services

import com.mongodb.{MongoNodeIsRecoveringException, MongoNotPrimaryException, MongoSecurityException, MongoSocketReadException, MongoTimeoutException, ServerAddress}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which connection failures are worth another attempt: a slow or moving server, never a refused credential. */
class MongoConnectionTransientSpec extends AnyFlatSpec with Matchers {

  "A connection failure" should "be transient when the server is slow, unreachable or changing primary" in {
    MongoConnection.isTransient(new MongoTimeoutException("no server")) shouldBe true
    MongoConnection.isTransient(new MongoSocketReadException("reset", new ServerAddress())) shouldBe true
    MongoConnection.isTransient(new java.util.concurrent.TimeoutException("slow")) shouldBe true
    MongoConnection.isTransient(new MongoNotPrimaryException(new org.bson.BsonDocument(), new ServerAddress())) shouldBe true
    MongoConnection.isTransient(new MongoNodeIsRecoveringException(new org.bson.BsonDocument(), new ServerAddress())) shouldBe true
  }

  it should "not be transient when the credentials are refused, or for anything else" in {
    MongoConnection.isTransient(new MongoSecurityException(com.mongodb.MongoCredential.createCredential("u", "db", "p".toCharArray), "auth failed")) shouldBe false
    MongoConnection.isTransient(new IllegalArgumentException("bad uri")) shouldBe false
  }
}
