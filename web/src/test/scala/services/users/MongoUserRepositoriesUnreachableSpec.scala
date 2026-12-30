package services.users

import models.UserId

import org.mongodb.scala.MongoClient
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * The Mongo user stores against a Mongo that cannot be reached (port 1 refuses; the
 * short selection timeout keeps each op to ~200ms). A lookup that could not run must
 * THROW: `None` is "no such user" / "no state yet", and every caller acts on it — the
 * session is signed out, the user rebuilt as new, a Facebook deletion confirmed without
 * running, an empty hidden-films list served with a fresh validator. A DELETE that could
 * not run must throw too: an account deletion answers "done" — a 204, Meta's receipt —
 * on its return.
 */
class MongoUserRepositoriesUnreachableSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  private val db     = client.getDatabase("unreachable")

  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  private lazy val users  = new MongoUserRepository(Some(db))
  private lazy val states = new MongoUserStateRepository(Some(db))

  "MongoUserRepository" should "throw, not answer None, when a lookup cannot reach Mongo" in {
    an[Exception] should be thrownBy users.findById(UserId("alice@example.com"))
    an[Exception] should be thrownBy users.findByProviderSub("facebook", "fb-1")
  }

  it should "throw, not return as if done, when a delete cannot reach Mongo" in {
    an[Exception] should be thrownBy users.delete(UserId("alice@example.com"))
  }

  // A sign-in answers with a cookie naming the row `upsert` returns: one never written
  // is a "signed in" redirect onto a session every later request reads as signed out.
  it should "throw, not answer the row as stored, when an upsert cannot reach Mongo" in {
    an[Exception] should be thrownBy users.upsert(models.User(
      id = UserId("alice@example.com"), provider = "google", providerSub = "G-1", email = Some("alice@example.com"),
      displayName = None, avatarUrl = None, createdAt = java.time.Instant.EPOCH, lastSeenAt = java.time.Instant.EPOCH))
  }

  "MongoUserStateRepository.find" should "throw, not answer None, when it cannot reach Mongo" in {
    an[Exception] should be thrownBy states.find(UserId("alice@example.com"))
  }

  "MongoUserStateRepository.delete" should "throw, not return as if done, when it cannot reach Mongo" in {
    an[Exception] should be thrownBy states.delete(UserId("alice@example.com"))
  }

  // WebErrorLogRate counts these lines (web-errors.rules' UserStateUniqueIndexMissing gauge beside them): a store without
  // its unique index can write a second row for one account, and a session that could not be revoked stays valid.
  "a user store whose unique index cannot be made" should "log it at ERROR, and a failed session revocation with the user's id" in {
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[MongoUserRepository].getName) {
      new MongoUserRepository(Some(db)).revokeSessions(UserId("u1")) shouldBe None
    }
    lines.map(_.takeWhile(_ != '(')) shouldBe Seq("users has NO unique id index ", "UserRepository.revokeSessions")
    lines.last should startWith("UserRepository.revokeSessions(u1) failed: ")
  }

  "a user-state store whose unique index cannot be made" should "log it at ERROR" in {
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[MongoUserStateRepository].getName) {
      an[Exception] should be thrownBy new MongoUserStateRepository(Some(db)).find(UserId("u1"))
    }
    lines.map(_.takeWhile(_ != '(')) shouldBe Seq("userStates has NO unique userId index ")
  }

  // A user's saved language or hidden films that could not be written: the endpoint answers the user a failure, and this line is
  // what an operator reads (WebErrorLogRate) to find the store down.
  it should "log a state write it could not make at ERROR, naming the operation and the user" in {
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[MongoUserStateRepository].getName) {
      new MongoUserStateRepository(Some(db)).setLanguage(UserId("u1"), Some("pl"), java.time.Instant.EPOCH) shouldBe None
    }
    lines.last should startWith ("UserStateRepository.setLanguage(u1) failed: ")
  }
}
