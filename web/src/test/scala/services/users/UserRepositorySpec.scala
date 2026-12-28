package services.users

import models.UserId

import models.User
import tools.{DedicatedThreads, SpecTimeouts}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant

class UserRepositorySpec extends AnyFlatSpec with Matchers with UserSessionVersionContract {

  protected val sessionStore        = new InMemoryUserRepository
  protected val sessionUserIdPrefix = "session-"
  sessionVersionBehaviour("InMemoryUserRepository")

  // Spec exercises `UserRepository` via the in-memory impl so the trait's
  // contract is what's pinned — `MongoUserRepository` honours the same shape
  // and gets its own integration spec against a real Mongo in `it/`.

  private val Alice = User(
    id          = UserId("uuid-alice"),
    provider    = "google",
    providerSub = "g-12345",
    email       = Some("alice@example.com"),
    displayName = Some("Alice"),
    avatarUrl   = Some("https://lh3.googleusercontent.com/a/avatar"),
    createdAt   = Instant.parse("2026-01-01T00:00:00Z"),
    lastSeenAt  = Instant.parse("2026-05-19T12:00:00Z")
  )

  "UserRepository" should "round-trip a freshly upserted user via findById" in {
    val repository = new InMemoryUserRepository
    repository.upsert(Alice)
    repository.findById(UserId("uuid-alice")) shouldBe Some(Alice)
  }

  it should "look up by (provider, providerSub) for the OAuth callback's 'returning user?' check" in {
    val repository = new InMemoryUserRepository
    repository.upsert(Alice)
    repository.findByProviderSub("google", "g-12345") shouldBe Some(Alice)
  }

  it should "return None for an unknown id" in {
    val repository = new InMemoryUserRepository
    repository.findById(UserId("never-seen")) shouldBe empty
  }

  it should "return None for a (provider, sub) combo that doesn't exist" in {
    val repository = new InMemoryUserRepository
    repository.upsert(Alice)
    // Right sub but wrong provider — must NOT match
    repository.findByProviderSub("facebook", "g-12345") shouldBe empty
  }

  it should "treat upsert(same id, changed fields) as an update — newest write wins" in {
    val repository = new InMemoryUserRepository
    repository.upsert(Alice)
    val laterSeen = Alice.copy(
      lastSeenAt  = Instant.parse("2026-06-01T00:00:00Z"),
      displayName = Some("Alice (renamed)")
    )
    repository.upsert(laterSeen)
    repository.findById(UserId("uuid-alice")).map(_.displayName) shouldBe Some(Some("Alice (renamed)"))
    // Sub index must still resolve, not double up.
    repository.findByProviderSub("google", "g-12345") shouldBe Some(laterSeen)
  }

  it should "be enabled — the in-memory impl is always ready, unlike the Mongo one" in {
    new InMemoryUserRepository().enabled shouldBe true
  }

  "UserRepository.delete" should "remove the user row + its provider/sub index entry" in {
    val repository = new InMemoryUserRepository
    repository.upsert(Alice)
    repository.findById(UserId("uuid-alice")) should be (defined)

    repository.delete(UserId("uuid-alice"))
    repository.findById(UserId("uuid-alice"))                          shouldBe empty
    repository.findByProviderSub("google", "g-12345")          shouldBe empty
  }

  it should "no-op on a delete of a non-existent id" in {
    val repository = new InMemoryUserRepository
    noException should be thrownBy repository.delete(UserId("never-existed"))
  }

  // Readers racing writers: a user whose upsert has returned is found, by id and by provider pair, by every reader after it.
  it should "show a reader every user whose upsert already returned, while others are upserted" in {
    val repository = new InMemoryUserRepository
    val done       = new java.util.concurrent.ConcurrentLinkedQueue[User]()
    val missed     = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    val start      = new java.util.concurrent.CyclicBarrier(5)
    val writers    = (0 until 4).map { w => DedicatedThreads.future {
      start.await()
      (0 until 500).foreach { n =>
        val user = Alice.copy(id = UserId(s"u-$w-$n"), providerSub = s"sub-$w-$n")
        repository.upsert(user); done.add(user)
      }
    } }
    val reader = DedicatedThreads.future {
      start.await()
      while !writers.forall(_.isCompleted) do done.forEach { user =>
        if !repository.findById(user.id).contains(user) then missed.add(s"id ${user.id}")
        if !repository.findByProviderSub(user.provider, user.providerSub).contains(user) then missed.add(s"sub ${user.providerSub}")
      }
    }
    (writers :+ reader).foreach(scala.concurrent.Await.result(_, SpecTimeouts.Io))
    missed.size shouldBe 0
  }

}
