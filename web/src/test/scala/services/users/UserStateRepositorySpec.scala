package services.users

import models.UserId

import models.UserState
import org.scalatest.OptionValues.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Instant

class UserStateRepositorySpec extends AnyFlatSpec with Matchers with UserStateWritesContract {

  protected val writesStore: InMemoryUserStateRepository = new InMemoryUserStateRepository
  protected val userIdPrefix = "contract-"
  protected def seed(state: UserState): Unit = writesStore.upsert(state)

  private val Now = Instant.parse("2026-05-19T12:00:00Z")

  "UserStateRepository" should "return None for a user with no stored state — callers fall back to UserState.empty" in {
    (new InMemoryUserStateRepository).find(UserId("nobody")) shouldBe empty
  }

  it should "forget a deleted user, and stay enabled with nothing to close" in {
    val repository = new InMemoryUserStateRepository
    repository.upsert(UserState.empty(UserId("gone"), Now))
    repository.delete(UserId("gone"))
    repository.find(UserId("gone")) shouldBe empty
    repository.close()
    repository.enabled shouldBe true
  }

  it should "round-trip an upserted state via find" in {
    val repository = new InMemoryUserStateRepository
    val s = UserState(
      userId          = UserId("u1"),
      hiddenFilms     = Set("Madagaskar"),
      disabledCinemas = Set("Kino Apollo"),
      updatedAt       = Now
    )
    repository.upsert(s)
    repository.find(UserId("u1")) shouldBe Some(s)
  }

  it should "let upsert overwrite the previous state — second write wins" in {
    val repository = new InMemoryUserStateRepository
    repository.upsert(UserState(UserId("u1"), Set.empty,    Set.empty,         Now))
    repository.upsert(UserState(UserId("u1"), Set("Hidden"), Set("Kino Foo"), Now.plusSeconds(60)))
    val got = repository.find(UserId("u1")).value
    got.hiddenFilms      shouldBe Set("Hidden")
    got.disabledCinemas  shouldBe Set("Kino Foo")
  }

  it should "keep states for different users isolated" in {
    val repository = new InMemoryUserStateRepository
    repository.upsert(UserState(UserId("u1"), Set("A"), Set.empty, Now))
    repository.upsert(UserState(UserId("u2"), Set("B"), Set.empty, Now))
    repository.find(UserId("u1")).value.hiddenFilms shouldBe Set("A")
    repository.find(UserId("u2")).value.hiddenFilms shouldBe Set("B")
  }

  "UserStateRepository.delete" should "remove the row, leaving subsequent finds empty" in {
    val repository = new InMemoryUserStateRepository
    repository.upsert(UserState(UserId("u1"), Set("A"), Set.empty, Now))
    repository.find(UserId("u1")) should be (defined)
    repository.delete(UserId("u1"))
    repository.find(UserId("u1")) shouldBe empty
  }

  it should "no-op on a delete of a non-existent userId" in {
    val repository = new InMemoryUserStateRepository
    noException should be thrownBy repository.delete(UserId("never-existed"))
  }

  "UserState.empty" should "produce a state with everything blank" in {
    val s = UserState.empty(UserId("u1"), Now)
    s.userId              shouldBe models.UserId("u1")
    s.hiddenFilms         shouldBe empty
    s.disabledCinemas     shouldBe empty
    s.hiddenFilmsByCountry shouldBe empty
    s.updatedAt           shouldBe Now
  }

  atomicWritesBehaviour("InMemoryUserStateRepository")
}
