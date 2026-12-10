package services.auth

import models.UserId

import java.time.Instant

import models.User
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The row a sign-in stores, decided over the profile and the row found: no store, no clock. */
class OauthAccountsSignInSpec extends AnyFlatSpec with Matchers {
  private val earlier = Instant.parse("2026-01-01T00:00:00Z")
  private val now     = Instant.parse("2026-12-02T00:00:00Z")
  private val profile = OauthProfile("sub-2", Some("A@Example.com"), None, Some("a.png"))

  "a sign-in" should "lower-case the email, and throw for a profile with none" in {
    OauthAccounts.emailOf("google", profile) shouldBe "a@example.com"
    an[RuntimeException] should be thrownBy OauthAccounts.emailOf("google", profile.copy(email = None))
  }

  it should "create the account at its first sign-in" in {
    val user = OauthAccounts.signedIn(None, "a@example.com", "google", profile, now)
    (user.id, user.providerSub, user.createdAt, user.lastSeenAt, user.avatarUrl) shouldBe (models.UserId("a@example.com"), "sub-2", now, now, Some("a.png"))
  }

  it should "refresh the existing account, keeping what the profile does not state" in {
    val existing = User(UserId("a@example.com"), "apple", "sub-1", Some("a@example.com"), Some("Ann"), Some("old.png"), earlier, earlier)
    val user = OauthAccounts.signedIn(Some(existing), "a@example.com", "google", profile, now)
    (user.provider, user.providerSub, user.displayName, user.avatarUrl, user.createdAt, user.lastSeenAt) shouldBe
      ("google", "sub-2", Some("Ann"), Some("a.png"), earlier, now)
  }
}
