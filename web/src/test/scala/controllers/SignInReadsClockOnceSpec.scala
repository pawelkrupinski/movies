package controllers

import models.UserId

import java.time.{Duration, Instant}

import org.scalatest.OptionValues.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import play.api.test.Helpers.*
import play.api.test.{FakeRequest, Helpers}
import services.auth.{AuthExchangeCodes, InMemoryAuthExchangeCodeStore, NativeTokenVerifier, OauthProfile, OauthProvider}
import services.users.InMemoryUserRepository
import tools.MutableClock

/** A sign-in is one unit of work: the clock is read ONCE at its start and that instant stamps the state's age check,
 *  the account's `lastSeenAt` and the minted code (CLAUDE.md, "Read once"). A clock that moves on every read
 *  would show a second read as two different answers. */
class SignInReadsClockOnceSpec extends AnyFlatSpec with Matchers {

  private val Start = Instant.parse("2026-05-19T12:00:00Z")
  private val Profile = OauthProfile("G-1", Some("alice@example.com"), Some("Alice"), None)

  private object GoogleLike extends OauthProvider {
    val name = "google"
    def authUrl(state: String, redirectUri: String): String = s"https://google.test/?state=$state"
    def exchangeCode(code: String, redirectUri: String): OauthProfile = Profile
  }

  private def pod() = {
    val clock      = MutableClock(Start).movingEachReadBy(Duration.ofSeconds(1))
    val repository = new InMemoryUserRepository
    // The store's own expiry clock is the adapter's, apart from the unit of work's.
    val codes      = new AuthExchangeCodes(new InMemoryAuthExchangeCodeStore(java.time.Clock.fixed(Start, java.time.ZoneOffset.UTC)), clock)
    val ctl = AuthControllerFixture(Helpers.stubControllerComponents(), Map("google" -> GoogleLike), repository, codes,
      models.Country.Poland, clock, NativeTokenVerifier.codeExchangeOnly(Map("google" -> GoogleLike)))
    (ctl, repository, clock)
  }

  "the browser's OAuth callback" should "read the clock once, for the state check, the account and the minted code" in {
    val (ctl, repository, clock) = pod()
    val request = FakeRequest("GET", "/auth/google/callback?code=C&state=S").withSession(
      "oauthState" -> "S", "oauthProvider" -> "google", "oauthStateTimestamp" -> Start.toEpochMilli.toString, "mobileClient" -> "1")
    val before = clock.readCount

    status(ctl.web.callback("google")(request)) shouldBe SEE_OTHER

    clock.readCount - before shouldBe 1
    repository.findById(UserId("alice@example.com")).value.lastSeenAt shouldBe Start
  }

  "the native token sign-in" should "read the clock once, for the account" in {
    val (ctl, repository, clock) = pod()
    val request = FakeRequest("POST", "/auth/token").withBody(Json.obj("provider" -> "google", "token" -> "C", "redirectUri" -> "kinowo://auth"))
    val before = clock.readCount

    status(ctl.native.token()(request)) shouldBe OK

    clock.readCount - before shouldBe 1
    repository.findById(UserId("alice@example.com")).value.lastSeenAt shouldBe Start
  }
}
