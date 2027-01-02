package controllers

import models.UserId

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import play.api.test.Helpers.*
import play.api.test.{FakeRequest, Helpers}
import services.auth.{AuthExchangeCodes, InMemoryAuthExchangeCodeStore, OauthProfile, OauthProvider}
import services.users.InMemoryUserRepository

import java.time.Instant

/** Every auth response that names a person or hands out / withholds a session
 *  is `PerUserResponse` (`private, no-store`) — including the ones that were
 *  missed: `/auth/token` and `/auth/exchange` (JSON naming the user plus a
 *  `Set-Cookie`), `ssoFinish`'s signed-out landing for a dead code, and
 *  `ssoStart`'s redirect carrying a freshly minted code. */
class AuthNoStoreSpec extends AnyFlatSpec with Matchers {

  private object Google extends OauthProvider {
    val name = "google"
    def authUrl(state: String, redirectUri: String): String = "https://google.test/"
    def exchangeCode(code: String, redirectUri: String): OauthProfile =
      OauthProfile(sub = "G-1", email = Some("alice@example.com"), displayName = Some("Alice"), avatarUrl = None)
  }

  private val users = new InMemoryUserRepository
  private val codes = new AuthExchangeCodes(new InMemoryAuthExchangeCodeStore(_root_.tools.SpecClock.Pinned), _root_.tools.SpecClock.Pinned)
  private val ctl   = AuthControllerFixture(Helpers.stubControllerComponents(), Map("google" -> Google), users, codes,
    models.Country.Poland, clock = _root_.tools.SpecClock.Pinned,
    nativeTokens = services.auth.NativeTokenVerifier.codeExchangeOnly(Map("google" -> Google)))
  private val sso   = new SsoController(Helpers.stubControllerComponents(), users, codes, models.Country.Poland, _root_.tools.SpecClock.Pinned, urls = testsupport.RootUrls.siteUrls)

  "POST /auth/token" should "forbid keeping a copy of a successful sign-in" in {
    val result = ctl.native.token()(FakeRequest("POST", "/auth/token")
      .withBody(Json.obj("provider" -> "google", "token" -> "code", "redirectUri" -> "https://x/cb")))
    status(result) shouldBe OK
    header("Cache-Control", result) shouldBe Some(PerUserResponse.CacheControl)
  }

  it should "forbid keeping a copy of a refusal too" in {
    val result = ctl.native.token()(FakeRequest("POST", "/auth/token").withBody(Json.obj("provider" -> "apple", "token" -> "t")))
    header("Cache-Control", result) shouldBe Some(PerUserResponse.CacheControl)
  }

  "POST /auth/exchange" should "forbid keeping a copy of the session it hands out" in {
    users.upsert(models.User(id = UserId("bob@example.com"), provider = "google", providerSub = "G-2", email = Some("bob@example.com"),
      displayName = Some("Bob"), avatarUrl = None, createdAt = Instant.EPOCH, lastSeenAt = Instant.EPOCH))
    val result = ctl.native.exchange()(FakeRequest("POST", "/auth/exchange").withBody(Json.obj("code" -> codes.mint(UserId("bob@example.com"), _root_.tools.SpecClock.Pinned.instant()))))
    status(result) shouldBe OK
    header("Cache-Control", result) shouldBe Some(PerUserResponse.CacheControl)
  }

  it should "forbid keeping a copy of a refused code" in {
    val result = ctl.native.exchange()(FakeRequest("POST", "/auth/exchange").withBody(Json.obj("code" -> "nope")))
    status(result) shouldBe UNAUTHORIZED
    header("Cache-Control", result) shouldBe Some(PerUserResponse.CacheControl)
  }

  // The Location carries a live sign-in code; a cached copy would replay it.
  "GET /auth/sso/start" should "forbid keeping a copy of the redirect that carries a minted code" in {
    users.upsert(models.User(id = UserId("carol@example.com"), provider = "google", providerSub = "G-3", email = Some("carol@example.com"),
      displayName = None, avatarUrl = None, createdAt = Instant.EPOCH, lastSeenAt = Instant.EPOCH))
    val uk     = models.Country.UnitedKingdom.webUrl.get
    val result = sso.ssoStart()(FakeRequest("GET", s"/auth/sso/start?to=$uk&bind=b").withSession("userId" -> "carol@example.com"))
    redirectLocation(result).get should include ("code=")
    header("Cache-Control", result) shouldBe Some(PerUserResponse.CacheControl)
  }

  "GET /auth/sso/finish" should "forbid keeping a copy of the signed-out landing for a dead code" in {
    val result = sso.ssoFinish()(FakeRequest("GET", "/auth/sso/finish?code=dead"))
    status(result) shouldBe SEE_OTHER
    header("Cache-Control", result) shouldBe Some(PerUserResponse.CacheControl)
  }
}
