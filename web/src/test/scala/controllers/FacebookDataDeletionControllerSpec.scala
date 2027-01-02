package controllers

import models.UserId

import models.{User, UserState}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.test.Helpers.*
import play.api.test.{FakeRequest, Helpers}
import services.auth.FacebookSignedRequestFixture
import services.users.{AccountDeletion, InMemoryUserRepository, InMemoryUserStateRepository}

import java.time.Instant

class FacebookDataDeletionControllerSpec extends AnyFlatSpec with Matchers {

  private val Secret = "test-app-secret"

  private def fixture(appSecret: Option[settings.FacebookAppSecret] = Some(settings.FacebookAppSecret(Secret)))
    : (FacebookDataDeletionController, InMemoryUserRepository, InMemoryUserStateRepository) = {
    val userRepository  = new InMemoryUserRepository
    val stateRepository = new InMemoryUserStateRepository
    val ctl = new FacebookDataDeletionController(
      Helpers.stubControllerComponents(), models.Country.Poland,
      appSecret,
      userRepository,
      new AccountDeletion(userRepository, stateRepository), urls = testsupport.RootUrls.siteUrls
    )
    (ctl, userRepository, stateRepository)
  }

  private def seedFacebookUser(userRepository: InMemoryUserRepository, stateRepository: InMemoryUserStateRepository, fbId: String): Unit = {
    userRepository.upsert(User(
      id = UserId("alice@example.com"), provider = "facebook", providerSub = fbId,
      email = Some("alice@example.com"), displayName = Some("Alice"), avatarUrl = None,
      createdAt = Instant.EPOCH, lastSeenAt = Instant.EPOCH
    ))
    stateRepository.upsert(UserState(UserId("alice@example.com"), Set("Conclave"), Set.empty, Instant.EPOCH))
  }

  // ── GET on the callback URL ────────────────────────────────────────────────
  // Meta's dashboard has TWO data-deletion fields — a callback URL it POSTs a
  // signed_request to, and an "instructions URL" it FETCHES and rejects unless it
  // answers. The callback is POST-only, so pasting it into either field (or into a
  // browser) used to give a bare 404, which reads as a broken deployment rather
  // than as the wrong verb. The same path now answers GET with the instructions.

  "GET on the data-deletion URL" should "serve human-readable deletion instructions, not a 404" in {
    val (ctl, _, _) = fixture()
    val result = ctl.instructions(None).apply(FakeRequest("GET", "/facebook/data-deletion"))
    status(result) shouldBe OK
    contentAsString(result) should include ("privacy-policy")
  }

  it should "honour ?lang= so Meta's reviewer can be pointed at English" in {
    val (ctl, _, _) = fixture()
    val english = contentAsString(ctl.instructions(Some("en")).apply(FakeRequest("GET", "/facebook/data-deletion?lang=en")))
    english should include ("""<html lang="en"""")
    english.toLowerCase(java.util.Locale.ROOT) should include ("delete")

    val polish = contentAsString(ctl.instructions(Some("pl")).apply(FakeRequest("GET", "/facebook/data-deletion?lang=pl")))
    polish should include ("""<html lang="pl"""")
  }

  it should "still serve instructions when FACEBOOK_APP_SECRET is absent" in {
    // The POST callback 503s without the secret, deliberately. The instructions
    // page carries nothing secret and must not inherit that: Meta fetches it while
    // reviewing an app that is not yet fully configured.
    val (ctl, _, _) = fixture(appSecret = None)
    status(ctl.instructions(None).apply(FakeRequest("GET", "/facebook/data-deletion"))) shouldBe OK
  }

  private def callbackRequest(signedRequest: String) =
    FakeRequest("POST", "/facebook/data-deletion").withFormUrlEncodedBody("signed_request" -> signedRequest)

  "POST /facebook/data-deletion" should "answer 503 — not confirm the deletion — when the account lookup fails" in {
    val users = new services.users.FailingReadUserRepository
    val ctl = new FacebookDataDeletionController(Helpers.stubControllerComponents(), models.Country.Poland, Some(settings.FacebookAppSecret(Secret)), users,
      new AccountDeletion(users, new InMemoryUserStateRepository), urls = testsupport.RootUrls.siteUrls)
    val result = ctl.callback()(callbackRequest(FacebookSignedRequestFixture.forUser(Secret, "fb-777")))
    status(result) shouldBe SERVICE_UNAVAILABLE
    contentAsString(result) should not include ("confirmation_code")
  }

  it should "answer 503 — not confirm the deletion — when the account cannot be deleted" in {
    val users  = new services.users.FailingDeleteUserRepository
    val states = new InMemoryUserStateRepository
    seedFacebookUser(users, states, "fb-777")
    val ctl = new FacebookDataDeletionController(Helpers.stubControllerComponents(), models.Country.Poland,
      Some(settings.FacebookAppSecret(Secret)), users, new AccountDeletion(users, states), urls = testsupport.RootUrls.siteUrls)
    // WebErrorLogRate counts this line: Meta was told to retry, and the account is still there until it does.
    var result: scala.concurrent.Future[play.api.mvc.Result] = null
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[FacebookDataDeletionController].getName) {
      result = ctl.callback()(callbackRequest(FacebookSignedRequestFixture.forUser(Secret, "fb-777")))
    }
    status(result) shouldBe SERVICE_UNAVAILABLE
    contentAsString(result) should not include ("confirmation_code")
    lines.head should startWith("Facebook data-deletion: deleting the account of fb fb-777 failed: ")
  }

  it should "delete the matching local account and return the JSON receipt" in {
    val (ctl, userRepository, stateRepository) = fixture()
    seedFacebookUser(userRepository, stateRepository, "fb-777")

    val result = ctl.callback()(callbackRequest(FacebookSignedRequestFixture.forUser(Secret, "fb-777")))

    status(result) shouldBe OK
    val js = contentAsJson(result)
    (js \ "confirmation_code").as[String] shouldBe "fb-777"
    (js \ "url").as[String]               should include ("/facebook/data-deletion/status?code=fb-777")

    userRepository.findById(UserId("alice@example.com"))  shouldBe empty
    stateRepository.find(UserId("alice@example.com"))     shouldBe empty
  }

  it should "still 200 (no-op) when no local account matches the Facebook id" in {
    val (ctl, _, _) = fixture()
    val result = ctl.callback()(callbackRequest(FacebookSignedRequestFixture.forUser(Secret, "fb-unknown")))
    status(result) shouldBe OK
    (contentAsJson(result) \ "confirmation_code").as[String] shouldBe "fb-unknown"
  }

  it should "leave other users untouched" in {
    val (ctl, userRepository, stateRepository) = fixture()
    seedFacebookUser(userRepository, stateRepository, "fb-777")
    userRepository.upsert(User(
      id = UserId("bob@example.com"), provider = "google", providerSub = "G-2",
      email = Some("bob@example.com"), displayName = Some("Bob"), avatarUrl = None,
      createdAt = Instant.EPOCH, lastSeenAt = Instant.EPOCH
    ))

    ctl.callback()(callbackRequest(FacebookSignedRequestFixture.forUser(Secret, "fb-777")))

    userRepository.findById(UserId("bob@example.com")) should not be empty
  }

  it should "400 a request with no signed_request" in {
    val (ctl, _, _) = fixture()
    val result = ctl.callback()(FakeRequest("POST", "/facebook/data-deletion").withFormUrlEncodedBody())
    status(result) shouldBe BAD_REQUEST
  }

  it should "400 a request whose signature was made with the wrong secret" in {
    val (ctl, userRepository, stateRepository) = fixture()
    seedFacebookUser(userRepository, stateRepository, "fb-777")

    val result = ctl.callback()(callbackRequest(FacebookSignedRequestFixture.forUser("wrong-secret", "fb-777")))

    status(result) shouldBe BAD_REQUEST
    // The forged request must NOT have deleted anything.
    userRepository.findById(UserId("alice@example.com")) should not be empty
  }

  it should "503 when FACEBOOK_APP_SECRET is not configured" in {
    val (ctl, _, _) = fixture(appSecret = None)
    // WebErrorLogRate counts this line: every deletion request from Meta is refused until the secret is set.
    var result: scala.concurrent.Future[play.api.mvc.Result] = null
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[FacebookDataDeletionController].getName) {
      result = ctl.callback()(callbackRequest("anything.atall"))
    }
    status(result) shouldBe SERVICE_UNAVAILABLE
    lines shouldBe Seq("Facebook data-deletion callback hit but FACEBOOK_APP_SECRET is unset")
  }

  "GET /facebook/data-deletion/status" should "render a Polish confirmation page echoing the code" in {
    val (ctl, _, _) = fixture()
    val result = ctl.status("fb-777")(FakeRequest("GET", "/facebook/data-deletion/status?code=fb-777"))
    status(result)      shouldBe OK
    contentType(result) shouldBe Some("text/html")
    val body = contentAsString(result)
    body should include ("""<html lang="pl">""")
    body should include ("fb-777")
    body should include ("zostały trwale usunięte")
  }
}
