package services.auth

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.RoutingHttpFetch

/** A native sign-in's Facebook access token: asked of `debug_token` whether it is valid and ours, then its profile read. */
class FacebookTokenValidatorSpec extends AnyFlatSpec with Matchers {

  private val AppId  = settings.FacebookAppId("1234567890")
  private val Secret = settings.FacebookAppSecret("FB_APP_SECRET")

  private val Profile = """{"id":"100012345","name":"Test FB","email":"u@example.com"}"""

  private def validator(replies: Map[String, String]): (FacebookTokenValidator, RoutingHttpFetch) = {
    val fetch = new RoutingHttpFetch(replies, getOnly = true)
    (new FacebookTokenValidator(fetch, AppId, Secret), fetch)
  }

  "validate" should "check the token against debug_token with the app's own access token, then read the profile" in {
    val (valid, fetch) = validator(Map(
      "graph.facebook.com/debug_token" -> """{"data":{"is_valid":true,"app_id":"1234567890"}}""",
      "graph.facebook.com/v18.0/me"    -> Profile))
    valid.validate("EAA token") shouldBe Right(OauthProfile(sub = "100012345", email = Some("u@example.com"), displayName = Some("Test FB"), avatarUrl = None))
    fetch.calls.toSeq.map(_._2).head shouldBe
      "https://graph.facebook.com/debug_token?input_token=EAA+token&access_token=1234567890%7CFB_APP_SECRET"
  }

  it should "refuse a token issued to another app, and read no profile" in {
    val (valid, fetch) = validator(Map("graph.facebook.com/debug_token" -> """{"data":{"is_valid":true,"app_id":"other"}}"""))
    valid.validate("t") shouldBe Left(SignInRefusal("Facebook token app_id mismatch: expected 1234567890, got other"))
    fetch.calls.toSeq should have size 1
  }
}
