package services.auth

import settings.AppleBundleId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsObject, Json}

import java.util.Base64

/** The identity-token decisions with no key fetch or clock: [[AppleJwt]] over plain values. */
class AppleJwtSpec extends AnyFlatSpec with Matchers {

  private def segment(json: JsObject): String = Base64.getUrlEncoder.withoutPadding.encodeToString(Json.stringify(json).getBytes("UTF-8"))
  private def token(claims: JsObject, header: JsObject = Json.obj("kid" -> "k1", "alg" -> "RS256")): AppleJwt.Token =
    AppleJwt.parse(s"${segment(header)}.${segment(claims)}.sig")

  private val Now = 1_800_000_000_000L
  private def claims(iss: String = "https://appleid.apple.com", aud: String = "app.bundle", exp: Long = Now / 1000 + 60) =
    Json.obj("iss" -> iss, "aud" -> aud, "exp" -> exp, "sub" -> "apple-sub", "email" -> "a@b.c")

  "AppleJwt.parse" should "read the key id from the header" in {
    token(claims()).kid shouldBe "k1"
  }

  it should "refuse a token with fewer than three segments, no kid, or another algorithm" in {
    an[RuntimeException] should be thrownBy AppleJwt.parse("a.b")
    an[RuntimeException] should be thrownBy token(claims(), Json.obj("alg" -> "RS256"))
    an[RuntimeException] should be thrownBy token(claims(), Json.obj("kid" -> "k1", "alg" -> "HS256"))
  }

  "AppleJwt.keysStale" should "fetch again when the cache is older than its ttl or lacks the key" in {
    AppleJwt.keysStale(10_000, 9_000, 3_600_000, Set("k"), "k") shouldBe false
    AppleJwt.keysStale(10_000, 9_000, 3_600_000, Set("k"), "other") shouldBe true
    AppleJwt.keysStale(3_700_000, 0, 3_600_000, Set("k"), "k") shouldBe true
  }

  "AppleJwt.profile" should "describe a current token for this bundle" in {
    AppleJwt.profile(token(claims()), AppleBundleId("app.bundle"), Now, Some("Ann")) shouldBe
      OauthProfile("apple-sub", Some("a@b.c"), Some("Ann"), None)
  }

  it should "refuse the wrong issuer, the wrong audience and an expired token" in {
    an[RuntimeException] should be thrownBy AppleJwt.profile(token(claims(iss = "https://evil")), AppleBundleId("app.bundle"), Now, None)
    an[RuntimeException] should be thrownBy AppleJwt.profile(token(claims(aud = "other")), AppleBundleId("app.bundle"), Now, None)
    an[RuntimeException] should be thrownBy AppleJwt.profile(token(claims(exp = Now / 1000 - 1)), AppleBundleId("app.bundle"), Now, None)
  }

  it should "refuse a token missing a claim or carrying a mistyped one" in {
    val bundle = AppleBundleId("app.bundle")
    for (missing <- Seq("iss", "aud", "exp", "sub"))
      an[RuntimeException] should be thrownBy AppleJwt.profile(token(claims() - missing), bundle, Now, None)
    an[RuntimeException] should be thrownBy AppleJwt.profile(token(claims() ++ Json.obj("exp" -> "soon")), bundle, Now, None)
    an[RuntimeException] should be thrownBy AppleJwt.profile(token(claims() ++ Json.obj("sub" -> 7)), bundle, Now, None)
    an[RuntimeException] should be thrownBy token(claims(), Json.obj("kid" -> 1, "alg" -> "RS256"))
  }
}
