package services.auth

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import settings.{AppleBundleId, FacebookAppId, GoogleClientId}
import tools.RoutingHttpFetch

import java.util.Base64
import scala.util.Try

/** The proof that decoding the sign-in answers into [[AuthWire]] classes changed no verdict: a frozen copy of each
 *  hand-written reader (the JSON lookups it replaced) against the new one, over a recorded-shape body and every
 *  one-value mutation of it (a key removed, nulled, or mistyped, at any depth). Same value or same refusal message. */
class AuthWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private def mutations(base: JsValue): Seq[JsValue] = base +: (base match {
    case obj: JsObject =>
      obj.fields.toSeq.flatMap { case (key, value) =>
        val replaced = Seq(JsNull, JsNumber(5), JsString("x"), JsBoolean(true), Json.arr(1), Json.obj()).map(v => obj + (key -> v))
        (obj - key) +: replaced ++: mutations(value).tail.map(inner => obj + (key -> inner))
      }
    case _ => Nil
  })

  private def outcome[A](run: => A): Either[String, A] = Try(run).toEither.left.map(_.getMessage)

  private def compared[A](bodies: Seq[JsValue])(old: JsValue => Either[String, A], now: JsValue => Either[String, A]): Int = {
    val all = bodies.flatMap(mutations) ++ Seq(JsNull, Json.arr(), JsString("s"), JsNumber(1), Json.obj())
    all.foreach(js => withClue(Json.stringify(js))(now(js) shouldBe old(js)))
    all.size
  }

  private val Missing = "tokeninfo"

  // ---- frozen readers ------------------------------------------------------------------------------------------
  private def frozenFields(js: JsValue): String = js match {
    case obj: JsObject => s"fields: ${obj.keys.mkString(", ")}"
    case _             => "not a JSON object"
  }
  private def frozenMissing(answer: String, field: String, js: JsValue) =
    new RuntimeException(s"$answer response (2xx) without $field; ${frozenFields(js)}")
  private def frozenTokenRefused(answer: String, js: JsValue) = {
    val withoutToken = frozenMissing(answer, "access_token", js).getMessage
    new RuntimeException((js \ "error").asOpt[String].fold(withoutToken)(code => s"$withoutToken; error: $code"))
  }
  private def frozenGoogleProfile(js: JsValue, answer: String): OauthProfile =
    OauthProfile((js \ "sub").asOpt[String].getOrElse(throw frozenMissing(s"Google $answer", "sub", js)),
      (js \ "email").asOpt[String], (js \ "name").asOpt[String], (js \ "picture").asOpt[String])
  private def frozenTokeninfo(js: JsValue, clientId: String): OauthProfile = {
    val aud = (js \ "aud").asOpt[String].getOrElse(throw new RuntimeException("Google tokeninfo missing aud"))
    if (aud != clientId) throw new RuntimeException(s"Google tokeninfo aud mismatch: expected $clientId, got $aud")
    frozenGoogleProfile(js, Missing)
  }
  private def frozenFacebookProfile(js: JsValue): OauthProfile =
    OauthProfile((js \ "id").asOpt[String].getOrElse(throw frozenMissing("Facebook /me", "id", js)),
      (js \ "email").asOpt[String], (js \ "name").asOpt[String], (js \ "picture" \ "data" \ "url").asOpt[String])
  private def frozenDebug(js: JsValue, appId: String): Unit = {
    val data = js \ "data"
    if (!(data \ "is_valid").asOpt[Boolean].getOrElse(false)) throw new RuntimeException("Facebook token is not valid")
    val tokenAppId = (data \ "app_id").asOpt[String].getOrElse("")
    if (tokenAppId != appId) throw new RuntimeException(s"Facebook token app_id mismatch: expected $appId, got $tokenAppId")
  }

  // ---- bodies -------------------------------------------------------------------------------------------------
  private val googleBody = Json.obj("aud" -> "me", "sub" -> "s", "email" -> "e@x", "name" -> "N", "picture" -> "https://p")
  private val facebookBody = Json.obj("id" -> "100", "name" -> "FB", "email" -> "u@x",
    "picture" -> Json.obj("data" -> Json.obj("url" -> "https://a.jpg", "width" -> 50)))
  private val debugBody = Json.obj("data" -> Json.obj("is_valid" -> true, "app_id" -> "me", "type" -> "USER"))
  private val tokenBody = Json.obj("access_token" -> "tok", "token_type" -> "bearer", "error" -> "invalid_grant", "expires_in" -> 5)

  "Google tokeninfo" should "decide as the frozen lookups did over every mutation" in {
    val n = compared(Seq(googleBody))(
      js => outcome(frozenTokeninfo(js, "me")),
      js => outcome(GoogleTokeninfo.profile(Json.stringify(js), GoogleClientId("me"))))
    info(s"$n bodies")
  }

  "Google token exchange and userinfo" should "decide as the frozen lookups did over every mutation" in {
    val n = compared(Seq(tokenBody, googleBody))(
      js => outcome {
        val access = (js \ "access_token").asOpt[String].getOrElse(throw frozenTokenRefused("Google token", js))
        (access, frozenGoogleProfile(js, "userinfo"))
      },
      js => outcome {
        val fake = new RoutingHttpFetch(Map("oauth2.googleapis.com/token" -> Json.stringify(js), "googleapis.com/oauth2/v3/userinfo" -> Json.stringify(js)))
        val profile = new GoogleOauthProvider(fake, GoogleClientId("c"), settings.GoogleClientSecret("s")).exchangeCode("code", "https://k/cb")
        ((js \ "access_token").asOpt[String].get, profile)
      })
    info(s"$n bodies")
  }

  "Facebook /me, token and debug_token" should "decide as the frozen lookups did over every mutation" in {
    val me = compared(Seq(facebookBody))(
      js => outcome(frozenFacebookProfile(js)),
      js => outcome(FacebookOauthProvider.profile(new RoutingHttpFetch(Map("graph.facebook.com/v18.0/me" -> Json.stringify(js)), getOnly = true), "t")))
    val debug = compared(Seq(debugBody))(
      js => outcome(frozenDebug(js, "me")),
      js => outcome(FacebookDebugToken.check(Json.stringify(js), FacebookAppId("me"))))
    val token = compared(Seq(tokenBody))(
      js => outcome((js \ "access_token").asOpt[String].getOrElse(throw frozenTokenRefused("Facebook token", js))),
      js => outcome {
        val fake = new RoutingHttpFetch(Map("oauth/access_token" -> Json.stringify(js), "v18.0/me" -> """{"id":"S"}"""), getOnly = true)
        new FacebookOauthProvider(fake, FacebookAppId("a"), settings.FacebookAppSecret("s")).exchangeCode("c", "https://k/cb")
        (js \ "access_token").asOpt[String].get
      })
    info(s"$me me, $debug debug, $token token bodies")
  }

  "A Facebook signed_request" should "decide as the frozen lookups did over every mutation" in {
    def frozen(js: JsValue): (String, Option[Long]) = {
      val algo = (js \ "algorithm").asOpt[String].getOrElse("")
      if (!algo.equalsIgnoreCase("HMAC-SHA256")) throw new RuntimeException(s"signed_request has unexpected algorithm: $algo")
      ((js \ "user_id").asOpt[String].getOrElse(throw new RuntimeException("signed_request missing user_id")), (js \ "issued_at").asOpt[Long])
    }
    val base = Json.obj("algorithm" -> "HMAC-SHA256", "user_id" -> "42", "issued_at" -> 1700000000L)
    val n = compared(Seq(base))(
      js => outcome(frozen(js)),
      js => FacebookSignedRequest.parse(FacebookSignedRequestFixture.make("k", js), "k").map(r => (r.userId.value, r.issuedAt)))
    info(s"$n payloads")
  }

  // ---- Apple ----------------------------------------------------------------------------------------------------
  private def segment(js: JsValue): String = Base64.getUrlEncoder.withoutPadding.encodeToString(Json.stringify(js).getBytes("UTF-8"))

  "An Apple identity token" should "decide as the frozen lookups did over every mutation" in {
    val Now = 1_800_000_000_000L
    val header = Json.obj("kid" -> "k1", "alg" -> "RS256", "typ" -> "JWT")
    val claims = Json.obj("iss" -> "https://appleid.apple.com", "aud" -> "app.bundle", "exp" -> (Now / 1000 + 60), "sub" -> "as", "email" -> "a@b.c")
    val parsed = compared(Seq(header))(
      js => outcome {
        val kid = (js \ "kid").asOpt[String].getOrElse(throw new RuntimeException("Apple JWT missing kid"))
        val alg = (js \ "alg").asOpt[String].getOrElse("RS256")
        if (alg != "RS256") throw new RuntimeException(s"Unsupported Apple JWT algorithm: $alg")
        kid
      },
      js => outcome(AppleJwt.parse(s"${segment(js)}.${segment(claims)}.sig").kid))
    val profiled = compared(Seq(claims))(
      js => outcome {
        val iss = (js \ "iss").asOpt[String].getOrElse("")
        if (iss != "https://appleid.apple.com") throw new RuntimeException(s"Apple JWT iss mismatch: $iss")
        val aud = (js \ "aud").asOpt[String].getOrElse("")
        if (aud != "app.bundle") throw new RuntimeException(s"Apple JWT aud mismatch: expected app.bundle, got $aud")
        if ((js \ "exp").asOpt[Long].getOrElse(0L) * 1000 < Now) throw new RuntimeException("Apple JWT expired")
        OauthProfile((js \ "sub").asOpt[String].getOrElse(throw new RuntimeException("Apple JWT missing sub")), (js \ "email").asOpt[String], Some("Ann"), None)
      },
      js => outcome(AppleJwt.profile(AppleJwt.parse(s"${segment(header)}.${segment(js)}.sig"), AppleBundleId("app.bundle"), Now, Some("Ann"))))
    info(s"$parsed header, $profiled claims bodies")
  }

  "Apple's signing keys" should "list the same kids over every mutation" in {
    val generator = java.security.KeyPairGenerator.getInstance("RSA")
    generator.initialize(1024)
    val rsa = generator.generateKeyPair.getPublic.asInstanceOf[java.security.interfaces.RSAPublicKey]
    def unsigned(number: java.math.BigInteger) = Base64.getUrlEncoder.withoutPadding.encodeToString(number.toByteArray.dropWhile(_ == 0))
    val key = Json.obj("kid" -> "k1", "kty" -> "RSA", "n" -> unsigned(rsa.getModulus), "e" -> unsigned(rsa.getPublicExponent))
    val keys = Json.obj("keys" -> Json.arr(key, key ++ Json.obj("kid" -> "k2")))
    def frozen(js: JsValue): Set[String] = (js \ "keys").asOpt[JsArray].map(_.value.toSeq).getOrElse(Seq.empty).flatMap { k =>
      for { kid <- (k \ "kid").asOpt[String]; n <- (k \ "n").asOpt[String]; e <- (k \ "e").asOpt[String] } yield {
        val spec = new java.security.spec.RSAPublicKeySpec(new java.math.BigInteger(1, Base64.getUrlDecoder.decode(n)), new java.math.BigInteger(1, Base64.getUrlDecoder.decode(e)))
        kid -> java.security.KeyFactory.getInstance("RSA").generatePublic(spec)
      }
    }.toMap.keySet
    val n = compared(Seq(keys))(
      js => outcome(frozen(js)),
      js => outcome(AppleJwt.keysIn(Json.stringify(js)).keySet))
    info(s"$n bodies")
  }
}
