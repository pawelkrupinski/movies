package services.auth

import settings.{FacebookAppId, GoogleClientId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.EitherValues
import org.scalatest.matchers.should.Matchers

/** The native sign-in table's dispatch and the pure checks behind each validator, in the order they reject. */
class NativeSignInSpec extends AnyFlatSpec with Matchers with EitherValues {

  private val FromToken = OauthProfile("token-sub", None, None, None)
  private val FromCode  = OauthProfile("code-sub", None, None, None)

  private object Exchanging extends OauthProvider {
    val name = "google"
    def authUrl(state: String, redirectUri: String): String = ""
    def exchangeCode(code: String, redirectUri: String): OauthProfile = FromCode.copy(email = Some(s"$code@$redirectUri"))
  }

  private def refused(run: => Either[SignInRefusal, Any]): String = run.left.value.message

  private val Table = Map(
    "apple"  -> NativeSignIn("Apple", Some((t, n) => Right(FromToken.copy(email = Some(t), displayName = n))), None, codeExchange = CodeExchange.Never),
    "google" -> NativeSignIn("Google", Some((t, _) => Right(FromToken.copy(email = Some(t)))), Some(Exchanging), codeExchange = CodeExchange.OnRedirect),
    "bare"   -> NativeSignIn("Bare", None, None, codeExchange = CodeExchange.OnRedirect))
  private val verifier = new NativeTokenVerifier(Table)

  "NativeTokenVerifier" should "validate a token, handing Apple the name the app sent" in {
    verifier.profile("apple", "jwt", Some("Ann"), None) shouldBe Right(FromToken.copy(email = Some("jwt"), displayName = Some("Ann")))
    verifier.profile("google", "jwt", None, None) shouldBe Right(FromToken.copy(email = Some("jwt")))
  }

  it should "exchange a code through the web provider when a redirectUri comes with a code-taking provider" in {
    verifier.profile("google", "c", None, Some("https://r")).value.email shouldBe Some("c@https://r")
  }

  it should "ignore a redirectUri for a provider that only validates tokens" in {
    verifier.profile("apple", "jwt", None, Some("https://r")).value.email shouldBe Some("jwt")
  }

  it should "refuse an unknown provider, and a configured-away part by its label" in {
    refused(verifier.profile("myspace", "t", None, None)) shouldBe "Unknown provider: myspace"
    refused(verifier.profile("bare", "t", None, None)) shouldBe "Bare not configured"
    refused(verifier.profile("bare", "t", None, Some("https://r"))) shouldBe "Bare not configured"
  }

  "NativeTokenVerifier.Unconfigured" should "refuse every provider as not configured" in {
    refused(NativeTokenVerifier.Unconfigured.profile("apple", "t", None, None)) shouldBe "Apple not configured"
    refused(NativeTokenVerifier.Unconfigured.profile("google", "t", None, Some("u"))) shouldBe "Google not configured"
    refused(NativeTokenVerifier.Unconfigured.profile("facebook", "t", None, None)) shouldBe "Facebook not configured"
  }

  "GoogleTokeninfo" should "refuse a missing aud, then another client's aud, then a missing sub" in {
    refused(GoogleTokeninfo.profile("""{"sub":"s"}""", GoogleClientId("me"))) shouldBe "Google tokeninfo missing aud"
    refused(GoogleTokeninfo.profile("""{"aud":"other","sub":"s"}""", GoogleClientId("me"))) shouldBe "Google tokeninfo aud mismatch: expected me, got other"
    refused(GoogleTokeninfo.profile("""{"aud":"me"}""", GoogleClientId("me"))) should include ("sub")
  }

  it should "read the profile of a token issued to this client" in {
    GoogleTokeninfo.profile("""{"aud":"me","sub":"s","email":"e","name":"N","picture":"p"}""", GoogleClientId("me")) shouldBe
      Right(OauthProfile("s", Some("e"), Some("N"), Some("p")))
  }

  "FacebookDebugToken" should "refuse an invalid token before looking at the app id" in {
    refused(FacebookDebugToken.check("""{"data":{"is_valid":false,"app_id":"other"}}""", FacebookAppId("me"))) shouldBe "Facebook token is not valid"
    refused(FacebookDebugToken.check("""{}""", FacebookAppId("me"))) shouldBe "Facebook token is not valid"
  }

  it should "refuse a token issued to another app, and pass one issued to this app" in {
    refused(FacebookDebugToken.check("""{"data":{"is_valid":true,"app_id":"other"}}""", FacebookAppId("me"))) shouldBe
      "Facebook token app_id mismatch: expected me, got other"
    FacebookDebugToken.check("""{"data":{"is_valid":true,"app_id":"me"}}""", FacebookAppId("me")) shouldBe Right(())
  }
}
