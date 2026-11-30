package services.auth

import java.net.URLEncoder
import java.nio.charset.StandardCharsets

import play.api.libs.json.JsValue
import tools.HttpFetch

/**
 * Google OAuth2 (authorization-code flow) — `openid+email+profile`
 * scopes return everything we need (`sub`, `email`, `name`,
 * `picture`) from a single `/userinfo` call.
 *
 * Two HTTP hops on callback:
 *
 *   1. POST `https://oauth2.googleapis.com/token`
 *      `application/x-www-form-urlencoded`
 *      `grant_type=authorization_code&code=…&client_id=…&client_secret=…&redirect_uri=…`
 *      → `{"access_token":"…","id_token":"…","scope":"…",…}`
 *
 *   2. GET `https://www.googleapis.com/oauth2/v3/userinfo`
 *      `Authorization: Bearer <access_token>`
 *      → `{"sub":"118…","email":"…","name":"…","picture":"…"}`
 *
 * The `id_token` from step 1 carries the same claims and would let us
 * skip step 2, but it's a signed JWT that needs verification against
 * Google's rotating JWKS — a non-trivial dependency for a one-line
 * round-trip win. The /userinfo call is one extra HTTP request and
 * we already pay it once per login (sessions persist).
 */
class GoogleOauthProvider(http: HttpFetch, googleClientId: settings.GoogleClientId, googleClientSecret: settings.GoogleClientSecret) extends OauthProvider {
  private val clientId     = googleClientId.value
  private val clientSecret = googleClientSecret.value
  import GoogleOauthProvider._

  def name: String = "google"

  def authUrl(state: String, redirectUri: String): String = {
    val base = Seq(
      "client_id"     -> clientId,
      "redirect_uri"  -> redirectUri,
      "response_type" -> "code",
      "scope"         -> "openid email profile",
      "state"         -> state,
      "prompt"        -> "select_account"
    )
    val parameters = if (isPrivateIp(redirectUri)) {
      base ++ Seq("device_id" -> clientId.take(64), "device_name" -> "local-dev")
    } else base
    AuthEndpoint + "?" + formEncode(parameters)
  }

  def exchangeCode(code: String, redirectUri: String): OauthProfile = {
    val tokenBody = formEncode(Seq(
      "grant_type"    -> "authorization_code",
      "code"          -> code,
      "client_id"     -> clientId,
      "client_secret" -> clientSecret,
      "redirect_uri"  -> redirectUri
    ))
    val tokenJson   = http.post(TokenEndpoint, tokenBody, "application/x-www-form-urlencoded")
    val tokenAnswer = ProviderAnswer.parse(tokenJson, "Google token")
    val accessToken = (tokenAnswer \ "access_token").asOpt[String]
      .getOrElse(throw ProviderAnswer.tokenRefused("Google token", tokenAnswer))

    profile(ProviderAnswer.parse(http.get(s"$UserinfoEndpoint?access_token=${urlEncode(accessToken)}"), "Google userinfo"), "userinfo")
  }
}

object GoogleOauthProvider {
  val AuthEndpoint     = "https://accounts.google.com/o/oauth2/v2/auth"
  val TokenEndpoint    = "https://oauth2.googleapis.com/token"
  val UserinfoEndpoint = "https://www.googleapis.com/oauth2/v3/userinfo"

  private val PrivateIpPattern =
    """https?://(?:10\.|172\.(?:1[6-9]|2\d|3[01])\.|192\.168\.|127\.)""".r.unanchored

  /** The profile in a Google answer naming an account — `userinfo`'s and `tokeninfo`'s share the claims. */
  def profile(js: JsValue, answer: String): OauthProfile =
    OauthProfile(
      sub         = (js \ "sub").asOpt[String]
                     .getOrElse(throw ProviderAnswer.missing(s"Google $answer", "sub", js)),
      email       = (js \ "email").asOpt[String],
      displayName = (js \ "name").asOpt[String],
      avatarUrl   = (js \ "picture").asOpt[String]
    )

  def isPrivateIp(uri: String): Boolean = PrivateIpPattern.findFirstIn(uri).isDefined

  def formEncode(pairs: Seq[(String, String)]): String =
    pairs.map { case (k, v) => s"${urlEncode(k)}=${urlEncode(v)}" }.mkString("&")

  def urlEncode(s: String): String = URLEncoder.encode(s, StandardCharsets.UTF_8)
}
