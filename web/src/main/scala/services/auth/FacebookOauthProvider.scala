package services.auth

import services.auth.AuthWire.{FacebookProfile, TokenAnswer}
import services.auth.GoogleOauthProvider.{formEncode, urlEncode}
import tools.HttpFetch

/**
 * Facebook OAuth (Facebook Login) — same authorization-code flow as
 * Google, two API quirks worth noting:
 *
 *   - Facebook's token exchange is a GET (with credentials in the
 *     query string), not a POST form. The response is still JSON.
 *   - The userinfo equivalent is `/me?fields=id,name,email,picture`.
 *     `picture` is a NESTED object (`{data: {url: "…"}}`) — different
 *     from Google's flat `picture` string — so the parse has an extra
 *     `\` step.
 *
 * Email scope must be explicitly requested AND the user has to accept
 * it on the consent screen. About a third of FB users decline; that's
 * why `OauthProfile.email` is `Option`. We don't fail without email —
 * we just store `None` and the user can still hide films / disable cinemas.
 *
 * `formEncode` + `urlEncode` come from `GoogleOauthProvider`'s
 * companion — these two providers are the only OAuth callers and
 * sharing the URL-build helpers avoids a third copy.
 */
class FacebookOauthProvider(http: HttpFetch, facebookAppId: settings.FacebookAppId, facebookAppSecret: settings.FacebookAppSecret) extends OauthProvider {
  private val appId     = facebookAppId.value
  private val appSecret = facebookAppSecret.value
  import FacebookOauthProvider._

  def name: String = "facebook"

  def authUrl(state: String, redirectUri: String): String =
    AuthEndpoint + "?" + formEncode(Seq(
      "client_id"    -> appId,
      "redirect_uri" -> redirectUri,
      "response_type"-> "code",
      "scope"        -> "email,public_profile",
      "state"        -> state
    ))

  def exchangeCode(code: String, redirectUri: String): OauthProfile = {
    val tokenUrl = TokenEndpoint + "?" + formEncode(Seq(
      "client_id"     -> appId,
      "client_secret" -> appSecret,
      "redirect_uri"  -> redirectUri,
      "code"          -> code
    ))
    val tokenJson   = http.get(tokenUrl)
    val tokenAnswer = ProviderAnswer.parse[TokenAnswer](tokenJson, "Facebook token")
    val accessToken = tokenAnswer.wire.accessToken
      .getOrElse(throw ProviderAnswer.tokenRefused("Facebook token", tokenAnswer))

    profile(http, accessToken).fold(refusal => throw refusal.exception, identity) // OauthProvider's contract: a refused code is an exception
  }
}

object FacebookOauthProvider {
  val AuthEndpoint     = "https://www.facebook.com/v18.0/dialog/oauth"
  val TokenEndpoint    = "https://graph.facebook.com/v18.0/oauth/access_token"
  val UserinfoEndpoint = "https://graph.facebook.com/v18.0/me"

  /** The profile `/me` answers for `accessToken` — the web flow's token and a native app's alike. */
  def profile(http: HttpFetch, accessToken: String): Either[SignInRefusal, OauthProfile] = {
    val me = ProviderAnswer.parse[FacebookProfile](http.get(UserinfoEndpoint + s"?fields=id,name,email,picture&access_token=${urlEncode(accessToken)}"), "Facebook /me")
    me.wire.id.toRight(ProviderAnswer.missing("Facebook /me", "id", me.shape)).map(sub =>
      OauthProfile(sub = sub, email = me.wire.email, displayName = me.wire.name, avatarUrl = me.wire.pictureUrl))
  }
}
