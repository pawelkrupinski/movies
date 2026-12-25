package services.auth

import play.api.libs.json.Json
import services.auth.AuthWire.FacebookDebug
import tools.HttpFetch

class FacebookTokenValidator(http: HttpFetch, facebookAppId: settings.FacebookAppId, facebookAppSecret: settings.FacebookAppSecret) {
  private val appSecret = facebookAppSecret.value

  def validate(accessToken: String): Either[SignInRefusal, OauthProfile] = {
    val debugUrl = s"https://graph.facebook.com/debug_token" +
      s"?input_token=${GoogleOauthProvider.urlEncode(accessToken)}" +
      s"&access_token=${GoogleOauthProvider.urlEncode(s"${facebookAppId.value}|$appSecret")}"
    FacebookDebugToken.check(http.get(debugUrl), facebookAppId).flatMap(_ => FacebookOauthProvider.profile(http, accessToken))
  }
}

/** What [[FacebookTokenValidator]] decides about Facebook's `debug_token` answer, over the body it has read: the token
 *  is valid, and was issued to this app. Refused otherwise, the validity first. Pure. */
object FacebookDebugToken {
  def check(body: String, appId: settings.FacebookAppId): Either[SignInRefusal, Unit] = {
    val debug      = Json.parse(body).as[FacebookDebug]
    val tokenAppId = debug.app.getOrElse("")
    for {
      _ <- Either.cond(debug.isValid, (), SignInRefusal("Facebook token is not valid"))
      _ <- Either.cond(tokenAppId == appId.value, (), SignInRefusal(s"Facebook token app_id mismatch: expected ${appId.value}, got $tokenAppId"))
    } yield ()
  }
}
