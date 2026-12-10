package services.auth

import play.api.libs.json.Json
import tools.HttpFetch

class FacebookTokenValidator(http: HttpFetch, facebookAppId: settings.FacebookAppId, facebookAppSecret: settings.FacebookAppSecret) {
  private val appSecret = facebookAppSecret.value

  def validate(accessToken: String): OauthProfile = {
    val debugUrl = s"https://graph.facebook.com/debug_token" +
      s"?input_token=${GoogleOauthProvider.urlEncode(accessToken)}" +
      s"&access_token=${GoogleOauthProvider.urlEncode(s"${facebookAppId.value}|$appSecret")}"
    FacebookDebugToken.check(http.get(debugUrl), facebookAppId)
    FacebookOauthProvider.profile(http, accessToken)
  }
}

/** What [[FacebookTokenValidator]] decides about Facebook's `debug_token` answer, over the body it has read: the token
 *  is valid, and was issued to this app. Throws otherwise, the validity first. Pure. */
object FacebookDebugToken {
  def check(body: String, appId: settings.FacebookAppId): Unit = {
    val data = Json.parse(body) \ "data"
    val isValid = (data \ "is_valid").asOpt[Boolean].getOrElse(false)
    if (!isValid) throw new RuntimeException("Facebook token is not valid")
    val tokenAppId = (data \ "app_id").asOpt[String].getOrElse("")
    if (tokenAppId != appId.value)
      throw new RuntimeException(s"Facebook token app_id mismatch: expected ${appId.value}, got $tokenAppId")
  }
}
