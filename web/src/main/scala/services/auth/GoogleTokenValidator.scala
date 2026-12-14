package services.auth

import services.auth.AuthWire.GoogleAnswer
import tools.HttpFetch

class GoogleTokenValidator(http: HttpFetch, googleClientId: settings.GoogleClientId) {

  def validate(idToken: String): OauthProfile =
    GoogleTokeninfo.profile(http.get(s"https://oauth2.googleapis.com/tokeninfo?id_token=${GoogleOauthProvider.urlEncode(idToken)}"), googleClientId)
}

/** What [[GoogleTokenValidator]] decides about Google's `tokeninfo` answer, over the body it has read: the token is
 *  for this app's client (its `aud`), and names a `sub`. Pure. */
object GoogleTokeninfo {
  def profile(body: String, clientId: settings.GoogleClientId): OauthProfile = {
    val google = ProviderAnswer.parse[GoogleAnswer](body, "Google tokeninfo")
    val aud = google.wire.aud
      .getOrElse(throw new RuntimeException("Google tokeninfo missing aud"))
    if (aud != clientId.value)
      throw new RuntimeException(s"Google tokeninfo aud mismatch: expected ${clientId.value}, got $aud")
    GoogleOauthProvider.profile(google, "tokeninfo")
  }
}
