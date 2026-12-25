package services.auth

import services.auth.AuthWire.GoogleAnswer
import tools.HttpFetch

class GoogleTokenValidator(http: HttpFetch, googleClientId: settings.GoogleClientId) {

  def validate(idToken: String): Either[SignInRefusal, OauthProfile] =
    GoogleTokeninfo.profile(http.get(s"https://oauth2.googleapis.com/tokeninfo?id_token=${GoogleOauthProvider.urlEncode(idToken)}"), googleClientId)
}

/** What [[GoogleTokenValidator]] decides about Google's `tokeninfo` answer, over the body it has read: the token is
 *  for this app's client (its `aud`), and names a `sub`. Pure. */
object GoogleTokeninfo {
  def profile(body: String, clientId: settings.GoogleClientId): Either[SignInRefusal, OauthProfile] = {
    val google = ProviderAnswer.parse[GoogleAnswer](body, "Google tokeninfo")
    for {
      aud     <- google.wire.aud.toRight(SignInRefusal("Google tokeninfo missing aud"))
      _       <- Either.cond(aud == clientId.value, (), SignInRefusal(s"Google tokeninfo aud mismatch: expected ${clientId.value}, got $aud"))
      profile <- GoogleOauthProvider.profile(google, "tokeninfo")
    } yield profile
  }
}
