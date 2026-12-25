package services.auth

import tools.HttpFetch

class AppleTokenValidator(http: HttpFetch, appleBundleId: settings.AppleBundleId, clock: java.time.Clock) {

  // The keys and when they were loaded, ONE value: one request refreshes at a time and the rest read the last keys.
  private val keys = new tools.concurrent.ExpiringSnapshot[(Map[String, java.security.PublicKey], Long)]
  private val keysCacheTtl = 3600_000L // 1 hour

  def validate(identityToken: String, fullName: Option[String]): Either[SignInRefusal, OauthProfile] = {
    val now = clock.millis() // once per request: the key cache's age and the token's expiry are judged on one instant
    for {
      token   <- AppleJwt.parse(identityToken)
      key     <- getKey(token.kid, now)
      _       <- AppleJwt.verifySignature(token, key)
      profile <- AppleJwt.profile(token, appleBundleId, now, fullName)
    } yield profile
  }

  private def getKey(kid: String, now: Long): Either[SignInRefusal, java.security.PublicKey] = {
    val stale = (held: Option[(Map[String, java.security.PublicKey], Long)]) =>
      AppleJwt.keysStale(now, held.fold(0L)(_._2), keysCacheTtl, held.fold(Set.empty[String])(_._1.keySet), kid)
    keys.get(stale)(Some((AppleJwt.keysIn(http.get("https://appleid.apple.com/auth/keys")), now)))
      .flatMap(_._1.get(kid)).toRight(SignInRefusal(s"Apple JWKS key not found for kid=$kid"))
  }
}
