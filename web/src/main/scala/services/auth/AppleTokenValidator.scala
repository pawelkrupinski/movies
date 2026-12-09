package services.auth

import tools.HttpFetch

class AppleTokenValidator(http: HttpFetch, appleBundleId: settings.AppleBundleId, clock: java.time.Clock) {
  private val bundleId = appleBundleId.value

  // The keys and when they were loaded, ONE value: one request refreshes at a time and the rest read the last keys.
  private val keys = new tools.concurrent.ExpiringSnapshot[(Map[String, java.security.PublicKey], Long)]
  private val keysCacheTtl = 3600_000L // 1 hour

  def validate(identityToken: String, fullName: Option[String]): OauthProfile = {
    val now   = clock.millis() // once per request: the key cache's age and the token's expiry are judged on one instant
    val token = AppleJwt.parse(identityToken)
    AppleJwt.verifySignature(token, getKey(token.kid, now))
    AppleJwt.profile(token, bundleId, now, fullName)
  }

  private def getKey(kid: String, now: Long): java.security.PublicKey = {
    val stale = (held: Option[(Map[String, java.security.PublicKey], Long)]) =>
      AppleJwt.keysStale(now, held.fold(0L)(_._2), keysCacheTtl, held.fold(Set.empty[String])(_._1.keySet), kid)
    keys.get(stale)(Some((AppleJwt.keysIn(http.get("https://appleid.apple.com/auth/keys")), now)))
      .flatMap(_._1.get(kid)).getOrElse(throw new RuntimeException(s"Apple JWKS key not found for kid=$kid"))
  }
}
