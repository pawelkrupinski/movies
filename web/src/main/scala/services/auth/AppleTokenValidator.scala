package services.auth

import tools.HttpFetch

class AppleTokenValidator(http: HttpFetch, appleBundleId: settings.AppleBundleId, clock: java.time.Clock) {
  private val bundleId = appleBundleId.value

  @volatile private var cachedKeys: Map[String, java.security.PublicKey] = Map.empty
  @volatile private var keysLoadedAt: Long = 0
  private val keysCacheTtl = 3600_000L // 1 hour

  def validate(identityToken: String, fullName: Option[String]): OauthProfile = {
    val now   = clock.millis() // once per request: the key cache's age and the token's expiry are judged on one instant
    val token = AppleJwt.parse(identityToken)
    AppleJwt.verifySignature(token, getKey(token.kid, now))
    AppleJwt.profile(token, bundleId, now, fullName)
  }

  private def getKey(kid: String, now: Long): java.security.PublicKey = {
    if (AppleJwt.keysStale(now, keysLoadedAt, keysCacheTtl, cachedKeys.contains(kid)))
      refreshKeys(now)
    cachedKeys.getOrElse(kid, throw new RuntimeException(s"Apple JWKS key not found for kid=$kid"))
  }

  private def refreshKeys(now: Long): Unit = {
    cachedKeys = AppleJwt.keysIn(http.get("https://appleid.apple.com/auth/keys"))
    keysLoadedAt = now
  }
}
