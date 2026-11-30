package services.auth

import tools.HttpFetch

class AppleTokenValidator(http: HttpFetch, appleBundleId: settings.AppleBundleId, clock: java.time.Clock) {
  private val bundleId = appleBundleId.value

  @volatile private var cachedKeys: Map[String, java.security.PublicKey] = Map.empty
  @volatile private var keysLoadedAt: Long = 0
  private val keysCacheTtl = 3600_000L // 1 hour

  def validate(identityToken: String, fullName: Option[String]): OauthProfile = {
    val token = AppleJwt.parse(identityToken)
    AppleJwt.verifySignature(token, getKey(token.kid))
    AppleJwt.profile(token, bundleId, clock.millis(), fullName)
  }

  private def getKey(kid: String): java.security.PublicKey = {
    if (AppleJwt.keysStale(clock.millis(), keysLoadedAt, keysCacheTtl, cachedKeys.contains(kid)))
      refreshKeys()
    cachedKeys.getOrElse(kid, throw new RuntimeException(s"Apple JWKS key not found for kid=$kid"))
  }

  private def refreshKeys(): Unit = {
    cachedKeys = AppleJwt.keysIn(http.get("https://appleid.apple.com/auth/keys"))
    keysLoadedAt = clock.millis()
  }
}
