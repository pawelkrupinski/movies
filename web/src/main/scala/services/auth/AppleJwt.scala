package services.auth

import java.math.BigInteger
import java.security.spec.RSAPublicKeySpec
import java.security.{KeyFactory, PublicKey, Signature}
import java.util.Base64

import play.api.libs.json.{JsArray, JsValue, Json}

/**
 * Everything [[AppleTokenValidator]] decides about a Sign in with Apple identity token, over values it has
 * already read: the token's shape, whether the cached signing keys are still good, the signature, and the
 * claims against the bundle id and the time. Pure: the key fetch and the clock stay in the validator.
 */
object AppleJwt {

  private val Issuer = "https://appleid.apple.com"

  /** A token split into its three dot-separated segments, with the header's `kid` read. */
  final case class Token(header: String, claims: String, signature: String, kid: String)

  /** `identityToken`'s segments and the signing key id its header names; throws for a token that is no RS256 JWT. */
  def parse(identityToken: String): Token = {
    val parts = identityToken.split('.')
    if (parts.length < 3) throw new RuntimeException("Apple identity token is not a valid JWT")

    val headerJson = Json.parse(Base64.getUrlDecoder.decode(parts(0)))
    val kid = (headerJson \ "kid").asOpt[String]
      .getOrElse(throw new RuntimeException("Apple JWT missing kid"))
    val alg = (headerJson \ "alg").asOpt[String].getOrElse("RS256")
    if (alg != "RS256") throw new RuntimeException(s"Unsupported Apple JWT algorithm: $alg")
    Token(parts(0), parts(1), parts(2), kid)
  }

  /** Whether the cached keys must be fetched again: they are older than `ttlMillis`, or lack the key `kid` asks for. */
  def keysStale(nowMillis: Long, loadedAtMillis: Long, ttlMillis: Long, cachedKids: Set[String], kid: String): Boolean =
    nowMillis - loadedAtMillis > ttlMillis || !cachedKids.contains(kid)

  /** The signing keys of an Apple `/auth/keys` answer, by `kid`. */
  def keysIn(body: String): Map[String, PublicKey] = {
    val keys = (Json.parse(body) \ "keys").asOpt[JsArray].map(_.value.toSeq).getOrElse(Seq.empty)
    keys.flatMap { k =>
      for {
        kid <- (k \ "kid").asOpt[String]
        n   <- (k \ "n").asOpt[String]
        e   <- (k \ "e").asOpt[String]
      } yield {
        val modulus  = new BigInteger(1, Base64.getUrlDecoder.decode(n))
        val exponent = new BigInteger(1, Base64.getUrlDecoder.decode(e))
        kid -> KeyFactory.getInstance("RSA").generatePublic(new RSAPublicKeySpec(modulus, exponent))
      }
    }.toMap
  }

  /** Throws unless `token`'s signature verifies under `publicKey`. */
  def verifySignature(token: Token, publicKey: PublicKey): Unit = {
    val signedContent = s"${token.header}.${token.claims}".getBytes("UTF-8")
    val signature     = Base64.getUrlDecoder.decode(token.signature)
    val sig           = Signature.getInstance("SHA256withRSA")
    sig.initVerify(publicKey)
    sig.update(signedContent)
    if (!sig.verify(signature))
      throw new RuntimeException("Apple JWT signature verification failed")
  }

  /** The profile `token`'s claims describe, for this app's `bundleId` at `nowMillis`; throws for the wrong issuer or audience, an expired token, or no `sub`. */
  def profile(token: Token, bundleId: settings.AppleBundleId, nowMillis: Long, fullName: Option[String]): OauthProfile = {
    val claimsJson: JsValue = Json.parse(Base64.getUrlDecoder.decode(token.claims))
    val iss = (claimsJson \ "iss").asOpt[String].getOrElse("")
    if (iss != Issuer)
      throw new RuntimeException(s"Apple JWT iss mismatch: $iss")
    val aud = (claimsJson \ "aud").asOpt[String].getOrElse("")
    if (aud != bundleId.value)
      throw new RuntimeException(s"Apple JWT aud mismatch: expected ${bundleId.value}, got $aud")
    val exp = (claimsJson \ "exp").asOpt[Long].getOrElse(0L)
    if (exp * 1000 < nowMillis)
      throw new RuntimeException("Apple JWT expired")

    OauthProfile(
      sub         = (claimsJson \ "sub").asOpt[String]
                      .getOrElse(throw new RuntimeException("Apple JWT missing sub")),
      email       = (claimsJson \ "email").asOpt[String],
      displayName = fullName,
      avatarUrl   = None
    )
  }
}
