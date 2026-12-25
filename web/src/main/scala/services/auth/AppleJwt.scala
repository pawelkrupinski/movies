package services.auth

import java.math.BigInteger
import java.security.spec.RSAPublicKeySpec
import java.security.{KeyFactory, PublicKey, Signature}
import java.util.Base64

import play.api.libs.json.Json
import services.auth.AuthWire.{AppleClaims, AppleHeader, AppleKeys}

/**
 * Everything [[AppleTokenValidator]] decides about a Sign in with Apple identity token, over values it has
 * already read: the token's shape, whether the cached signing keys are still good, the signature, and the
 * claims against the bundle id and the time. Pure: the key fetch and the clock stay in the validator.
 */
object AppleJwt {

  private val Issuer = "https://appleid.apple.com"

  /** A token split into its three dot-separated segments, with the header's `kid` read. */
  final case class Token(header: String, claims: String, signature: String, kid: String)

  /** `identityToken`'s segments and the signing key id its header names; refused for a token that is no RS256 JWT. */
  def parse(identityToken: String): Either[SignInRefusal, Token] = {
    val parts = identityToken.split('.')
    if (parts.length < 3) Left(SignInRefusal("Apple identity token is not a valid JWT"))
    else {
      val header = Json.parse(Base64.getUrlDecoder.decode(parts(0))).as[AppleHeader]
      val alg    = header.alg.getOrElse("RS256")
      header.kid.toRight(SignInRefusal("Apple JWT missing kid")).filterOrElse(_ => alg == "RS256", SignInRefusal(s"Unsupported Apple JWT algorithm: $alg"))
        .map(Token(parts(0), parts(1), parts(2), _))
    }
  }

  /** Whether the cached keys must be fetched again: they are older than `ttlMillis`, or lack the key `kid` asks for. */
  def keysStale(nowMillis: Long, loadedAtMillis: Long, ttlMillis: Long, cachedKids: Set[String], kid: String): Boolean =
    nowMillis - loadedAtMillis > ttlMillis || !cachedKids.contains(kid)

  /** The signing keys of an Apple `/auth/keys` answer, by `kid`. */
  def keysIn(body: String): Map[String, PublicKey] = {
    Json.parse(body).as[AppleKeys].keys.flatMap { k =>
      for {
        kid <- k.kid
        n   <- k.n
        e   <- k.e
      } yield {
        val modulus  = new BigInteger(1, Base64.getUrlDecoder.decode(n))
        val exponent = new BigInteger(1, Base64.getUrlDecoder.decode(e))
        kid -> KeyFactory.getInstance("RSA").generatePublic(new RSAPublicKeySpec(modulus, exponent))
      }
    }.toMap
  }

  /** Refused unless `token`'s signature verifies under `publicKey`. */
  def verifySignature(token: Token, publicKey: PublicKey): Either[SignInRefusal, Unit] = {
    val signedContent = s"${token.header}.${token.claims}".getBytes("UTF-8")
    val signature     = Base64.getUrlDecoder.decode(token.signature)
    val sig           = Signature.getInstance("SHA256withRSA")
    sig.initVerify(publicKey)
    sig.update(signedContent)
    Either.cond(sig.verify(signature), (), SignInRefusal("Apple JWT signature verification failed"))
  }

  /** The profile `token`'s claims describe, for this app's `bundleId` at `nowMillis`; throws refused for the wrong issuer or audience, an expired token, or no `sub`. */
  def profile(token: Token, bundleId: settings.AppleBundleId, nowMillis: Long, fullName: Option[String]): Either[SignInRefusal, OauthProfile] = {
    val claims = Json.parse(Base64.getUrlDecoder.decode(token.claims)).as[AppleClaims]
    val iss = claims.iss.getOrElse("")
    val aud = claims.aud.getOrElse("")
    val exp = claims.exp.getOrElse(0L)
    for {
      _   <- Either.cond(iss == Issuer, (), SignInRefusal(s"Apple JWT iss mismatch: $iss"))
      _   <- Either.cond(aud == bundleId.value, (), SignInRefusal(s"Apple JWT aud mismatch: expected ${bundleId.value}, got $aud"))
      _   <- Either.cond(exp * 1000 >= nowMillis, (), SignInRefusal("Apple JWT expired"))
      sub <- claims.sub.toRight(SignInRefusal("Apple JWT missing sub"))
    } yield OauthProfile(sub = sub, email = claims.email, displayName = fullName, avatarUrl = None)
  }
}
