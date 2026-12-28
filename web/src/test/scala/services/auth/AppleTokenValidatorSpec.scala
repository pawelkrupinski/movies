package services.auth

import java.nio.charset.StandardCharsets.UTF_8
import java.security.interfaces.RSAPublicKey
import java.security.{KeyPair, KeyPairGenerator, Signature}
import java.time.Instant
import java.util.Base64
import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.EitherValues
import org.scalatest.matchers.should.Matchers
import settings.AppleBundleId
import tools.{MutableClock, SpecTimeouts}

/** The key cache: fetched once while fresh, and when it goes stale ONE request fetches while the rest read the last keys. */
class AppleTokenValidatorSpec extends AnyFlatSpec with Matchers with EitherValues {
  private val Start = Instant.parse("2026-12-01T10:00:00Z")
  private val b64   = Base64.getUrlEncoder.withoutPadding
  private val keys: KeyPair = { val g = KeyPairGenerator.getInstance("RSA"); g.initialize(2048); g.generateKeyPair() }

  private def jwks: String = {
    val pub = keys.getPublic.asInstanceOf[RSAPublicKey]
    s"""{"keys":[{"kid":"k1","n":"${b64.encodeToString(pub.getModulus.toByteArray)}","e":"${b64.encodeToString(pub.getPublicExponent.toByteArray)}"}]}"""
  }

  private def token: String = {
    def part(json: String) = b64.encodeToString(json.getBytes(UTF_8))
    val body = part("""{"kid":"k1","alg":"RS256"}""") + "." + part(
      s"""{"iss":"https://appleid.apple.com","aud":"dev.kinowo.Kinowo","sub":"apple-1","exp":${Start.getEpochSecond + 86400}}""")
    val signer = Signature.getInstance("SHA256withRSA")
    signer.initSign(keys.getPrivate); signer.update(body.getBytes(UTF_8))
    body + "." + b64.encodeToString(signer.sign())
  }

  "AppleTokenValidator" should "fetch the keys once while they are fresh" in {
    val fetched   = new AtomicInteger
    val validator = new AppleTokenValidator(new clients.tools.ScriptedByUrlHttpFetch(_ => { fetched.incrementAndGet(); jwks }),
      AppleBundleId("dev.kinowo.Kinowo"), new MutableClock(Start))
    validator.validate(token, None).value.sub shouldBe "apple-1"
    validator.validate(token, None).value.sub shouldBe "apple-1"
    fetched.get shouldBe 1
  }

  it should "let one request refetch stale keys while another is answered from the last ones" in {
    val clock      = new MutableClock(Start)
    val fetches    = new AtomicInteger
    val refetching, release = new CountDownLatch(1)
    val validator = new AppleTokenValidator(new clients.tools.ScriptedByUrlHttpFetch(_ => {
      if fetches.incrementAndGet() > 1 then { refetching.countDown(); release.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) }
      jwks
    }), AppleBundleId("dev.kinowo.Kinowo"), clock)
    validator.validate(token, None).value                      // loads the keys
    clock.setTo(Start.plusSeconds(2 * 3600))              // past the one-hour ttl: the keys are stale
    val pool = Executors.newFixedThreadPool(2)
    try {
      val first = pool.submit[OauthProfile](() => validator.validate(token, None).value)
      refetching.await(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS) shouldBe true
      // answered from the last keys while the refetch is held open: a regression blocks here or fetches again
      pool.submit[OauthProfile](() => validator.validate(token, None).value).get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS).sub shouldBe "apple-1"
      fetches.get shouldBe 2
      release.countDown()
      first.get(SpecTimeouts.Io.toMillis, TimeUnit.MILLISECONDS).sub shouldBe "apple-1"
    } finally { release.countDown(); pool.shutdownNow() }
  }
}
