package clients.odeon

import org.scalatest.OptionValues.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.uk.{VistaAuthHarvester, VistaChain}

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Base64
import scala.concurrent.duration.*

class VistaAuthHarvesterSpec extends AnyFlatSpec with Matchers {

  /** A JWT whose payload carries `exp` (seconds) — header/signature are ignored. */
  private def jwt(expSeconds: Long): String = {
    val enc = (s: String) => Base64.getUrlEncoder.withoutPadding.encodeToString(s.getBytes(UTF_8))
    s"${enc("""{"alg":"RS256"}""")}.${enc(Json.obj("exp" -> expSeconds).toString)}.sig"
  }

  private def capturedPage: String = (Json.parse(Answer) \ "browserHtml").as[String]

  "extractToken" should "pull window.initialData.api.authToken out of the real page's HTML" in {
    val token = VistaAuthHarvester.extractToken(capturedPage).value
    capturedPage should include(s""""authToken":"$token"""")
    VistaAuthHarvester.jwtExpiryMillis(token) shouldBe Some(PageExpiryMillis)
  }

  it should "yield None when the token isn't present" in {
    VistaAuthHarvester.extractToken("<html>no token here</html>") shouldBe None
  }

  "jwtExpiryMillis" should "decode the exp claim to epoch millis" in {
    VistaAuthHarvester.jwtExpiryMillis(jwt(1_900_000_000L)) shouldBe Some(1_900_000_000_000L)
  }

  it should "yield None for a malformed token" in {
    VistaAuthHarvester.jwtExpiryMillis("not-a-jwt") shouldBe None
  }

  // The cache is the point: harvest once, then serve from memory until the token is
  // within refreshMargin of its own exp — so one background scrape every ~10h pays
  // the slow Zyte browser fetch, not every tick.
  "token()" should "harvest once and serve the cache until near expiry" in {
    var calls = 0
    var nowMs = 1_000_000_000_000L
    val expMs = nowMs + 12.hours.toMillis
    val h = new VistaAuthHarvester(VistaChain.Odeon,
      fetchPage = () => { calls += 1; Some(s"""x"authToken":"${jwt(expMs / 1000)}"x""") },
      now = () => nowMs, refreshMargin = 2.hours)

    h.token() shouldBe defined
    h.token(); h.token()
    calls shouldBe 1                                   // cached — one harvest for three reads

    nowMs = expMs - 2.hours.toMillis - 1               // a millisecond outside the refresh margin
    h.token()
    calls shouldBe 1

    nowMs = expMs - 2.hours.toMillis                   // the margin is inclusive
    h.token() shouldBe defined
    calls shouldBe 2                                   // re-harvested
  }

  // A harvest is a paid ~20 s browser fetch: a venue asking for the token meanwhile is answered with the still-valid one,
  // never parked behind the fetch (it was: the harvest ran under the harvester's monitor).
  it should "serve the still-valid token to a caller while another is harvesting" in {
    val fetching, release = new java.util.concurrent.CountDownLatch(1)
    var nowMs = 1_000_000_000_000L
    val expMs = nowMs + 12.hours.toMillis
    var first = true
    val h = new VistaAuthHarvester(VistaChain.Odeon,
      fetchPage = () => {
        if first then { first = false } else { fetching.countDown(); release.await(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) }
        Some(s"""x"authToken":"${jwt(expMs / 1000)}"x""")
      }, now = () => nowMs, refreshMargin = 2.hours)
    val token = h.token().get
    nowMs = expMs - 90.minutes.toMillis                // inside the margin: the next caller harvests
    val pool = java.util.concurrent.Executors.newFixedThreadPool(2)
    try {
      val harvesting = pool.submit[Option[String]](() => h.token())
      fetching.await(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
      pool.submit[Option[String]](() => h.token()).get(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe Some(token)
      release.countDown()
      harvesting.get(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe defined
    } finally { release.countDown(); pool.shutdownNow() }
  }

  // 2026-11-04 17:04-17:20: a harvest that failed was asked again by every Odeon chunk that wanted a token,
  // 131 paid Zyte browser fetches (and 131 warnings) in 16 minutes. A failure is remembered for a cooldown:
  // the venues ride their flicks fallback meanwhile, and the next harvest is tried once it has run out.
  it should "return None when the harvest fails, and not ask Zyte again until the cooldown has run out" in {
    var calls = 0
    var nowMs = 1_000_000_000_000L
    val h = new VistaAuthHarvester(VistaChain.Odeon, fetchPage = () => { calls += 1; None }, now = () => nowMs)
    h.token() shouldBe None
    (1 to 50).foreach(_ => h.token() shouldBe None)
    calls shouldBe 1

    nowMs += VistaAuthHarvester.FailureCooldown.toMillis
    h.token() shouldBe None
    calls shouldBe 2
  }

  // ...and a refresh that fails inside the margin keeps serving the token it already holds while that is unexpired.
  it should "keep serving a still-valid token when its early refresh fails" in {
    var nowMs = 1_000_000_000_000L
    val expMs = nowMs + 12.hours.toMillis
    var up    = true
    val h = new VistaAuthHarvester(VistaChain.Odeon,
      fetchPage = () => if up then Some(s"""x"authToken":"${jwt(expMs / 1000)}"x""") else None,
      now = () => nowMs, refreshMargin = 2.hours)
    val first = h.token()
    first shouldBe defined

    up = false
    nowMs = expMs - 90.minutes.toMillis
    h.token() shouldBe first
    nowMs = expMs
    h.token() shouldBe None
  }

  // A token Odeon revokes before its exp used to be served until that exp, every venue riding flicks meanwhile.
  "refused" should "drop the refused token, so the next token() harvests a fresh one, once" in {
    var calls  = 0
    val nowMs  = 1_000_000_000_000L
    val tokens = Iterator(jwt(nowMs / 1000 + 12 * 3600), jwt(nowMs / 1000 + 11 * 3600))
    val h = new VistaAuthHarvester(VistaChain.Odeon, fetchPage = () => { calls += 1; Some(s"""x"authToken":"${tokens.next()}"x""") },
      now = () => nowMs)
    val revoked = h.token().get
    h.refused(revoked)
    val fresh = h.token().get
    fresh should not be revoked
    calls shouldBe 2
    // every chunk that sent the revoked token is refused too: their refusals leave the fresh token alone
    (1 to 20).foreach(_ => h.refused(revoked))
    h.token() shouldBe Some(fresh)
    calls shouldBe 2
  }

  it should "count a harvest that reads the refused token again as failed, and not harvest again until the cooldown has run out" in {
    var calls = 0
    var nowMs = 1_000_000_000_000L
    val token = jwt(nowMs / 1000 + 12 * 3600)
    val h = new VistaAuthHarvester(VistaChain.Odeon, fetchPage = () => { calls += 1; Some(s"""x"authToken":"$token"x""") }, now = () => nowMs)
    h.token(); h.refused(token)
    h.token() shouldBe None
    (1 to 20).foreach { _ => h.refused(token); h.token() shouldBe None }
    calls shouldBe 2

    nowMs += VistaAuthHarvester.FailureCooldown.toMillis
    h.token() shouldBe None
    calls shouldBe 3
  }

  // A refusal of a token the harvester does not hold (another chunk's, long replaced, or none held yet) changes nothing.
  "refused" should "not blacklist a token it does not hold" in {
    val nowMs = 1_000_000_000_000L
    val token = jwt(nowMs / 1000 + 12 * 3600)
    val h = new VistaAuthHarvester(VistaChain.Odeon, fetchPage = () => Some(s"""x"authToken":"$token"x""""), now = () => nowMs)
    h.refused(token)
    h.token() shouldBe Some(token)
  }

  it should "ignore the refusal of a token other than the one it holds" in {
    var nowMs  = 1_000_000_000_000L
    val expMs  = nowMs + 12.hours.toMillis
    val held   = jwt(expMs / 1000)
    val other  = jwt(expMs / 1000 + 5)
    val tokens = Iterator(held, other)
    val h = new VistaAuthHarvester(VistaChain.Odeon, fetchPage = () => Some(s"""x"authToken":"${tokens.next()}"x"""),
      now = () => nowMs, refreshMargin = 2.hours)
    h.token() shouldBe Some(held)
    h.refused(other)                                   // cached, but another token
    nowMs = expMs - 90.minutes.toMillis
    h.token() shouldBe Some(other)
  }

  // The token harvest is a paid Zyte request like any other, and was the one Zyte call the paid-egress counter could
  // not see. `Answer` is Zyte's real `browserHtml` extract of https://www.odeon.co.uk/cinemas/, captured 2027-01-02 with
  // one POST of `ZyteClient.browserHtmlRequestBody`. Redacted before it was committed: the JWT (its signature and the
  // claims naming an account; `exp`/`iat`/`nbf` are the captured ones), the page's API, captcha and client keys, its
  // Cloudflare ray and its analytics ids. `<style>` and `<svg>` contents, which nothing reads, are emptied.
  private val Key = _root_.settings.ZyteApiKey("test-key")
  private val Answer = clients.tools.FixtureFile.read("test/resources/fixtures/odeon/zyte-browserhtml-cinemas-page.json")
  private val PageExpiryMillis = 1_798_909_208_000L

  private class Metered {
    val seen = scala.collection.mutable.ListBuffer.empty[String]
    val meter: tools.HttpOutcomeRecorder = (o: String) => seen += o
  }

  private def refusing(failure: Throwable) = new clients.zyte.RecordingZyteApi(Some(Answer)) {
    override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String = {
      super.post(url, body, contentType, headers); throw failure
    }
  }

  "zyteFetchPage" should "POST a browserHtml extract of the chain's token page with Basic auth, answer the page and count a success" in {
    val api = new clients.zyte.RecordingZyteApi(Some(Answer)); val m = new Metered
    val page = VistaAuthHarvester.zyteFetchPage(api, Some(Key), VistaChain.Odeon, m.meter)
    page shouldBe Some(capturedPage)
    VistaAuthHarvester.harvested(page, None).map(_._2) shouldBe Some(PageExpiryMillis)
    api.posts shouldBe Seq(api.Post("https://api.zyte.com/v1/extract", """{"url":"https://www.odeon.co.uk/cinemas/","browserHtml":true}""",
      "application/json", Map("Authorization" -> ("Basic " + Base64.getEncoder.encodeToString("test-key:".getBytes(UTF_8))), "Accept" -> "application/json")))
    m.seen.toList shouldBe List(tools.HttpOutcome.Success)
  }

  it should "count Zyte's own refusal by its status and answer None" in {
    val m = new Metered
    VistaAuthHarvester.zyteFetchPage(refusing(new tools.HttpStatusException(401, "POST", "https://api.zyte.com/v1/extract", None)),
      Some(Key), VistaChain.Odeon, m.meter) shouldBe None
    m.seen.toList shouldBe List(tools.HttpOutcome.Http401)
  }

  it should "count a timeout and answer None" in {
    val m = new Metered
    VistaAuthHarvester.zyteFetchPage(refusing(new java.net.http.HttpTimeoutException("slow")), Some(Key), VistaChain.Odeon, m.meter) shouldBe None
    m.seen.toList shouldBe List(tools.HttpOutcome.Timeout)
  }

  it should "answer None for an answer without the page, and not even build the port without a key" in {
    val m = new Metered; val api = new clients.zyte.RecordingZyteApi(Some("""{"statusCode":200}"""))
    VistaAuthHarvester.zyteFetchPage(api, Some(Key), VistaChain.Odeon, m.meter) shouldBe None
    VistaAuthHarvester.zyteFetchPage(fail("built the Zyte port without a key"), None, VistaChain.Odeon, m.meter) shouldBe None
  }
}
