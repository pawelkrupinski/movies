package clients.curzon

import clients.tools.{FixtureFile, ScriptedByUrlHttpFetch}
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{CurzonClient, CurzonSharedOcapi, VistaBearer, VistaChain, VistaOcapi, VistaSiteId}

import java.time.{Instant, LocalDate}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

/**
 * Curzon's venues share ONE estate-wide ocapi answer a day (and one for their days), where each used to ask for its
 * own. Replays REAL payloads captured live 2026-12-05 for Soho, Bloomsbury and Camden: each venue's own
 * `siteIds=<id>` answer, and the one `siteIds=SOH1&siteIds=BLO1&siteIds=CAM1` answer. NEVER hits the network.
 */
class CurzonSharedOcapiSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val estate = Seq("SOH1", "BLO1", "CAM1")
  private val day    = "2026-12-07"
  private val today  = LocalDate.of(2026, 12, 5)
  private val base   = "test/resources/fixtures/curzon/digital-api.curzon.com/ocapi/v1/estate"

  private def recorded(kind: String, sites: String): String = FixtureFile.read(s"$base/$kind$sites.json")

  /** The captured answer to `url`, counting the calls made: the estate's when it asks for all three venues, else its own venue's. */
  private def ocapi(calls: AtomicInteger): String => String = url => {
    calls.incrementAndGet()
    val asked = "siteIds=([A-Z0-9]+)".r.findAllMatchIn(url).map(_.group(1)).toSeq
    val sites = if (asked == estate) estate.mkString("-") else asked.loneElement
    if (url.contains("film-screening-dates")) recorded("film-screening-dates-", sites)
    else recorded(s"showtimes-$day-", sites)
  }

  private implicit class Lone[A](xs: Seq[A]) { def loneElement: A = { xs.size shouldBe 1; xs.head } }

  private def source(calls: AtomicInteger) = new VistaOcapi(VistaChain.Curzon, new ScriptedByUrlHttpFetch(ocapi(calls)), VistaBearer.fixed(Some("t")))

  private def shared(calls: AtomicInteger, now: () => Instant = () => Instant.EPOCH) =
    new CurzonSharedOcapi(source(calls), estate.map(VistaSiteId(_)), now)

  private def clients(src: services.cinemas.uk.VistaSource) =
    estate.map(id => new CurzonClient(src, VistaSiteId(id), UkRoster("CurzonSoho"), today))

  "the estate's shared answer" should "give every venue the same days and the same films and showtimes as its own call" in {
    val sharedCalls, ownCalls = new AtomicInteger(0)
    val viaShared = clients(shared(sharedCalls))
    val viaOwn    = clients(source(ownCalls))

    viaShared.map(_.planChunks()) shouldBe viaOwn.map(_.planChunks())
    viaShared.map(_.planChunks()).foreach(_ should not be empty)
    val sharedDay = viaShared.map(_.fetchChunk(day))
    sharedDay shouldBe viaOwn.map(_.fetchChunk(day))
    sharedDay.map(_.flatMap(_.showtimes).size).foreach(_ should be > 10)
    sharedDay.map(_.map(_.movie.title).toSet).distinct.size shouldBe 3 // three venues, three different programmes: nothing leaks between them
  }

  it should "cost one call for the days and one for each day, however many venues ask" in {
    val sharedCalls, ownCalls = new AtomicInteger(0)
    clients(shared(sharedCalls)).foreach { c => c.planChunks(); c.fetchChunk(day) }
    sharedCalls.get shouldBe 2
    clients(source(ownCalls)).foreach { c => c.planChunks(); c.fetchChunk(day) }
    ownCalls.get shouldBe 6
  }

  it should "keep the answers it holds gzipped: the round's day held in under a quarter of its text" in {
    val src = shared(new AtomicInteger(0))
    clients(src).foreach { c => c.planChunks(); c.fetchChunk(day) }
    val text = Seq(recorded("film-screening-dates-", estate.mkString("-")), recorded(s"showtimes-$day-", estate.mkString("-")))
      .map(_.getBytes(java.nio.charset.StandardCharsets.UTF_8).length.toLong).sum
    src.heldBytes should be > 0L
    src.heldBytes should be < text / 4
  }

  it should "be fetched again once older than its TTL, and not before" in {
    val calls = new AtomicInteger(0)
    val now   = new AtomicReference(Instant.parse("2026-12-05T10:00:00Z"))
    val src   = shared(calls, () => now.get())
    src.showtimes(VistaSiteId("SOH1"), day); src.showtimes(VistaSiteId("BLO1"), day)
    calls.get shouldBe 1
    now.set(now.get().plusSeconds(CurzonSharedOcapi.Ttl.toSeconds - 1)); src.showtimes(VistaSiteId("CAM1"), day)
    calls.get shouldBe 1
    now.set(now.get().plusSeconds(60)); src.showtimes(VistaSiteId("CAM1"), day)
    calls.get shouldBe 2
  }

  it should "throw for a venue whose fetch fails, so it keeps its last listing" in {
    val failing = new CurzonSharedOcapi(new VistaOcapi(VistaChain.Curzon, new ScriptedByUrlHttpFetch(_ => throw new java.io.IOException("403")),
      VistaBearer.fixed(Some("t"))), estate.map(VistaSiteId(_)), () => Instant.EPOCH)
    an[java.io.IOException] should be thrownBy failing.screeningDates(VistaSiteId("SOH1"))
  }

  "the estate's URLs" should "repeat siteIds, as Curzon's ocapi answers (a comma list or none is a 400)" in {
    val asked = new AtomicReference(Seq.empty[String])
    val spy   = new ScriptedByUrlHttpFetch(url => { asked.updateAndGet(_ :+ url); recorded("film-screening-dates-", "SOH1-BLO1-CAM1") })
    new CurzonSharedOcapi(new VistaOcapi(VistaChain.Curzon, spy, VistaBearer.fixed(Some("t"))), estate.map(VistaSiteId(_)), () => Instant.EPOCH).screeningDates(VistaSiteId("SOH1"))
    asked.get shouldBe Seq("https://digital-api.curzon.com/ocapi/v1/film-screening-dates?siteIds=SOH1&siteIds=BLO1&siteIds=CAM1")
  }
}
