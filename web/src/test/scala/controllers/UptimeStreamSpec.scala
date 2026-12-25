package controllers

import tools.SpecTimeouts

import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.Materializer
import org.apache.pekko.stream.scaladsl.Sink
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsObject, Json}
import play.api.test.Helpers
import services.UptimeMonitor

import scala.concurrent.Await
import scala.concurrent.duration._

/**
 * The `/uptime/stream` SSE feed must NOT degrade as the cinema roster grows. A
 * worker poll can flip one bucket per active service in a single cycle; the old
 * feed pushed one SSE frame per changed bucket, so the page took N parses + N
 * DOM passes per poll for N scrapers. `eventSource` now coalesces a burst into
 * one batched `data: [...]` frame. These lock that the frame count tracks the
 * batch *window*, not the number of services.
 */
class UptimeStreamSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private implicit val sys: ActorSystem  = ActorSystem("uptime-stream-spec")
  private implicit val mat: Materializer = Materializer(sys)

  override def afterAll(): Unit = Await.result(sys.terminate(), SpecTimeouts.Io)

  private def controller(monitor: UptimeMonitor) =
    new UptimeStreamController(Helpers.stubControllerComponents(), TestAdminAction(), monitor,
      new UptimeBars(monitor, models.Country.Poland.zone, _root_.tools.SpecClock.Pinned))

  private def servicesIn(frame: String): Seq[String] =
    Json.parse(frame.stripPrefix("data: ").trim).as[List[JsObject]].map(o => (o \ "service").as[String])

  "the uptime SSE stream" should "coalesce a burst of per-service updates into a handful of frames, not one per service" in {
    val monitor = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    // `eventSource()` registers its listener before it returns and buffers what arrives before the
    // stream runs, so recording straight after it is safe — no head start to sleep through.
    val collecting = controller(monitor).eventSource().takeWithin(1500.millis).runWith(Sink.seq)
    val n = 100
    (1 to n).foreach(i => monitor.recordSuccess(s"svc-$i"))

    val frames = Await.result(collecting, SpecTimeouts.Io)

    // The whole point: ~100 changes arrive as a couple of frames, never ~100.
    frames.size should be < 10
    frames.foreach(_ should startWith ("data: ["))

    // …yet every service still surfaces exactly once across the batched frames.
    val services = frames.flatMap(servicesIn)
    services.size shouldBe n
    services.toSet shouldBe (1 to n).map(i => s"svc-$i").toSet
  }

  it should "emit nothing while idle — no empty-batch spam" in {
    val monitor = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    val frames = Await.result(
      controller(monitor).eventSource().takeWithin(700.millis).runWith(Sink.seq), SpecTimeouts.Io)
    frames shouldBe empty
  }

  /** The updates in the first frame the stream sends once `recorded` reaches its monitor. */
  private def firstFrameAfter(recorded: UptimeMonitor => Unit): List[JsObject] = {
    val monitor    = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    val collecting = controller(monitor).eventSource().take(1).runWith(Sink.seq)
    recorded(monitor)
    Json.parse(Await.result(collecting, SpecTimeouts.Io).head.stripPrefix("data: ").trim).as[List[JsObject]]
  }

  it should "deliver a lone update as a one-element batch frame" in {
    val updates = firstFrameAfter(_.recordFailure("TMDB", "boom"))
    updates should have size 1
    (updates.head \ "service").as[String] shouldBe "TMDB"
    (updates.head \ "status").as[String] shouldBe "red"
  }

  // The white "no screenings" bar is driven entirely by the BarData JSON the
  // feed pushes: a scrape that came back empty must surface as status "zero"
  // with a non-zero `zeroes` count, never green.
  it should "surface an empty scrape as a zero-status bar in the JSON frame" in {
    val updates = firstFrameAfter(_.recordEmpty("Multikino Stary Browar", 120L))
    updates should have size 1
    (updates.head \ "status").as[String] shouldBe "zero"
    (updates.head \ "zeroes").as[Int] shouldBe 1
    (updates.head \ "successes").as[Int] shouldBe 0
  }

  "a monitor listener that throws (a stream's gone bad)" should "be logged at ERROR, the listeners after it still told" in {
    val monitor = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    var told    = 0
    monitor.addListener((_, _) => throw new IllegalStateException("listener broke"))
    monitor.addListener((_, _) => told += 1)
    val events = _root_.tools.LogCapture.capture("services.UptimeMonitor")(monitor.recordSuccess("TMDB"))
    told shouldBe 1
    events.filter(_.getLevel == ch.qos.logback.classic.Level.ERROR).map(_.getFormattedMessage) shouldBe
      Seq("Uptime listener failed on TMDB's bucket: listener broke")
  }
}
