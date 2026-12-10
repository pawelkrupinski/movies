package services.sharecards

import models.CardId

import tools.ScratchDirectories
import com.sun.net.httpserver.HttpServer
import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ShareCardTestKit.*

import java.net.InetSocketAddress

/** Films whose posters all fail still get a card (without a poster, replaced once one works), and
 *  every poster failure says why. */
class PosterFallbackSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private final class MetricsRig(countingDownload: CountingDownload) extends Rig(download = countingDownload) {
    val series = new ShareCardMetrics.Series(Seq("pl"), new PrometheusRegistry)
    override val metrics = series.forCountry("pl")
  }
  private def metricsRig(download: CountingDownload) = new MetricsRig(download)

  "A film none of whose posters work" should "get a card without a poster, which counts as its card" in {
    val rig = metricsRig(new CountingDownload(failing = Set("https://cdn.example/poster-a.jpg")))
    val inputs = rig.service.inputs(film())
    rig.service.render(inputs, Seq(ShareCardReason.NewFilm)) shouldBe ShareCardMetrics.Outcome.RenderedNoPoster
    rig.service.existing(inputs) shouldBe Some(inputs.version(None))
    rig.service.readyToPublish(film()) shouldBe true
    javax.imageio.ImageIO.read(rig.store.cardPath(film()._id).toFile).getWidth shouldBe 1200
    rig.series.renderCount("pl", ShareCardMetrics.Outcome.RenderedNoPoster, ShareCardReason.NewFilm) shouldBe 1
    // A projection does not re-render it every time: it IS the film's card for now.
    rig.service.onProjected(film())
    drain(rig.queue) shouldBe empty
  }

  it should "have the poster retried later, and the card replaced once one works" in {
    val store = tempStore(tempDirectory)
    val broken = new Rig(store = store, download = new CountingDownload(failing = Set("https://cdn.example/poster-a.jpg")))
    broken.service.render(broken.service.inputs(film()), Seq(ShareCardReason.NewFilm))
    val noPoster = broken.service.current(film()).get

    val fixed = new Rig(store = store)
    fixed.readModel.upsertMovie(film().copy(shareCard = Some(noPoster)))
    fixed.readModel.upsertScreening(screening(film()._id))
    val backfill = new ShareCardBackfill(fixed.service, fixed.readModel, fixed.queue, fixed.metrics, fixed.clock, ShareCardTestKit.OnCaller)
    ShareCardBackfill.onTaskFinished(backfill)(services.events.TaskFinished(services.tasktypes.TaskType.PruneShareCards, "share-card-budget",
      Map(PruneShareCardsHandler.ModeKey -> PruneShareCardsHandler.Budget)))
    val tasks = drain(fixed.queue)
    tasks should have size 1
    val task = tasks.head
    new RenderShareCardHandler(fixed.service).handle(task) shouldBe services.tasks.HandlerOutcome.Done
    fixed.service.existing(fixed.service.inputs(film())) shouldBe Some(fixed.service.inputs(film()).version(Some(film().posterUrl.get)))
    fixed.service.current(film()) should not be Some(noPoster)
  }

  "A poster fetch failure" should "be counted with its reason" in {
    val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    def route(path: String, status: Int, body: Array[Byte]): Unit =
      server.createContext(path, exchange => { exchange.sendResponseHeaders(status, body.length.toLong); exchange.getResponseBody.write(body); exchange.close() })
    route("/missing.jpg", 404, "nope".getBytes)
    route("/broken.jpg", 503, "down".getBytes)
    route("/huge.jpg", 200, new Array[Byte](4096))
    route("/garbage.jpg", 200, "not an image at all".getBytes)
    server.start()
    try {
      val base = s"http://127.0.0.1:${server.getAddress.getPort}"
      val series = new ShareCardMetrics.Series(Seq("pl"), new PrometheusRegistry)
      val posters = new ShareCardPosters(tempStore(tempDirectory), new HttpPosterDownload(maxBytes = 1024), new VipsPosterShrinker(binary = None), series.forCountry("pl"), _root_.tools.SpecStopwatch.Frozen)
      Seq("missing", "broken", "huge", "garbage").foreach(name => posters.load(CardId(s"f$name"), Seq(s"$base/$name.jpg")) shouldBe None)
      Seq(PosterFailure.Http4xx, PosterFailure.Http5xx, PosterFailure.TooLarge, PosterFailure.DecodeError)
        .foreach(reason => withClue(reason) { series.posterFetchCount("pl", reason) shouldBe 1 })
    } finally server.stop(0)
  }

  it should "name a progressive poster the header refused" in {
    val giant = PosterMemoryCapSpec.jpegHeader(8000, 12000, progressive = true)
    new VipsPosterShrinker(binary = None).coverSlot(giant) shouldBe Left(PosterFailure.ProgressiveEstimate)
  }

  "A poster download" should "send its origin as the Referer, which hotlink rules refuse a download without" in {
    // biletyna.pl answers a poster request with no Referer 403 and any Referer 200 (checked from
    // the k3s worker, 2026-09-24): every biletyna poster failed there as http_4xx.
    val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
    val jpeg   = "poster bytes".getBytes
    val sent   = new java.util.concurrent.atomic.AtomicReference[String]()
    server.createContext("/file/get/id/1", exchange => {
      sent.set(exchange.getRequestHeaders.getFirst("Referer"))
      val status = if (sent.get != null) 200 else 403
      exchange.sendResponseHeaders(status, jpeg.length.toLong); exchange.getResponseBody.write(jpeg); exchange.close()
    })
    server.start()
    try {
      val origin = s"http://127.0.0.1:${server.getAddress.getPort}"
      val file   = new HttpPosterDownload().fetch(s"$origin/file/get/id/1")
      file.map(java.nio.file.Files.size) shouldBe Right(jpeg.length.toLong)
      file.foreach(java.nio.file.Files.deleteIfExists)
      sent.get shouldBe s"$origin/"
    } finally server.stop(0)
  }
}
