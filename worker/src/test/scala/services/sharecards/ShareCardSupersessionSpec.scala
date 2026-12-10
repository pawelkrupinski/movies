package services.sharecards

import models.CardId

import tools.ScratchDirectories
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.events.TaskFinished
import services.tasks.HandlerOutcome
import services.tasktypes.TaskType
import ShareCardTestKit.*

/**
 * A film's card URL names its version, and the file under it is overwritten by every render. A
 * render of inputs a newer request has replaced must therefore never land: finishing after the
 * newer render, it would put the older picture under the URL `web_movies` names for the newer one,
 * which a preview cache then keeps for a year. The case that holds the film's lock in a separate process is in
 * [[ShareCardSupersessionIntegrationSpec]].
 */
class ShareCardSupersessionSpec extends AnyFlatSpec with Matchers with org.scalatest.LoneElement with ScratchDirectories {

  private val older = film()
  private val newer = film(ratings = ratings.copy(imdb = Some(8.4)))

  "A render of inputs a newer request replaced" should "not overwrite the newer card, whichever finishes last" in {
    val rig = new Rig
    rig.service.request(rig.service.inputs(older))
    rig.service.request(rig.service.inputs(newer))
    val tasks   = drain(rig.queue)
    val handler = new RenderShareCardHandler(rig.service)
    tasks.map(_.payload("imdb")) shouldBe Seq("7.8", "8.4")

    handler.handle(tasks(1)) shouldBe HandlerOutcome.Done
    handler.handle(tasks(0)) shouldBe HandlerOutcome.Skipped
    rig.service.existing(rig.service.inputs(newer)) shouldBe defined
  }

  it should "still render when the only newer ask is older than it (a backfill's day-old sweep)" in {
    val rig = new Rig
    rig.service.request(rig.service.inputs(newer))
    rig.service.request(rig.service.inputs(older), askedAt = T0.minusSeconds(3600))
    val tasks   = drain(rig.queue)
    val handler = new RenderShareCardHandler(rig.service)
    tasks.map(handler.handle) shouldBe Seq(HandlerOutcome.Done, HandlerOutcome.Skipped)
    rig.service.existing(rig.service.inputs(newer)) shouldBe defined
  }

  // The supersession map above is per PROCESS: a replica that never saw the newer ask — the other
  // pod of a rolling deploy, or one freshly booted — renders the older task as if it were current,
  // and its rename lands the older picture under the newer card's URL. What each card was asked
  // for travels in its file, beside its version, and a write never replaces a newer ask's card.
  it should "not overwrite a newer ask's card that ANOTHER replica wrote to the shared directory" in {
    val store  = tempStore(tempDirectory)
    val podA   = new Rig(store = store, clock = clockAt(T0.plusSeconds(60)))
    val podB   = new Rig(store = store, clock = clockAt(T0))
    podB.service.request(podB.service.inputs(older))               // asked first, on pod B
    podA.service.request(podA.service.inputs(newer))               // asked a minute later, on pod A
    new RenderShareCardHandler(podA.service).handle(drain(podA.queue).loneElement) shouldBe HandlerOutcome.Done
    new RenderShareCardHandler(podB.service).handle(drain(podB.queue).loneElement)   // pod B finishes last
    podA.service.existing(podA.service.inputs(newer)) shouldBe defined
    podB.service.existing(podB.service.inputs(older)) shouldBe empty
  }

  // No lock is held across a render: a newer ask that reaches this process while a card is drawn is
  // caught at the card's commit, and the older card is never written.
  it should "not land when a newer ask arrives while it draws" in {
    val gate = new GatedDownload("https://cdn.example/poster-a.jpg")
    val rig  = new Rig(download = gate)
    val pool = java.util.concurrent.Executors.newSingleThreadExecutor()
    try {
      val drawing = pool.submit(() => rig.service.renderIfLatest(rig.service.inputs(older), Seq(ShareCardReason.NewFilm)))
      gate.entered.await(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
      rig.service.request(rig.service.inputs(newer))                     // asked while the older card is drawn
      gate.release.countDown()
      drawing.get(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe
        ShareCardMetrics.Outcome.Superseded
      rig.service.existing(rig.service.inputs(older)) shouldBe empty
    } finally { gate.release.countDown(); pool.shutdownNow(); () }
  }

  "A render" should "never wait on another film's render, even one on the same stripe" in {
    val gate    = new GatedDownload("https://cdn.example/poster-a.jpg")
    val rig     = new Rig(download = gate)
    val blocked = film(id = "fblocked")
    val stripe  = (id: String) => Math.floorMod(id.hashCode, 64)
    val other   = Iterator.from(0).map(i => s"fother$i").find(id => stripe(id) == stripe(blocked._id.value)).get
    val pool    = java.util.concurrent.Executors.newSingleThreadExecutor()
    try {
      pool.submit(() => rig.service.renderIfLatest(rig.service.inputs(blocked), Seq(ShareCardReason.NewFilm)))
      gate.entered.await(_root_.tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
      val unrelated = film(id = other, poster = "https://cdn.example/poster-b.jpg")
      _root_.tools.Answered.at("a render of an unrelated film while another film's render draws") {
        rig.service.renderIfLatest(rig.service.inputs(unrelated), Seq(ShareCardReason.NewFilm))
      } shouldBe ShareCardMetrics.Outcome.Rendered
    } finally { gate.release.countDown(); pool.shutdownNow(); () }
  }

  "A superseded first card" should "not end the film's first-publish hold: the newer render will" in {
    val rig = new Rig
    val released = collection.mutable.Buffer.empty[CardId]
    val followUp = new ShareCardFollowUp(rig.store, rig.service.superseded, _ => (), released += _)
    rig.service.enqueueRender(rig.service.inputs(older), Seq(ShareCardReason.NewFilm), RenderMode.FirstCard)
    rig.service.enqueueRender(rig.service.inputs(newer), Seq(ShareCardReason.NewFilm), RenderMode.FirstCard)
    val tasks = drain(rig.queue)

    followUp.onTaskFinished(TaskFinished(TaskType.RenderShareCard, tasks(0).dedupKey, tasks(0).payload))
    released shouldBe empty
    followUp.onTaskFinished(TaskFinished(TaskType.RenderShareCard, tasks(1).dedupKey, tasks(1).payload))
    released.toSeq shouldBe Seq(older._id)                  // the newest one drew nothing: the hold ends
  }

  /** Serves the poster at `held` only once the case opens `release`, telling `entered` it is waiting. */
  private final class GatedDownload(held: String) extends CountingDownload() {
    val entered = new java.util.concurrent.CountDownLatch(1)
    val release = new java.util.concurrent.CountDownLatch(1)
    override def fetch(url: String): Either[String, java.nio.file.Path] = {
      if (url == held) { entered.countDown(); release.await() }
      super.fetch(url)
    }
  }
}
