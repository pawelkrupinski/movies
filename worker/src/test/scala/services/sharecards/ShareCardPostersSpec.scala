package services.sharecards

import models.CardId

import tools.ScratchDirectories
import tools.SpecTimeouts

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ShareCardTestKit.*

import java.io.ByteArrayInputStream
import java.nio.file.Files
import javax.imageio.ImageIO
import tools.SpecCleanup.afterwards
import tools.ThePoint.thePoint

/** The cases that run a real vips child are in [[ShareCardPostersIntegrationSpec]]. */
class ShareCardPostersSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private val url = "https://cdn.example/poster-a.jpg"

  private val film1 = "f0123456789abcd"

  "The poster cache" should "fetch a film's poster once, cache it slot-sized, and serve the next render from disk" in {
    val rig = new Rig
    rig.posters.load(CardId(film1), Seq(url)).map { case (chosen, i) => (chosen, i.getWidth, i.getHeight) } shouldBe Some((url, 420, 630))
    rig.download.total shouldBe 1
    val cached = rig.store.posterPath(CardId(film1))
    rig.store.version(cached) shouldBe Some(ShareCardPosters.key(url))
    val slot = ImageIO.read(cached.toFile)
    thePoint {
      (slot.getWidth, slot.getHeight) shouldBe ((420, 630))

      rig.posters.load(CardId(film1), Seq(url)) shouldBe defined
      rig.download.total shouldBe 1                                  // no fetch for a cached poster
    }
  }

  it should "overwrite the film's one poster when its poster changes" in {
    val rig = new Rig
    rig.posters.load(CardId(film1), Seq(url))
    thePoint {
      rig.posters.load(CardId(film1), Seq("https://cdn.example/new.jpg")).map(_._1) shouldBe Some("https://cdn.example/new.jpg")
      rig.download.total shouldBe 2
      rig.store.version(rig.store.posterPath(CardId(film1))) shouldBe Some(ShareCardPosters.key("https://cdn.example/new.jpg"))
      Files.list(rig.store.root.resolve(ShareCardStore.PosterDir)).count() shouldBe 1
    }
  }

  it should "use a cached fallback rather than refetch a primary that keeps failing" in {
    val primary = "https://multikino.example/403.jpg"
    val rig = new Rig(download = new CountingDownload(failing = Set(primary)))
    thePoint {
      rig.posters.load(CardId(film1), Seq(primary, url)).map(_._1) shouldBe Some(url)
      rig.posters.load(CardId(film1), Seq(primary, url)).map(_._1) shouldBe Some(url)
      rig.download.calls.get(primary).get shouldBe 1
      rig.download.calls.get(url).get shouldBe 1
    }
  }

  // A full directory refuses the poster file, a NEW file, while a card already on disk is still
  // overwritten in place: losing the poster there re-drew a film's card WITHOUT the poster it had.
  it should "still hand back a downloaded poster when the directory has no room to cache it" in {
    val full  = new ShareCardRoom(0L, () => Long.MaxValue)
    full.measured(2, settings.ShareCardStorageBudget(1))
    val store = new ShareCardStore(tempDirectory("share-cards-"), full)
    val rig   = new Rig(store = store)
    thePoint {
      rig.posters.load(CardId(film1), Seq(url)).map(_._1) shouldBe Some(url)
      Files.exists(store.posterPath(CardId(film1))) shouldBe false
    }
  }

  "A film's poster load" should "count once per film: a failing primary whose fallback works is no failure" in {
    val primary  = "https://multikino.example/403.jpg"
    val series   = new ShareCardMetrics.Series(Seq("pl"), new io.prometheus.metrics.model.registry.PrometheusRegistry)
    val download = new CountingDownload(failing = Set(primary, "https://gone.example/a.jpg", "https://gone.example/b.jpg"))
    val posters  = new ShareCardPosters(tempStore(tempDirectory), download, newJavaShrinker(), series.forCountry("pl"), _root_.tools.SpecStopwatch.Frozen)

    thePoint {
      posters.load(CardId(film1), Seq(primary, url)) shouldBe defined
      posters.load(CardId("fother"), Seq("https://gone.example/a.jpg", "https://gone.example/b.jpg")) shouldBe None
      (series.posterLoadCount("pl", ok = true, attempt = PosterAttempt.First), series.posterLoadCount("pl", ok = false, attempt = PosterAttempt.First)) shouldBe ((1.0, 1.0))
      PosterFailure.all.map(series.posterFetchCount("pl", _)).sum shouldBe 3.0   // the per-URL detail stays
    }
  }

  "A failed poster's log line" should "be rate-limited per poster cache, not across every cache in the process" in {
    val gone = "https://gone.example/a.jpg"
    def failOnce(): Unit = new Rig(download = new CountingDownload(failing = Set(gone))).posters.load(CardId(film1), Seq(gone))
    val events = tools.LogCapture.thisThread(classOf[ShareCardPosters].getName, Some(ch.qos.logback.classic.Level.DEBUG)) {
      failOnce(); failOnce()
    }
    thePoint {
      events.map(_.getLevel.toString) shouldBe Seq("INFO", "INFO")
    }
  }

  // The kit's shrinker was once one object-level instance, so every rig — and every simulated
  // worker in the it/ specs — queued behind ONE decode gate, where production has one per process.
  "Two rigs' shrinkers" should "each shrink behind their own decode gate" in {
    import scala.concurrent.{Await, Future, Promise}
    given scala.concurrent.ExecutionContext = tools.DedicatedThreads
    val (busy, idle) = (new Rig(), new Rig())
    val file    = Files.write(tempFile("poster-", ".jpg"), posterJpeg)
    val holding = Promise[Unit](); val release = Promise[Unit]()
    val holder  = Future(busy.shrinker.gate.withPermit { holding.success(()); Await.ready(release.future, SpecTimeouts.Io) })
    afterwards { release.success(()); Await.ready(holder, SpecTimeouts.Io); Files.delete(file) } {
      Await.ready(holding.future, SpecTimeouts.Io)
      thePoint {
        Await.result(Future(idle.shrinker.coverSlot(file)), SpecTimeouts.Io).map(_.getWidth) shouldBe Right(420)
      }
    }
  }

  "A poster download" should "be abandoned at the byte cap instead of written out" in {
    val body = new Array[Byte](10 * 1024)
    val kept = new HttpPosterDownload(maxBytes = 64 * 1024).copyCapped(new ByteArrayInputStream(body))
    afterwards(kept.foreach(Files.delete)) {
      thePoint {
        new HttpPosterDownload(maxBytes = 4096).copyCapped(new ByteArrayInputStream(body)) shouldBe Left(PosterFailure.TooLarge)
        kept.map(Files.size) shouldBe Right(10L * 1024)
      }
    }
  }

  it should "keep a copy within the cap, and drop an empty, oversized or failed one" in {
    thePoint {
      PosterPipeline.copyKept(scala.util.Success(4096L), maxBytes = 4096) shouldBe Right(())
      PosterPipeline.copyKept(scala.util.Success(4097L), maxBytes = 4096) shouldBe Left(PosterFailure.TooLarge)
      PosterPipeline.copyKept(scala.util.Success(0L), maxBytes = 4096) shouldBe Left(PosterFailure.EmptyBody)
      PosterPipeline.copyKept(scala.util.Failure(new java.io.IOException("reset")), maxBytes = 4096) shouldBe Left(PosterFailure.Network)
    }
  }

  "The shrinker" should "decode with the bounded JDK reader when vips is not installed" in {
    val file = Files.write(tempFile("poster-", ".jpg"), posterJpeg)
    afterwards(Files.delete(file)) {
      thePoint {
        new VipsPosterShrinker(binary = None).coverSlot(file).map(i => (i.getWidth, i.getHeight)) shouldBe Right((420, 630))
      }
    }
  }
}
