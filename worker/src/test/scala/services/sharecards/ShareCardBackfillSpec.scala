package services.sharecards

import models.CardId

import _root_.tools.DedicatedThreads
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.TaskFinished
import models.TaskType
import ShareCardTestKit.*
import ratchets.testsupport.ThePoint.thePoint
import tools.SpecCleanup.afterwards

class ShareCardBackfillSpec extends AnyFlatSpec with Matchers {

  private def seed(rig: Rig, count: Int): Seq[models.ResolvedMovie] =
    (1 to count).map { i =>
      val movie = film(id = f"fback$i%03d")
      rig.readModel.upsertMovie(movie); rig.readModel.upsertScreening(screening(movie._id))
      movie
    }

  private def newSeries() = new ShareCardMetrics.Series(Seq("pl"), new io.prometheus.metrics.model.registry.PrometheusRegistry)

  private def backfillOn(rig: Rig, series: ShareCardMetrics.Series = newSeries(), maxBacklog: Int = 30,
                         writer: java.util.concurrent.Executor = ShareCardTestKit.OnCaller): ShareCardBackfill =
    new ShareCardBackfill(rig.service, rig.readModel, rig.queue, series.forCountry("pl"), rig.clock, writer,
      maxBacklog = settings.ShareCardBackfillMaxBacklog(maxBacklog))

  /** A `PruneShareCards` pass finished, as the task framework announces it. */
  private def prunePass(backfill: ShareCardBackfill, mode: String = PruneShareCardsWork.Budget): Unit =
    ShareCardBackfill.onTaskFinished(backfill)(TaskFinished(TaskType.PruneShareCards, s"share-card-$mode", Map(PruneShareCardsWork.ModeKey -> mode)))

  /** Render every waiting card, announcing each finished render as the task framework does.
   *  Returns the films rendered. */
  private def renderWaiting(rig: Rig, backfill: ShareCardBackfill): Seq[String] =
    drain(rig.queue).map { task =>
      new RenderShareCardWork(rig.service).handle(task)
      ShareCardBackfill.onTaskFinished(backfill)(TaskFinished(task.taskType, task.dedupKey, task.payload))
      task.payload("filmId")
    }

  private def waiting(rig: Rig): Int = rig.queue.waitingCount(TaskType.RenderShareCard)

  "The backfill" should "sweep at the first prune pass after boot, and let a missing card in as each render finishes, never past the backlog cap" in {
    val rig = new Rig
    val films = seed(rig, 12)
    rig.readModel.upsertMovie(film(id = "foffscreen"))                     // no screenings: no card
    val series   = newSeries()
    val backfill = backfillOn(rig, series, maxBacklog = 5)
    prunePass(backfill)
    waiting(rig) shouldBe 5
    prunePass(backfill)                                                    // no second sweep; the cap holds
    waiting(rig) shouldBe 5
    val queued = drain(rig.queue)
    queued.map(_.payload("reasons")).distinct shouldBe Seq(ShareCardReason.NewFilm)
    queued.foreach(task => rig.queue.enqueue(task.taskType, task.dedupKey, task.payload, submittedAt = rig.clock.instant()))

    val rendered = Iterator.continually(renderWaiting(rig, backfill)).takeWhile(_.nonEmpty).toSeq
    thePoint {
      rendered.map(_.size) shouldBe Seq(5, 5, 2)                             // each finished render made room for the next
      rendered.flatten should contain theSameElementsAs films.map(_._id)
      series.coverageFor("pl") shouldBe 1.0
    }
  }

  // The writer's catch-all is the only way an unexpected failure of a backfill step is ever seen (it runs on the single writer thread,
  // where a throw would vanish with the task): an ERROR, which infra's WorkerErrorLogRate counts, so someone looks at the backfill.
  it should "say at ERROR which step threw unexpectedly on the writer, with the exception's message" in {
    val rig = new Rig(readModel = new services.readmodel.InMemoryReadModelRepository {
      override def findAllScreeningRefsChecked() = throw new IllegalStateException("read model exploded")
    })
    val backfill = backfillOn(rig)
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[ShareCardBackfill].getName)(prunePass(backfill))
    lines shouldBe Seq("share cards backfill: a prune pass failed: read model exploded")
  }

  it should "never hold the projection while its writer counts the render queue" in {
    val entered = new java.util.concurrent.CountDownLatch(1)
    val opened  = new java.util.concurrent.CountDownLatch(1)
    val bound   = _root_.tools.SpecTimeouts.Io.toMillis
    val rig = new Rig {
      override val queue = new services.tasks.InMemoryTaskQueue {
        override def waitingCount(taskType: TaskType): Int = {      // the Mongo count of a top-up, hung
          entered.countDown(); opened.await(bound, java.util.concurrent.TimeUnit.MILLISECONDS)
          super.waitingCount(taskType)
        }
      }
    }
    seed(rig, 2)
    val writer   = java.util.concurrent.Executors.newSingleThreadExecutor()
    val backfill = backfillOn(rig, writer = writer)
    afterwards { opened.countDown(); writer.shutdown() } {
      val pruning = DedicatedThreads.unstarted("prune-pass", () => prunePass(backfill))
      pruning.start()
      entered.await(bound, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
      thePoint {
        _root_.tools.Answered.at("the projection telling the backfill of a film while a top-up counts the queue") {
          backfill.onProjected(film(id = "fprojected"))
        }
      }
    }
  }

  it should "not end its sweep on an unread web_movies — the next prune pass sweeps again" in {
    val readModel = new services.readmodel.UnreadableReadModelRepository
    readModel.failingReads.set(false)
    val rig = new Rig(readModel = readModel)
    seed(rig, 3)
    readModel.failingReads.set(true)
    readModel.screeningsReadable.set(true)               // only web_movies is unreadable
    val backfill = backfillOn(rig)
    prunePass(backfill)
    waiting(rig) shouldBe 0

    readModel.healReads()
    thePoint {
      prunePass(backfill)
      waiting(rig) shouldBe 3                           // swept at the next pass, not a day later
    }
  }

  /** Two films on screen, their cards rendered, and a backfill reporting to the series. */
  private def twoCardsRendered(): (Rig, ShareCardMetrics.Series, ShareCardBackfill) = {
    val rig = new Rig
    seed(rig, 2).foreach(m => rig.service.render(rig.service.inputs(m), Seq(ShareCardReason.NewFilm)))
    val series   = newSeries()
    val backfill = backfillOn(rig, series)
    (rig, series, backfill)
  }

  it should "sweep again after the daily prune, not after every budget pass" in {
    val (rig, series, backfill) = twoCardsRendered()
    prunePass(backfill)
    series.coverageFor("pl") shouldBe 1.0

    // On screen, but no projection told the backfill: only a sweep finds it.
    val unseen = film(id = "funseen")
    rig.readModel.upsertMovie(unseen); rig.readModel.upsertScreening(screening(unseen._id))
    thePoint {
      prunePass(backfill)
      waiting(rig) shouldBe 0
      prunePass(backfill, PruneShareCardsWork.Daily)
      drain(rig.queue).map(_.payload("filmId")) shouldBe Seq(unseen._id.value)
      series.coverageFor("pl") shouldBe 2.0 / 3
    }
  }

  it should "count a newly projected film as missing its card until that card's render finishes" in {
    val (rig, series, backfill) = twoCardsRendered()
    val ledger   = new BackfilledShareCardLedger(rig.service, backfill)
    prunePass(backfill)

    val arrived = film(id = "farrived")
    ledger.onProjected(arrived)                          // the projection asks for its render
    series.coverageFor("pl") shouldBe 2.0 / 3
    renderWaiting(rig, backfill) shouldBe Seq(arrived._id.value)
    series.coverageFor("pl") shouldBe 1.0
  }

  // The backfill's ledger is the service's for everything but the events that keep the backfill's film list current:
  // the projection asks it whether a card is ready, for a first card, and tells it when a pending one landed.
  it should "answer the projection's card questions as the service does" in {
    val rig      = new Rig
    val ledger   = new BackfilledShareCardLedger(rig.service, backfillOn(rig))
    val movie    = film(id = "fledger")
    ledger.current(movie) shouldBe None
    ledger.readyToPublish(movie) shouldBe false

    val until = rig.clock.instant().plusSeconds(600)
    ledger.requestFirstCard(movie, until)
    drain(rig.queue).map(task => task.taskType -> task.payload("filmId")) should contain allOf (
      TaskType.RenderShareCard -> movie._id.value, TaskType.ReleaseShareCardHold -> movie._id.value)

    rig.service.render(rig.service.inputs(movie), Seq(ShareCardReason.NewFilm))
    ledger.current(movie) shouldBe rig.service.current(movie)
    ledger.onPendingCardLanded(movie._id)
    thePoint {
      ledger.current(movie) should not be empty
      ledger.readyToPublish(movie) shouldBe true
      rig.rescrapeStore.waiting.map(_.target) should not be empty
    }
  }

  it should "leave a film whose card was re-rendered since the sweep to the projection, and count it covered" in {
    val rig = new Rig
    val films    = seed(rig, 3)
    val series   = newSeries()
    val backfill = backfillOn(rig, series, maxBacklog = 1)
    val ledger   = new BackfilledShareCardLedger(rig.service, backfill)
    prunePass(backfill)                                                   // the sweep: all three missing
    drain(rig.queue).map(_.payload("filmId")) shouldBe Seq(films(0)._id.value)
    // The second film's rating moved after the sweep, and the projection asked for its card for the
    // new inputs. The sweep's inputs for it are stale: rendering them would overwrite that card
    // with an older picture, under a URL whose version names the newer one.
    val moved = films(1).copy(ratings = films(1).ratings.copy(imdb = Some(8.4)))
    ledger.onProjected(moved)
    thePoint {
      renderWaiting(rig, backfill) shouldBe Seq(moved._id.value)
      drain(rig.queue).map(_.payload("filmId")) shouldBe Seq(films(2)._id.value)
      series.coverageFor("pl") shouldBe 1.0 / 3
    }
  }

  // The sweep's film list is a day old by its end. A film that left the screens meanwhile has its
  // card deleted at once (the projection's retirement), so it read as a film on screen without a
  // card: every country's gauge sagged overnight by exactly the films whose run ended since the sweep.
  it should "stop counting a film the moment it leaves the screens" in {
    val rig = new Rig
    val films = seed(rig, 4)
    films.take(3).foreach(m => rig.service.render(rig.service.inputs(m), Seq(ShareCardReason.NewFilm)))
    val series   = newSeries()
    val backfill = backfillOn(rig, series, maxBacklog = 0)
    val ledger   = new BackfilledShareCardLedger(rig.service, backfill)
    prunePass(backfill)
    series.coverageFor("pl") shouldBe 3.0 / 4

    ledger.onRetired(films(0)._id)                                        // left the read model
    series.coverageFor("pl") shouldBe 2.0 / 3
    ledger.onUnscreened(films(1))                        // its last screening went
    thePoint {
      series.coverageFor("pl") shouldBe 1.0 / 2
    }
  }

  // Nothing tracked used to publish nothing, so the gauge froze at whatever the last film left it at —
  // a country whose last film without a card left the screens read 0% covered until the next film came.
  // Nor may it read as full coverage: a wiped or failed web_screenings read tracks nothing too, and 1.0
  // would silence ShareCardCoverageLow and ShareCardCoverageAbsent alike. The sample is withdrawn, so
  // Absent fires if nothing comes back.
  it should "withdraw its coverage once no film on screen expects a card, not freeze at the last ratio" in {
    val rig      = new Rig
    val only     = seed(rig, 1).head                                      // on screen, card missing
    val series   = newSeries()
    val backfill = backfillOn(rig, series, maxBacklog = 0)
    prunePass(backfill)
    series.coverageSample("pl") shouldBe Some(0.0)

    backfill.onRetired(only._id)
    thePoint {
      series.coverageSample("pl") shouldBe None
    }
  }

  it should "withdraw its coverage when its sweep finds no film on screen" in {
    val rig      = new Rig
    val series   = newSeries()
    series.forCountry("pl").coverage(0.25)                                // what a previous sweep left
    prunePass(backfillOn(rig, series))
    series.coverageSample("pl") shouldBe None
  }

  it should "not bring back a film that left the screens while its sweep was reading" in {
    var duringRead: () => Unit = () => ()
    val readModel = new services.readmodel.InMemoryReadModelRepository {
      override def findAllMoviesChecked(): tools.ReadOutcome[Seq[models.ResolvedMovie]] = { duringRead(); super.findAllMoviesChecked() }
    }
    val rig      = new Rig(readModel = readModel)
    val films    = seed(rig, 2)
    val backfill = backfillOn(rig)
    duringRead = () => backfill.onRetired(films(0)._id)                   // retired after the read began
    prunePass(backfill)
    drain(rig.queue).map(_.payload("filmId")) shouldBe Seq(films(1)._id.value)
  }

  "A finished render" should "re-project its film, or end a first card's hold when no card could be made" in {
    val rig = new Rig
    val refreshed, released = collection.mutable.Buffer.empty[CardId]
    val followUp = new ShareCardFollowUp(rig.store, rig.service.superseded, refreshed += _, released += _)
    val made   = rig.service.inputs(film())
    val failed = rig.service.inputs(film(id = "fnoposter", poster = "https://gone.example/p.jpg"))
    rig.service.render(made, Seq(ShareCardReason.NewFilm))
    followUp.onTaskFinished(TaskFinished(TaskType.RenderShareCard, "k", made.toPayload))
    followUp.onTaskFinished(TaskFinished(TaskType.RenderShareCard, "k", failed.toPayload + (ShareCardService.FirstKey -> "true")))
    refreshed.toSeq shouldBe Seq(made.filmId)
    released.toSeq shouldBe Seq(CardId("fnoposter"))
  }
}
