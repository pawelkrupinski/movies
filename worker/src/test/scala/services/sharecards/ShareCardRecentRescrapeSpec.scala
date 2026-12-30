package services.sharecards

import models.CardId

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ShareCardTestKit.*

import java.time.Instant
import ratchets.testsupport.ThePoint.thePoint

/** A film in its first week is the one people are sharing, so when its card's picture changes (a
 *  new poster, title or details) Facebook is asked to fetch its pages again — through the fleet's re-scrape
 *  queue, as is the repair of a film published before its card existed. Never onto the task
 *  queue: a re-scrape there held a task-worker slot while it waited on Facebook, and a burst of
 *  them queued ahead of the card renders. */
class ShareCardRecentRescrapeSpec extends AnyFlatSpec with Matchers {

  /** The films waiting in the fleet's queue, and when each is due. */
  private def rescrapes(rig: Rig): Seq[(CardId, Instant)] =
    rig.rescrapeStore.waiting.collect { case RescrapeEntry(_, RescrapeTarget.FilmPages(_, filmId), notBefore, _) => filmId -> notBefore }

  /** A rig whose clock reads `now`, over a store where `film` was first published at `published`. */
  private def rigWith(now: Instant, published: Option[Instant]): (Rig, models.ResolvedMovie) = {
    val movie = film()
    // The first card: the gate's (recording the publication) when there was one, else the backfill's.
    val first = new Rig(clock = clockAt(published.getOrElse(now)))
    first.service.render(first.service.inputs(movie), Seq(ShareCardReason.NewFilm), if published.isDefined then RenderMode.FirstCard else RenderMode.Ordinary)
    val rig = new Rig(store = first.store, clock = clockAt(now))
    (rig, movie)
  }

  private def rerate(rig: Rig, movie: models.ResolvedMovie): Unit =
    rig.service.render(rig.service.inputs(movie.copy(ratings = movie.ratings.copy(imdb = Some(8.4)))), Seq(ShareCardReason.Ratings))

  private def retitle(rig: Rig, movie: models.ResolvedMovie): Unit =
    rig.service.render(rig.service.inputs(movie.copy(title = "Diuna 2")), Seq(ShareCardReason.Title))

  "A film in its first week" should "have Facebook re-scrape its pages when its card changes" in {
    val (rig, movie) = rigWith(now = T0, published = Some(T0.minusSeconds(3 * 86400)))
    retitle(rig, movie)
    rescrapes(rig).map(_._1) shouldBe Seq(movie._id)
  }

  // Facebook allows the app 45-105 re-scrapes before an hour's refusal (2026-10-11/12), and a new
  // film's Filmweb or IMDb rating moves a decimal every few hours: ratings-only re-draws were 573 of
  // the ~690 changed cards on 2026-10-10, and their re-scrapes kept the fleet's queue at the quota
  // until Germany's 2,900 new films grew it past 2,500 pages.
  it should "not have them re-scraped for its rating badges alone" in {
    val (rig, movie) = rigWith(now = T0, published = Some(T0.minusSeconds(3 * 86400)))
    rerate(rig, movie)
    rig.service.onDisk(movie._id) should not be empty
    rescrapes(rig) shouldBe empty
  }

  it should "be asked only after the new card can be on web_movies" in {
    val (rig, movie) = rigWith(now = T0, published = Some(T0.minusSeconds(86400)))
    retitle(rig, movie)
    rescrapes(rig) shouldBe Seq(movie._id -> T0.plusMillis(ShareCardService.RescrapeDelay.toMillis))
  }

  it should "leave nothing on the task queue: the card renders never wait behind re-scrapes" in {
    val (rig, movie) = rigWith(now = T0, published = Some(T0.minusSeconds(86400)))
    retitle(rig, movie)
    drain(rig.queue) shouldBe empty
  }

  "The landing of a pending film's card" should "queue each film once in the fleet's queue" in {
    val rig = new Rig
    rig.service.onPendingCardLanded(CardId("fa")); rig.service.onPendingCardLanded(CardId("fb")); rig.service.onPendingCardLanded(CardId("fa"))
    rescrapes(rig).map(_._1) shouldBe Seq(CardId("fa"), CardId("fb"))
    drain(rig.queue) shouldBe empty
  }

  // A card whose stamped version is no 16-hex digest (one a former writer stamped) cannot be compared by its picture:
  // it counts as moved, so a new card over it is re-scraped.
  "A film in its first week whose card on disk has an unreadable version" should "have Facebook re-scrape its pages when its card changes" in {
    val (rig, movie) = rigWith(now = T0, published = Some(T0.minusSeconds(86400)))
    val card = rig.store.cardPath(movie._id)
    rig.store.writeAtomically(card, java.nio.file.Files.readAllBytes(card), "legacy-version", published = rig.store.published(card))
    rig.service.onDisk(movie._id) shouldBe Some("legacy-version")
    retitle(rig, movie)
    rescrapes(rig).map(_._1) shouldBe Seq(movie._id)
  }

  "A film past its first week" should "not be re-scraped" in {
    val (rig, movie) = rigWith(now = T0, published = Some(T0.minusSeconds(8 * 86400)))
    retitle(rig, movie)
    rescrapes(rig) shouldBe empty
  }

  "A film published before first-publish times were kept" should "not be re-scraped" in {
    val (rig, movie) = rigWith(now = T0, published = None)
    retitle(rig, movie)
    rescrapes(rig) shouldBe empty
  }

  "A film's first card" should "not be a change: nothing was cached before it" in {
    val rig = new Rig
    rig.service.render(rig.service.inputs(film()), Seq(ShareCardReason.NewFilm), RenderMode.FirstCard)
    rescrapes(rig) shouldBe empty
    rig.store.published(rig.store.cardPath(film()._id)) shouldBe Some(T0)
    // …and every later card of the film carries the date forward.
    rig.service.render(rig.service.inputs(film().copy(title = "Diuna 2")), Seq(ShareCardReason.Title))
    thePoint {
      rig.store.published(rig.store.cardPath(film()._id)) shouldBe Some(T0)
    }
  }
}
