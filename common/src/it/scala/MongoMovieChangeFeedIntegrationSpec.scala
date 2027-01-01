package services.movies

import java.time.Instant
import java.util.concurrent.{CountDownLatch, TimeUnit}

import _root_.integration.MongoMovieStores
import models.{MovieRecord, Multikino, Source, SourceData, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{Eventually, SpecTimeouts}
import tools.SpecClock.given

/** Each way of watching the `movies` change stream -- plain, fenced, with venues, attached then opened -- hears a film written
 *  through the real server, and a held burst can be released. */
class MongoMovieChangeFeedIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private val clock = new tools.MutableClock(Instant.parse("2026-09-07T12:00:00Z"))
  private val title = "__change-feed__"

  private def film(rating: Double): MovieRecord =
    MovieRecord(tmdbId = Some(TmdbId(9100)), imdbRating = Some(rating),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some(title), releaseYear = Some(2026))))

  /** `watch` over a fresh split store hears an upsert of the film, written afresh each pass until the cursor is open. */
  private def hears(purpose: String)(watch: (MongoMovieChangeFeed, () => Unit) => Option[AutoCloseable]): Unit =
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, purpose) { db =>
      val stores = MongoMovieStores.split(db, clock)
      val heard  = new CountDownLatch(1)
      val handle = watch(stores.split, () => heard.countDown())
      try {
        handle should not be empty
        stores.split.openChanges()
        Eventually.awaitStreamLive(s"an upsert to $purpose", heard.await(SpecTimeouts.Pace.toMillis, TimeUnit.MILLISECONDS)) { pass =>
          stores.split.upsert(title, Some(2026), film(pass.toDouble / 10))
          ()
        }
      } finally { handle.foreach(_.close()); stores.split.close() }
    }

  "watchChanges" should "hear an upsert" in hears("feed-plain") { (feed, heard) =>
    feed.watchChanges(_ => heard(), _ => ())
  }

  "watchChangesFenced" should "hear an upsert, with the mark its re-read was taken under" in hears("feed-fenced") { (feed, heard) =>
    feed.watchChangesFenced((_, _) => heard(), _ => ())
  }

  "watchChangesWithVenues" should "hear an upsert" in hears("feed-venues") { (feed, heard) =>
    feed.watchChangesWithVenues(_ => heard(), _ => (), _ => VenueVerdict.Declined("not under test"))
  }

  "watchChangesFencedWithVenues" should "hear an upsert" in hears("feed-fenced-venues") { (feed, heard) =>
    feed.watchChangesFencedWithVenues((_, _) => heard(), _ => (), (_, _) => VenueVerdict.Declined("not under test"))
  }

  "attachChangesWithVenues" should "hear an upsert once the cursor is opened, not before" in hears("feed-attached") { (feed, heard) =>
    feed.attachChangesWithVenues(_ => heard(), _ => (), _ => VenueVerdict.Declined("not under test"))
  }

  "the feed" should "watch while a listener is registered, and release what its debounce holds" in
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "feed-state") { db =>
      val stores = MongoMovieStores.split(db, clock)
      try {
        stores.split.isWatchingChangeStream shouldBe false
        val handle = stores.split.watchChanges(_ => (), _ => ())
        stores.split.isWatchingChangeStream shouldBe true
        stores.split.heldChanges shouldBe 0
        stores.split.releaseHeldChanges()
        stores.split.changeApplyBacklog shouldBe 0
        handle.foreach(_.close())
      } finally stores.split.close()
    }
}
