package services.movies

import modules.moviestore.MongoMovies
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer

/** A store with no database has no cursor: every way of watching answers None, and nothing is ever held or delivered -- its
 *  consumers fall back on their periodic backstop. */
class DisabledMovieChangeFeedSpec extends AnyFlatSpec with Matchers {

  private val feed = MongoMovies.watched(
    modules.moviestore.MovieStoreSources(sharedDb = None, clock = _root_.tools.SpecClock.Pinned, stopwatch = new _root_.tools.Stopwatch(() => 0L),
      normalizer = titleNormalizer, screenings = None, slots = None))

  "a feed over a disabled store" should "open no cursor for any way of watching" in {
    feed.watchChanges(_ => (), _ => ()) shouldBe None
    feed.watchChangesFenced((_, _) => (), _ => ()) shouldBe None
    feed.watchChangesWithVenues(_ => (), _ => (), _ => VenueVerdict.Declined("none")) shouldBe None
    feed.watchChangesFencedWithVenues((_, _) => (), _ => (), (_, _) => VenueVerdict.Declined("none")) shouldBe None
    feed.attachChangesWithVenues(_ => (), _ => (), _ => VenueVerdict.Declined("none")) shouldBe None
    feed.openChanges()
    feed.isWatchingChangeStream shouldBe false
  }

  it should "hold and backlog nothing, and answer the unwatched liveness" in {
    feed.heldChanges shouldBe 0
    feed.changeApplyBacklog shouldBe 0
    feed.releaseHeldChanges()
    feed.changeStreamLiveness should be theSameInstanceAs feed.changeStreamLiveness
    feed.close()
  }
}
