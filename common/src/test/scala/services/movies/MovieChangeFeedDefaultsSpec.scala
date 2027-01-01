package services.movies

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ChangeStreamLiveness

/** A store that only says how live its changes are watches nothing: every way of watching answers None, and each variant hands the
 *  same watch down to the plain one, so a store overriding only that one serves them all. */
class MovieChangeFeedDefaultsSpec extends AnyFlatSpec with Matchers {

  private val plain = new MovieChangeFeed {
    def changeStreamLiveness: ChangeStreamLiveness = ChangeStreamLiveness.unwatched(_root_.tools.SpecClock.Pinned)
  }

  "a feed that watches nothing" should "answer None for every way of watching, and hold nothing" in {
    plain.watchUpserts(_ => ()) shouldBe None
    plain.watchChangesFenced((_, _) => (), _ => ()) shouldBe None
    plain.watchChangesWithVenues(_ => (), _ => (), _ => VenueVerdict.Declined("none")) shouldBe None
    plain.watchChangesFencedWithVenues((_, _) => (), _ => (), (_, _) => VenueVerdict.Declined("none")) shouldBe None
    plain.attachChangesWithVenues(_ => (), _ => (), _ => VenueVerdict.Declined("none")) shouldBe None
    plain.openChanges()
    plain.heldChanges shouldBe 0
    plain.releaseHeldChanges()
    plain.writeFence should be theSameInstanceAs plain.writeFence
  }

  "a feed overriding only the plain watch" should "serve every other way of watching through it, a fenced upsert unfenced" in {
    val fenced = Seq.newBuilder[Long]
    val watching = new MovieChangeFeed {
      def changeStreamLiveness: ChangeStreamLiveness = ChangeStreamLiveness.unwatched(_root_.tools.SpecClock.Pinned)
      override def watchChanges(onUpsert: models.StoredMovieRecord => Unit, onDelete: models.FilmId => Unit): Option[AutoCloseable] = {
        onUpsert(models.StoredMovieRecord("t", None, models.MovieRecord(), id = models.FilmId("t")))
        Some(() => ())
      }
    }

    watching.watchUpserts(_ => ()) should not be empty
    watching.watchChangesFenced((_, mark) => fenced += mark, _ => ()) should not be empty
    watching.watchChangesWithVenues(_ => (), _ => (), _ => VenueVerdict.Declined("none")) should not be empty
    watching.watchChangesFencedWithVenues((_, mark) => fenced += mark, _ => (), (_, _) => VenueVerdict.Declined("none")) should not be empty
    watching.attachChangesWithVenues(_ => (), _ => (), _ => VenueVerdict.Declined("none")) should not be empty
    fenced.result() shouldBe Seq(FilmWriteFence.Unfenced, FilmWriteFence.Unfenced)
  }
}
