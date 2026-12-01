package services.movies

import models.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The cache's write decisions, as values over rows: no cache, no repository. */
class CacheWritesSpec extends AnyFlatSpec with Matchers {

  private val one        = FilmId("one")
  private val other      = FilmId("other")
  private val Muza: Source = KinoMuza
  private def row(rating: Option[Double] = None, title: String = "Slot Film", slot: Option[String] = None): MovieRecord =
    MovieRecord(imdbRating = rating, data = Map(Muza -> SourceData(title = Some(title), synopsis = slot)))

  "heldByAnother" should "name a holder that is another film, and none for the film itself or no holder" in {
    CacheWrites.heldByAnother(Some(other), one) shouldBe Some(other)
    CacheWrites.heldByAnother(Some(one), one) shouldBe None
    CacheWrites.heldByAnother(None, one) shouldBe None
  }

  "restoresCache" should "take the cache back after a failed or held write only" in {
    CacheWrites.restoresCache(WriteOutcome.Written) shouldBe false
    CacheWrites.restoresCache(WriteOutcome.Declined("x")) shouldBe false
    CacheWrites.restoresCache(WriteOutcome.IdentityHeld) shouldBe true
    CacheWrites.restoresCache(WriteOutcome.Failed("movies", "upsert", new RuntimeException("down"))) shouldBe true
  }

  "patchable" should "need the storage split and an unchanged TMDB id" in {
    val same = row(); val moved = same.copy(tmdbId = Some(9))
    CacheWrites.patchable(hasScreenings = true, hasSlots = true, same, same) shouldBe true
    CacheWrites.patchable(hasScreenings = false, hasSlots = true, same, same) shouldBe false
    CacheWrites.patchable(hasScreenings = true, hasSlots = false, same, same) shouldBe false
    CacheWrites.patchable(hasScreenings = true, hasSlots = true, same, moved) shouldBe false
  }

  "guarded" should "skip a write that changes nothing and narrow one that moves a slot" in {
    val prior = row(slot = Some("a"))
    CacheWrites.guarded(prior, prior) shouldBe None
    val changed = prior.copy(data = Map(Muza -> SourceData(title = Some("Slot Film"), synopsis = Some("b"))))
    CacheWrites.guarded(prior, changed).map(d => d.after.data(Muza).synopsis) shouldBe Some(Some("b"))
  }

  "slotwise" should "need cinema slots only and a row with no zero rating" in {
    CacheWrites.slotwise(Seq(Muza), Some(row(rating = Some(7.0)))) shouldBe true
    CacheWrites.slotwise(Seq(Muza), Some(row(rating = Some(0.0)))) shouldBe false
    CacheWrites.slotwise(Seq(Muza), None) shouldBe true
  }

  "slotsWritten" should "keep only the slots whose showtimes digest moved, once each" in {
    val current = row(slot = Some("a"))
    val same    = CacheWrites.slotsWritten(current, Seq(Muza, Muza))((_, held) => held.get)
    same shouldBe Map.empty
    val changed = CacheWrites.slotsWritten(current, Seq(Muza, Muza))((_, held) => held.get.copy(showtimes = Seq(DepthGuardTime.showtimes(1).last)))
    changed.keySet shouldBe Set(Muza)
  }

  "slotDiff" should "pair the prior slots with the written ones, over the same top-level fields" in {
    val prior   = row(rating = Some(7.0), slot = Some("a"))
    val written = Map(Muza -> SourceData(title = Some("Slot Film"), synopsis = Some("b")))
    val diff    = CacheWrites.slotDiff(prior, written)
    diff.before shouldBe prior
    diff.after shouldBe prior.copy(data = written)
  }

  "update" should "make nothing of a row handed back untouched, and strip a zero rating from one that is not" in {
    val shape   = new ResidentRecords(() => true, new StringPool)
    val current = row()
    CacheWrites.update(current, current, shape) shouldBe None
    CacheWrites.update(current, current.copy(imdbRating = Some(0.0)), shape).map(_._2.imdbRating) shouldBe Some(None)
  }
}
