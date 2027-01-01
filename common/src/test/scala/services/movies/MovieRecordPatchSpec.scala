package services.movies

import models.{Kinoteka, KinoMuranow, MovieRecord, SourceData, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A patch is the minimal change from one record to another: nothing when they agree, a set or unset per field, and
 *  per source slot, applying back to the record it was taken from. */
class MovieRecordPatchSpec extends AnyFlatSpec with Matchers {

  private val slot = SourceData(title = Some("Anora"), filmUrl = Some("https://k/anora"))

  "A patch" should "be empty when it names no change, and not once any field or slot moves" in {
    MovieRecordPatch().isEmpty shouldBe true
    MovieRecordPatch(imdbRating = FieldUpdate.SetTo(7.4)).isEmpty shouldBe false
    MovieRecordPatch(data = Map(Kinoteka -> FieldUpdate.SetTo(slot))).isEmpty shouldBe false
  }

  it should "be empty between two records that agree" in {
    val record = MovieRecord(tmdbId = Some(TmdbId(1064213)), data = Map(Kinoteka -> slot))
    MovieRecordPatch.diff(record, record).isEmpty shouldBe true
  }

  it should "set what appeared and unset what went, per source slot, and apply back to the record it was taken from" in {
    val before = MovieRecord(tmdbId = Some(TmdbId(1064213)), imdbRating = Some(7.0), data = Map(Kinoteka -> slot))
    val after  = MovieRecord(tmdbId = Some(TmdbId(1064213)), imdbRating = None, data = Map(KinoMuranow -> slot))

    val patch = MovieRecordPatch.diff(before, after)

    patch.imdbRating shouldBe FieldUpdate.Unset
    patch.tmdbId shouldBe FieldUpdate.NoChange
    patch.data shouldBe Map(Kinoteka -> FieldUpdate.Unset, KinoMuranow -> FieldUpdate.SetTo(slot))
    patch.applyTo(before) shouldBe after
  }
}
