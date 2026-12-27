package services.movies

import models.FilmId

import models.{CinemaShowing, Country, KinoEtiuda, KinoMuza, Multikino, SourceData, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** `upsertSlots` is `upsertSlot` of each of a film's slots, in one read and one write rather than one of each per slot:
 *  a venue page lands on every slot of the row that names it, and a widely shown film's per-slot round trips held the
 *  detail drain (JFR, 2026-10-07). Batched must not mean different, so the same writes go through both, each on a
 *  database of its own, and the rows, what the roster refuses and which rows were rewritten come out alike. */
class SlotsBatchWriteIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  private val film    = "odyseja|2026"
  private val etiuda  = CinemaShowing(KinoEtiuda, "odyseja").displayName
  private val muza    = CinemaShowing(KinoMuza, "odyseja").displayName
  private val kino    = CinemaShowing(Multikino, "odyseja").displayName
  private val foreign = CinemaShowing(UkRoster("CineworldFeltham"), "odyseja").displayName

  "upsertSlots" should "leave a film's slots exactly where upsertSlot of each does, rewriting only the rows that moved" in
    tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "slots-batch") { batchDb =>
      tools.IntegrationCorpusDatabase.withDatabase(mongoTarget, "slots-single") { singleDb =>
        val roster = VenueRoster.of(Country.Poland)
        val batch  = new MongoSlotsRepository(Some(batchDb), roster = roster, stopwatch = _root_.tools.Stopwatch.System)
        val single = new MongoSlotsRepository(Some(singleDb), roster = roster, stopwatch = _root_.tools.Stopwatch.System)
        try {
          val start = Map(etiuda -> SourceData(title = Some("Odyseja")), muza -> SourceData(title = Some("Odyseja")))
          Seq(batch, single).foreach(_.replaceFilm(FilmId(film), start, _root_.tools.SpecClock.PinnedInstant))
          val stampsBefore = batch.rowWrittenAtChecked().required

          val writes = Map(
            etiuda  -> SourceData(title = Some("Odyseja")),                              // unchanged: not rewritten
            muza    -> SourceData(title = Some("Odyseja"), synopsis = Some("from the page")),
            kino    -> SourceData(title = Some("Odyseja"), runtimeMinutes = Some(180)), // a new row
            foreign -> SourceData(title = Some("The Odyssey")))                          // outside the roster
          batch.upsertSlots(FilmId(film), writes, _root_.tools.SpecClock.PinnedInstant) shouldBe WriteOutcome.Written
          writes.foreach { case (key, slot) => single.upsertSlot(FilmId(film), key, slot, _root_.tools.SpecClock.PinnedInstant) }

          batch.findForFilmChecked(FilmId(film)) shouldBe single.findForFilmChecked(FilmId(film))
          batch.findForFilmChecked(FilmId(film)).required.keySet shouldBe Set(etiuda, muza, kino)
          val stampsAfter = batch.rowWrittenAtChecked().required
          val etiudaRow   = SlotKeyed.idOf(FilmId(film), etiuda)
          stampsAfter(etiudaRow) shouldBe stampsBefore(etiudaRow)
          batch.upsertSlots(FilmId(film), Map.empty, _root_.tools.SpecClock.PinnedInstant) shouldBe WriteOutcome.Written
        } finally { batch.close(); single.close() }
      }
    }
}
