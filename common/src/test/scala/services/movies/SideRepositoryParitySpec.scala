package services.movies

import models.FilmId

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * `screenings` and `movie_slots` are the same shape of side collection — one row per
 * `(filmId, slotKey)`, addressed through the shared [[SlotKeyed]]. Their `*Checked` reads
 * therefore have to mean the same thing, because callers branch on that boolean and a
 * caller cannot ask which repository it happens to be holding.
 *
 * They diverged on the one state neither is a read of: no collection wired at all.
 * `MongoScreeningsRepository` reported it as a FAILED read, `MongoSlotsRepository` as a
 * complete one — and "failed" is wrong, because nothing was attempted. It matters as soon
 * as a caller defers on failure: against a Mongo-less stack the screenings half would defer
 * forever while the slots half proceeded, on identical inputs.
 */
class SideRepositoryParitySpec extends AnyFlatSpec with Matchers {

  private val screenings = new MongoScreeningsRepository(None, stopwatch = new _root_.tools.Stopwatch(() => 0L))
  private val slots      = new MongoSlotsRepository(None, stopwatch = new _root_.tools.Stopwatch(() => 0L))

  "an unwired side repository" should "report a per-film read as COMPLETE, not failed" in {
    withClue("screenings: ")(screenings.findForFilmChecked(FilmId("film|2026")) shouldBe tools.ReadOutcome.Answered(Map.empty))
    withClue("slots: ")(slots.findForFilmChecked(FilmId("film|2026"))           shouldBe tools.ReadOutcome.Answered(Map.empty))
  }

  it should "agree with its sibling on both halves of the answer" in {
    screenings.findForFilmChecked(FilmId("film|2026")) shouldBe slots.findForFilmChecked(FilmId("film|2026"))
  }

  it should "report a multi-film read as COMPLETE too" in {
    withClue("screenings: ")(screenings.findForFilmsChecked(Set(FilmId("a|"), FilmId("b|"))) shouldBe tools.ReadOutcome.Answered(Map.empty))
    withClue("slots: ")(slots.findForFilmsChecked(Set(FilmId("a|"), FilmId("b|")))           shouldBe tools.ReadOutcome.Answered(Map.empty))
  }
}
