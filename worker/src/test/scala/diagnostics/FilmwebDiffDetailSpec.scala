package diagnostics

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime

/** The text report's per-cinema DETAIL: each film both sides list (`=` identical, `~` with each side's extra slots),
 *  then the films only ours list, then the films only Filmweb lists — and how the weekly run paces Filmweb. */
class FilmwebDiffDetailSpec extends AnyFlatSpec with Matchers {

  private def at(day: Int, hour: Int, minute: Int = 0) = LocalDateTime.of(2026, 11, day, hour, minute)

  "perFilmDetail" should "list matched films first, each side's extra slots under a differing one, then one-sided films" in {
    val ours = Map(
      "lalka"   -> Seq(at(20, 18), at(20, 21, 5)),
      "same"    -> Seq(at(21, 12)),
      "ours"    -> Seq(at(20, 10), at(21, 10)),
      "doubled" -> Seq(at(22, 9), at(22, 9)))
    val fw = Map(
      "lalka"   -> Seq(at(20, 18), at(20, 20, 30)),
      "same"    -> Seq(at(21, 12)),
      "fw"      -> Seq(at(23, 16)),
      "doubled" -> Seq(at(22, 9)))
    FilmwebDiff.perFilmDetail(ours, fw) shouldBe
      """  ~ doubled  ours=2 fw=1
        |      ours-only: 11-22 09:00
        |  ~ lalka  ours=2 fw=2
        |      ours-only: 11-20 21:05
        |      fw-only:   11-20 20:30
        |  = same  (1 slots, identical)
        |  - [ours only] ours  (2 slots)
        |  + [fw only]   fw  (1 slots)""".stripMargin
  }

  it should "say when neither side has a screening in the window" in {
    FilmwebDiff.perFilmDetail(Map.empty, Map.empty) shouldBe "  (no screenings in window on either side)"
  }

  "filmwebInterval" should "space Filmweb's requests 1.5 s apart, and 8 s once 3 cinemas' fetches in a row failed" in {
    FilmwebDiff.filmwebInterval(2).toMillis shouldBe 1500L
    FilmwebDiff.filmwebInterval(3).toMillis shouldBe 8000L
  }

  "Filmweb's pace" should "wait nothing before the first request, then pace only Filmweb's host, slower after failures" in {
    val clock = new tools.MutableClock(java.time.Instant.EPOCH)
    val waits = scala.collection.mutable.Buffer.empty[Long]
    val pace  = new FilmwebDiff.FilmwebPace
    val paced = tools.PacedHttpFetch.perProcess(new clients.tools.ConstantHttpFetch("{}"), pace.intervalFor, clock,
      tools.HostWait.parked(ms => { waits += ms; clock.advanceMillis(ms) }))
    val api   = "https://www.filmweb.pl/api/v1/cinema/1/seances"
    paced.get(api); paced.get("https://bok.waw.pl/repertuar"); paced.get(api)
    waits.toSeq shouldBe Seq(1500L)                     // the first at once, the other host unpaced
    (1 to 3).foreach(_ => pace.fetched(scala.util.Failure(new RuntimeException("down"))))
    paced.get(api); paced.get(api)
    waits.toSeq shouldBe Seq(1500L, 1500L, 8000L)       // the slot after the third failure is 8 s off
    pace.fetched(scala.util.Success(()))
    paced.get(api); paced.get(api)
    waits.toSeq shouldBe Seq(1500L, 1500L, 8000L, 8000L, 1500L)
  }

  "csvReport" should "write one row a compared cinema: its city, quoted name, the five counts and the verdict" in {
    val diff = FilmwebDiff.CinemaDiff(models.KinoMuza, None, services.cinemas.pl.FilmwebCinemaIdResolver.Unmatched, oursCount = 12, fwCount = 10, shared = 9, oursOnly = 3, fwOnly = 1,
      verdict = FilmwebDiff.BOTH_DIFFER, detail = "", oursByFilm = Map.empty, fwByFilm = Map.empty)
    val csv = FilmwebDiff.csvReport(java.time.LocalDate.of(2026, 11, 20), Seq(diff, diff.copy(verdict = FilmwebDiff.SAME)))
    csv.shouldBe(
      """date,city,cinema,ours,fw,shared,ours_only,fw_only,verdict
        |2026-11-20,poznan,Kino Muza,12,10,9,3,1,BOTH_DIFFER
        |2026-11-20,poznan,Kino Muza,12,10,9,3,1,SAME
        |""".stripMargin)
  }
}
