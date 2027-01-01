package diagnostics

import java.nio.file.Files
import java.time.{LocalDate, LocalDateTime}

import scala.util.{Failure, Success}

import models.{CinemaMovie, KinoMikro, KinoNaBoku, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.cinemas.pl.FilmwebCinemaId
import services.cinemas.pl.FilmwebCinemaIdResolver.{Fuzzy, Override, OverrideSuppressed, Resolution, Unmatched}

/** What FilmwebDiff reports per cinema: the verdict of one comparison, the RESOLUTION, SUMMARY and CSV texts, the JSON
 *  row, and a report file written or not. Pure over values; the one file test writes a temp file. */
class FilmwebDiffReportSpec extends AnyFlatSpec with Matchers {
  private val titles    = services.titles.TitleNormalizer.forCountry(models.Country.Poland)
  private val now       = LocalDateTime.of(2026, 11, 20, 12, 0)
  private val windowEnd = Some(now.toLocalDate.plusDays(3))

  private def at(day: Int, hour: Int) = LocalDateTime.of(2026, 11, day, hour, 0)

  private def listing(title: String, times: LocalDateTime*): Seq[CinemaMovie] =
    Seq(CinemaMovie(Movie(title), KinoMikro, None, None, None, Nil, Nil, times.map(Showtime(_, None))))

  private val resolution = Resolution(KinoMikro, Some(FilmwebCinemaId(42)), Override)

  private def diff(ours: Seq[CinemaMovie], fw: Seq[CinemaMovie]) =
    FilmwebDiff.diffFor(resolution, Success(ours), Success(fw), now, windowEnd, titles)

  "diffFor" should "say SAME when both sides list the same slots, counting them" in {
    val d = diff(listing("Lalka", at(21, 18)), listing("Lalka", at(21, 18)))
    (d.verdict, d.oursCount, d.fwCount, d.shared, d.oursOnly, d.fwOnly) shouldBe (FilmwebDiff.SAME, 1, 1, 1, 0, 0)
  }

  it should "say OURS_EXTRA, FW_EXTRA or BOTH_DIFFER by which side has slots the other lacks" in {
    diff(listing("Lalka", at(21, 18), at(21, 20)), listing("Lalka", at(21, 18))).verdict shouldBe FilmwebDiff.OURS_EXTRA
    diff(listing("Lalka", at(21, 18)), listing("Lalka", at(21, 18), at(21, 20))).verdict shouldBe FilmwebDiff.FW_EXTRA
    diff(listing("Lalka", at(21, 18)), listing("Lalka", at(21, 20))).verdict shouldBe FilmwebDiff.BOTH_DIFFER
  }

  it should "ignore a slot past the window on either side" in {
    diff(listing("Lalka", at(21, 18), at(30, 18)), listing("Lalka", at(21, 18))).verdict shouldBe FilmwebDiff.SAME
  }

  it should "name the side whose fetch failed, ours first, with no counts" in {
    val down = Failure(new RuntimeException("boom"))
    val ours = FilmwebDiff.diffFor(resolution, down, down, now, windowEnd, titles)
    val fw   = FilmwebDiff.diffFor(resolution, Success(Nil), down, now, windowEnd, titles)
    (ours.verdict, ours.detail, ours.oursCount) shouldBe (FilmwebDiff.OUR_FETCH_FAILED, "  OUR fetch failed: boom", 0)
    (fw.verdict, fw.detail) shouldBe (FilmwebDiff.FW_FETCH_FAILED, "  Filmweb fetch failed: boom")
  }

  it should "name the exception's class when it carries no message" in {
    val d = FilmwebDiff.diffFor(resolution, Failure(new IllegalStateException()), Success(Nil), now, windowEnd, titles)
    d.detail shouldBe "  OUR fetch failed: IllegalStateException"
  }

  "cinemaResult" should "carry the city, resolution way, verdict and per-film slots the JSON renders" in {
    val d = diff(listing("Lalka", at(21, 18)), listing("Lalka", at(21, 20)))
    val r = FilmwebDiff.cinemaResult(d)
    (r.cinema, r.filmwebId, r.resolvedVia, r.verdict) shouldBe ("Kino Mikro", Some(FilmwebCinemaId(42)), "override", "BOTH_DIFFER")
    (r.oursByFilm, r.fwByFilm) shouldBe (Map("lalka" -> Seq(at(21, 18))), Map("lalka" -> Seq(at(21, 20))))
    FilmwebDiff.cinemaResult(d.copy(source = Fuzzy("Mikro", 0.9))).resolvedVia shouldBe "fuzzy"
    FilmwebDiff.cinemaResult(d.copy(source = Unmatched)).resolvedVia shouldBe "none"
  }

  "resolutionReport" should "list each resolved cinema with how, then why the others have no Filmweb id" in {
    val report = FilmwebDiff.resolutionReport(Seq(
      resolution,
      Resolution(KinoNaBoku, Some(FilmwebCinemaId(7)), Fuzzy("Kino na Boku", 0.875)),
      Resolution(models.KinoMuza, None, OverrideSuppressed),
      Resolution(models.KinoMuzaLubin, None, Unmatched)))
    thePoint {
      report.linesIterator.map(_.trim).toSeq shouldBe Seq(
        "Kino Mikro    ->    42  override",
        "Kino na Boku  ->     7  fuzzy  (0.88 ← “Kino na Boku”)",
        "",
        "NO_FILMWEB_ID (2) — no Filmweb listing / data, excluded from diff:",
        "- Kino Muza  (override: no usable Filmweb data)",
        "- Muza  (no fuzzy match in its town's listing)")
    }
  }

  "summaryTable and csvReport" should "give one row per compared cinema" in {
    val d = diff(listing("Lalka", at(21, 18)), listing("Lalka", at(21, 20)))
    FilmwebDiff.summaryTable(Seq(d)).linesIterator.map(_.trim.replaceAll(" +", " ")).toSeq shouldBe Seq(
      "cinema ours# fw# shared ours-only fw-only verdict",
      "Kino Mikro 1 1 0 1 1 BOTH_DIFFER")
    FilmwebDiff.csvReport(LocalDate.of(2026, 11, 20), Seq(d)).linesIterator.toSeq shouldBe Seq(
      "date,city,cinema,ours,fw,shared,ours_only,fw_only,verdict",
      "2026-11-20,krakow,Kino Mikro,1,1,0,1,1,BOTH_DIFFER")
    FilmwebDiff.summaryTable(Nil) should include("cinema")
  }

  "writeReport" should "say where it wrote a file, or why it could not" in {
    val said = scala.collection.mutable.Buffer.empty[String]
    val file = Files.createTempFile("filmweb-diff", ".txt")
    try {
      FilmwebDiff.writeReport(said += _, file.toString, "body", "written")
      Files.readString(file) shouldBe "body"
      FilmwebDiff.writeReport(said += _, "/no/such/dir/x.txt", "body", "written", "\n")
    } finally Files.delete(file)
    said.toSeq.head shouldBe "written"
    said.toSeq(1) should startWith("\nCould not write /no/such/dir/x.txt: ")
  }
}
