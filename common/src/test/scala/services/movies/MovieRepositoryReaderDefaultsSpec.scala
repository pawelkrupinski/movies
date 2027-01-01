package services.movies

import models.{CacheKey, FilmId, MovieRecord, StoredMovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.{ReadOutcome, ScanOutcome}
import tools.SpecClock.given

/** What a reader that can only list its films answers for every other read: found by scanning that list, and every scan the
 *  same full one (a store with no timestamp or side collections has nothing narrower to read). */
class MovieRepositoryReaderDefaultsSpec extends AnyFlatSpec with Matchers {

  private val dune  = StoredMovieRecord("Diuna", Some(2021), MovieRecord(), id = FilmId("diuna|2021"))
  private val alien = StoredMovieRecord("Obcy", Some(1979), MovieRecord(), id = FilmId("obcy|1979"))

  private val reader: MovieRepositoryReader = new MovieRepositoryReader {
    def enabled: Boolean                                                         = true
    def normalizer: services.titles.TitleNormalizer                                       = titleNormalizer
    def findAll()(using services.evidence.LatestTitleYear): Seq[StoredMovieRecord] = Seq(dune, alien)
  }

  private def scanned(scan: (StoredMovieRecord => Unit) => ScanOutcome): (Seq[String], ScanOutcome) = {
    val seen    = Seq.newBuilder[String]
    val outcome = scan(r => seen += r.title)
    (seen.result(), outcome)
  }

  "a reader that only lists its films" should "have neither side collection" in {
    reader.hasScreenings shouldBe false
    reader.hasSlots shouldBe false
  }

  it should "find a film by id, by key, and by id with slots, in its list, and answer absent for one not in it" in {
    reader.findById(dune.id) shouldBe Some(dune)
    reader.findByIdWithSlotsChecked(alien.id) shouldBe ReadOutcome.Answered(alien)
    reader.findByKeyChecked(alien.cacheKey(titleNormalizer)) shouldBe ReadOutcome.Answered(alien)
    reader.findByIdChecked(FilmId("missing")) shouldBe a[ReadOutcome.Absent]
    reader.findByKeyChecked(CacheKey("Missing", None, titleNormalizer)) shouldBe a[ReadOutcome.Absent]
    val many = reader.findManyChecked(Seq(dune.id, FilmId("missing")))
    many.head shouldBe ReadOutcome.Answered(dune)
    many(1) shouldBe a[ReadOutcome.Absent]
  }

  it should "list every film the same way, whole or a page at a time" in {
    reader.findAllChecked() shouldBe ReadOutcome.Answered(Seq(dune, alien))
    val pages = Seq.newBuilder[Seq[StoredMovieRecord]]
    reader.foreachPage(pages += _) shouldBe ScanOutcome.complete
    pages.result() shouldBe Seq(Seq(dune, alien))
  }

  it should "read every film for each kind of scan, whatever it is narrowed by" in {
    val everyTitle = Seq("Diuna", "Obcy")
    scanned(reader.foreachRecord(_)) shouldBe (everyTitle, ScanOutcome.complete)
    scanned(reader.foreachRecordWithoutShowtimes(_)) shouldBe (everyTitle, ScanOutcome.complete)
    scanned(reader.foreachRecordWithSlots(_)) shouldBe (everyTitle, ScanOutcome.complete)
    scanned(reader.foreachRecordUpdatedSince(java.time.Instant.EPOCH)(_)) shouldBe (everyTitle, ScanOutcome.complete)
  }
}
