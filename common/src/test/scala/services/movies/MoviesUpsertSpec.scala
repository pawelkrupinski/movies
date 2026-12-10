package services.movies

import models.{MovieRecord, Multikino, Showtime, Source, SourceData, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{Instant, LocalDateTime}
import scala.util.{Failure, Success, Try}

/**
 * The `movies` write decision `MongoMovieRepository.upsert` makes, pinned case by case.
 *
 * The one that matters most is the last: a read that FAILED must write. `stored` folding a
 * failure into "absent" is exactly how a failed read once became "the row is empty, merge
 * onto nothing" and wiped the ratings the refreshers own — here the failure has to reach
 * the decision as a failure, and the decision has to answer "write".
 */
class MoviesUpsertSpec extends AnyFlatSpec with Matchers {

  private val id      = "zaplatani|2010"
  private val now     = Instant.parse("2026-09-06T10:00:00Z")
  private val earlier = now.minusSeconds(3600)
  private val showing = Showtime(LocalDateTime.of(2026, 9, 7, 18, 0), Some("https://book/18"))
  private val record  = MovieRecord(
    tmdbId = Some(TmdbId(38757)), imdbRating = Some(7.7),
    data   = Map[Source, SourceData](Multikino -> SourceData(title = Some("Zaplatani"), showtimes = Seq(showing))))

  private val keepSlots: Map[Source, SourceData] => Map[Source, SourceData] = identity

  private def plan(stored: Try[Option[StoredMovieDto]], slotsWrite: Option[WriteOutcome] = None) =
    MoviesUpsert.plan(id, id, record.copy(data = MoviesUpsert.embeddedSlots(record.data, slotsWrite, keepSlots)), stored, now)

  "the movies write" should "go ahead when no document is stored" in {
    plan(Success(None)).unchanged shouldBe false
  }

  it should "be skipped when the stored document already equals it, the timestamp aside" in {
    // Stamped an hour ago — that must not count as a difference, or the guard never fires.
    val stored = StoredMovieDto.fromDomain(id, id, record, earlier)
    plan(Success(Some(stored))).unchanged shouldBe true
  }

  it should "go ahead when the stored document differs" in {
    val stored = StoredMovieDto.fromDomain(id, id, record.copy(imdbRating = Some(7.4)), earlier)
    plan(Success(Some(stored))).unchanged shouldBe false
  }

  it should "go ahead when the stored document could not be READ — a failed read is not a match" in {
    plan(Failure(new RuntimeException("connection timed out"))).unchanged shouldBe false
  }

  "the document it writes" should "carry no slots once they have landed in movie_slots" in {
    plan(Success(None), slotsWrite = Some(WriteOutcome.Written)).document shouldBe
      StoredMovieDto.fromDomain(id, id, record.copy(data = Map.empty), now)
  }

  it should "carry the slots in the repository's storage shape when they have not landed" in {
    val stripped: Map[Source, SourceData] => Map[Source, SourceData] = ScreeningsSplit.stripShowtimes
    MoviesUpsert.plan(id, id, record.copy(data = MoviesUpsert.embeddedSlots(record.data, None, stripped)), Success(None), now).document shouldBe
      StoredMovieDto.fromDomain(id, id, record.copy(data = stripped(record.data)), now)
    plan(Success(None)).document shouldBe StoredMovieDto.fromDomain(id, id, record, now)
  }

  "the pre-check's gate" should "fail the upsert whole on an unreadable check, refuse a held identity, and clear the rest" in {
    val broken = new RuntimeException("unreadable")
    UpsertGate.of(Failure(broken)) shouldBe UpsertGate.Unknown(broken)
    UpsertGate.of(Success(true)) shouldBe UpsertGate.Held
    UpsertGate.of(Success(false)) shouldBe UpsertGate.Clear
  }

  "the replace's landing" should "land on success, hold on a duplicate key, and pass any other failure on" in {
    val duplicate = new RuntimeException("E11000")
    val other     = new RuntimeException("timeout")
    val isDuplicate = (e: Throwable) => e eq duplicate
    UpsertLanding.of(Success(()), isDuplicate) shouldBe Success(UpsertLanding.Landed)
    UpsertLanding.of(Failure(duplicate), isDuplicate) shouldBe Success(UpsertLanding.Held("E11000"))
    UpsertLanding.of(Failure(other), isDuplicate) shouldBe Failure(other)
  }
}
