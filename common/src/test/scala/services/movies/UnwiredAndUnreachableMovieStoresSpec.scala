package services.movies

import models.{CacheKey, FilmId, MovieRecord}
import modules.moviestore.{MongoMovies, MovieStoreSources}
import org.mongodb.scala.{MongoClient, MongoDatabase}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.ReadOutcome
import tools.SpecClock.given

/** The movie stores' reads and side-collection rows with no database wired (nothing to read: absent, answered empty, a write
 *  declined) and with one that cannot be reached (every read failed, never answered empty). */
class UnwiredAndUnreachableMovieStoresSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  private val client = MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
  private def stopwatch = new _root_.tools.Stopwatch(() => 0L)

  override protected def afterAll(): Unit = try client.close() finally super.afterAll()

  private def repository(db: Option[MongoDatabase]) =
    MongoMovies.repository(MovieStoreSources(sharedDb = db, clock = _root_.tools.SpecClock.Pinned, stopwatch = stopwatch,
      normalizer = titleNormalizer, screenings = None, slots = None))

  private val ids = Seq(FilmId("a|2020"), FilmId("b|2021"))
  private val cacheKey = CacheKey("Diuna", Some(2021), titleNormalizer)

  "the reads of a store with no database" should "answer every film absent" in {
    val unwired = repository(None)

    unwired.findManyChecked(ids) should have size 2
    all(unwired.findManyChecked(ids)) shouldBe a[ReadOutcome.Absent]
    unwired.findByKeyChecked(cacheKey) shouldBe a[ReadOutcome.Absent]
    unwired.findByIdWithSlotsChecked(ids.head) shouldBe a[ReadOutcome.Absent]
  }

  "the writes of a store with no database" should "be declined, and update nothing" in {
    val unwired = repository(None)

    unwired.upsert(ids.head, cacheKey, MovieRecord()) shouldBe WriteOutcome.Declined("no-store")
    unwired.delete(ids.head) shouldBe WriteOutcome.Declined("no-store")
    unwired.updateIfPresent(ids.head, cacheKey, MovieRecord(), MovieRecord(imdbRating = Some(7.0))) shouldBe false
  }

  "the reads of a store whose database cannot be reached" should "fail every film, never answer it absent" in {
    val unreachable = repository(Some(client.getDatabase("unreachable")))

    all(unreachable.findManyChecked(ids)) shouldBe a[ReadOutcome.Failed]
    unreachable.findByKeyChecked(cacheKey) shouldBe a[ReadOutcome.Failed]
    unreachable.findByIdWithSlotsChecked(ids.head) shouldBe a[ReadOutcome.Failed]
  }

  private def sideRows: Seq[(String, Option[MongoDatabase] => MongoSlotKeyedRows[?])] = Seq(
    "MongoSlotsRepository"      -> (db => new MongoSlotsRepository(db, stopwatch)),
    "MongoScreeningsRepository" -> (db => new MongoScreeningsRepository(db, stopwatch)))

  for ((name, rows) <- sideRows) {
    s"$name with no database" should "decline a delete, and answer its row reads empty" in {
      val unwired = rows(None)

      unwired.deleteSlot(ids.head, "Multikino␟W") shouldBe WriteOutcome.Declined("no-store")
      unwired.deleteFilm(ids.head) shouldBe WriteOutcome.Declined("no-store")
      unwired.filmIdsChecked() shouldBe ReadOutcome.Answered(Set.empty)
      unwired.rowIdsChecked() shouldBe ReadOutcome.Answered(Set.empty)
      unwired.rowWrittenAtChecked() shouldBe ReadOutcome.Answered(Map.empty)
    }

    s"$name whose database cannot be reached" should "fail its row reads, not answer them empty" in {
      val unreachable = rows(Some(client.getDatabase("unreachable")))

      unreachable.filmIdsChecked() shouldBe a[ReadOutcome.Failed]
      unreachable.rowIdsChecked() shouldBe a[ReadOutcome.Failed]
      unreachable.rowWrittenAtChecked() shouldBe a[ReadOutcome.Failed]
    }
  }
}
