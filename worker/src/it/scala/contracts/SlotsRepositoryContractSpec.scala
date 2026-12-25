package services.contracts

import models.FilmId

import models.{Showtime, SourceData}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{InMemorySlotsRepository, SlotKeyed, SlotsRepository, WriteOutcome}
import services.movies.InMemoryMovieRepository
import tools.contracts.Implementations
import tools.IsolatedMongoDatabase

import java.time.LocalDateTime

/**
 * ONE behaviour suite for [[SlotsRepository]], run against every implementation found on the
 * class path — `MongoSlotsRepository` and the `InMemorySlotsRepository` every unit spec and
 * the fixture harness run. Both claim to "just store"; this is what holds them to it: the
 * same writes, read back the same way, including what a slot does NOT keep.
 */
class SlotsRepositoryContractSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private lazy val isolatedDatabase = IsolatedMongoDatabase.open(mongoTarget, "slots-contract")

  private lazy val database = isolatedDatabase.database
  override protected def afterAll(): Unit = try isolatedDatabase.drop() finally super.afterAll()

  private def fresh(cls: Class[? <: SlotsRepository], clock: java.time.Clock): SlotsRepository = {
    isolatedDatabase.freshCollection(SlotsRepository.Collection)
    Implementations.construct(cls, _.getTypeName match {
      case "scala.Option<org.mongodb.scala.MongoDatabase>" => Some(Some(database))
      case "java.time.Clock"                               => Some(clock)
      case "tools.Stopwatch"                               => Some(_root_.tools.Stopwatch.System)
      // A decorator (the fixpoint harness's write counter) is held to the contract over the in-memory store.
      case "services.movies.SlotsRepository"              => Some(new InMemorySlotsRepository())
      case _                                               => None
    }).fold(missing => fail(missing), identity)
  }

  private def slot(title: String): SourceData =
    SourceData(title = Some(title), rawTitle = Some(title), synopsis = Some(s"$title, the synopsis"), releaseYear = Some(2026),
      cast = Seq("A", "B"), showtimes = Seq(Showtime(LocalDateTime.of(2026, 10, 1, 19, 15), Some("https://book"), Some("1"), List("2D"))))

  private val implementations =
    Implementations.of(classOf[SlotsRepository], classOf[SlotsRepository], classOf[InMemoryMovieRepository])

  "the SlotsRepository implementations" should "include the in-memory store and the Mongo repository" in {
    implementations.map(_.getSimpleName) should contain allOf ("InMemorySlotsRepository", "MongoSlotsRepository")
  }

  implementations.foreach { cls =>
    val name = cls.getSimpleName

    it should s"[$name] set a film's slots to exactly what replaceFilm names, leaving other films alone" in {
      val slots = fresh(cls, _root_.tools.SpecClock.Pinned)
      slots.replaceFilm(FilmId("film|2026"), Map("Helios" -> slot("Film"), "Multikino" -> slot("Film")), _root_.tools.SpecClock.PinnedInstant) shouldBe WriteOutcome.Written
      slots.replaceFilm(FilmId("other|2026"), Map("Helios" -> slot("Other")), _root_.tools.SpecClock.PinnedInstant) shouldBe WriteOutcome.Written
      slots.replaceFilm(FilmId("film|2026"), Map("Multikino" -> slot("Film (2D)")), _root_.tools.SpecClock.PinnedInstant) shouldBe WriteOutcome.Written
      slots.findForFilm(FilmId("film|2026"))  shouldBe Map("Multikino" -> slot("Film (2D)"))
      slots.findForFilm(FilmId("other|2026")) shouldBe Map("Helios" -> slot("Other"))
      slots.replaceFilm(FilmId("film|2026"), Map.empty, _root_.tools.SpecClock.PinnedInstant) shouldBe WriteOutcome.Written
      slots.findForFilm(FilmId("film|2026")) shouldBe empty
    }

    it should s"[$name] upsert, delete one, and delete a whole film's slots" in {
      val slots = fresh(cls, _root_.tools.SpecClock.Pinned)
      slots.upsertSlot(FilmId("film|2026"), "Helios", slot("Film"), _root_.tools.SpecClock.PinnedInstant)
      slots.upsertSlot(FilmId("film|2026"), "Multikino", slot("Film"), _root_.tools.SpecClock.PinnedInstant)
      slots.upsertSlot(FilmId("film|2026"), "Helios", slot("Film, again"), _root_.tools.SpecClock.PinnedInstant)
      slots.upsertSlot(FilmId("other|2026"), "Helios", slot("Other"), _root_.tools.SpecClock.PinnedInstant)
      slots.findForFilm(FilmId("film|2026")) shouldBe Map("Helios" -> slot("Film, again"), "Multikino" -> slot("Film"))
      slots.deleteSlot(FilmId("film|2026"), "Multikino")
      slots.findForFilm(FilmId("film|2026")).keySet shouldBe Set("Helios")
      slots.deleteFilm(FilmId("film|2026"))
      slots.findForFilm(FilmId("film|2026")) shouldBe empty
      slots.findAll() shouldBe Map(FilmId("other|2026") -> Map("Helios" -> slot("Other")))
    }

    it should s"[$name] read several films at once, completely, and only those asked for" in {
      val slots = fresh(cls, _root_.tools.SpecClock.Pinned)
      Seq("a|2026", "b|2026", "c|2026").foreach(id => slots.upsertSlot(FilmId(id), "Helios", slot(id), _root_.tools.SpecClock.PinnedInstant))
      slots.findForFilmsChecked(Set(FilmId("a|2026"), FilmId("c|2026"), FilmId("absent|2026"))) shouldBe
        tools.ReadOutcome.Answered(Map("a|2026" -> Map("Helios" -> slot("a|2026")), "c|2026" -> Map("Helios" -> slot("c|2026"))))
    }

    it should s"[$name] stamp each row a write changes with its own clock's instant, on every write path" in {
      val clock = new _root_.tools.MutableClock(_root_.tools.SpecClock.Pinned.instant())
      val slots = fresh(cls, clock)
      val start = clock.instant()
      slots.replaceFilm(FilmId("a|2026"), Map("Helios" -> slot("A")), clock.instant())
      clock.advanceSeconds(60)
      slots.upsertSlot(FilmId("b|2026"), "Helios", slot("B"), clock.instant())
      clock.advanceSeconds(60)
      slots.upsertSlots(FilmId("c|2026"), Map("Helios" -> slot("C")), clock.instant())
      slots.rowWrittenAtChecked() shouldBe tools.ReadOutcome.Answered(Map(
        SlotKeyed.idOf(FilmId("a|2026"), "Helios") -> start,
        SlotKeyed.idOf(FilmId("b|2026"), "Helios") -> start.plusSeconds(60),
        SlotKeyed.idOf(FilmId("c|2026"), "Helios") -> start.plusSeconds(120)))
    }

    it should s"[$name] never keep a slot's cache-only fields" in {
      val slots  = fresh(cls, _root_.tools.SpecClock.Pinned)
      val cached = slot("Film").copy(showtimesDigest = Some(42), showtimeStartMinutes = Some(IArray(1, 2)))
      slots.upsertSlot(FilmId("film|2026"), "Helios", cached, _root_.tools.SpecClock.PinnedInstant)
      slots.replaceFilm(FilmId("other|2026"), Map("Helios" -> cached), _root_.tools.SpecClock.PinnedInstant)
      Seq("film|2026", "other|2026").foreach { id =>
        val back = slots.findForFilm(FilmId(id))("Helios")
        withClue(s"$id: ")((back.showtimesDigest, back.showtimeStartMinutes) shouldBe (None, None))
      }
    }
  }
}
