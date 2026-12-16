package services.contracts

import integration.MongoMovieStores
import models.*
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.*
import tools.IsolatedMongoDatabase
import tools.SpecClock.given

import java.time.{Instant, LocalDateTime}

/**
 * `updateIfPresent` under production's storage split, held to ONE behaviour on `MongoMovieRepository` and the
 * `InMemoryMovieRepository` every unit spec runs: a slot change lands in `movie_slots`, a showtime change in `screenings`,
 * and the `movies` row is written only for a field the split does not move. The fake used to restate the plan that
 * decides this (`UpdatePlan.between`); this is what pins that the two still agree.
 */
class MovieRepositoryUpdateContractSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private lazy val isolatedDatabase = IsolatedMongoDatabase.open(mongoTarget, "movie-update-contract")
  override protected def afterAll(): Unit = try isolatedDatabase.drop() finally super.afterAll()

  /** A repository over its own side stores, and the clock it stamps with. */
  private final case class Subject(name: String, repository: MovieRepository, slots: SlotsRepository,
                                   screenings: ScreeningsRepository, clock: tools.MutableClock)

  private val start = Instant.parse("2026-09-07T12:00:00Z")

  private val subjects: Seq[() => Subject] = Seq(
    () => {
      val clock = new tools.MutableClock(start)
      val (scr, slots) = (new InMemoryScreeningsRepository(), new InMemorySlotsRepository())
      Subject("InMemoryMovieRepository", new InMemoryMovieRepository(screenings = Some(scr), slots = Some(slots),
        normalizer = SingleCountryNormalizer.titleNormalizer, clock = clock), slots, scr, clock)
    },
    () => {
      val clock = new tools.MutableClock(start)
      Seq(MovieRepository.Collection, SlotsRepository.Collection, ScreeningsRepository.Collection).foreach(isolatedDatabase.freshCollection)
      val stores = MongoMovieStores.sideStores(isolatedDatabase.database, clock)
      Subject("MongoMovieRepository", stores.repository, stores.slots, stores.screenings, clock)
    })

  private val title = "Update Contract"
  private val year  = Some(2026)
  private val cacheKey = CacheKey(title, year, SingleCountryNormalizer.titleNormalizer)
  private val when  = LocalDateTime.of(2026, 9, 8, 20, 0)

  private def slot(synopsis: String, showtimes: Seq[Showtime]) =
    SourceData(title = Some(title), synopsis = Some(synopsis), showtimes = showtimes)
  private def record(imdbRating: Double, slot: SourceData) =
    MovieRecord(tmdbId = Some(TmdbId(77)), imdbRating = Some(imdbRating), data = Map[Source, SourceData](Multikino -> slot))

  private val seeded = record(7.0, slot("old", Seq(Showtime(when, None))))

  /** The subject holding `seeded`, its clock moved past the seed so a later write is told from it. */
  private def seededSubject(make: () => Subject): (Subject, FilmId) = {
    val subject = make()
    val film = FilmId.legacy(cacheKey)
    subject.repository.upsert(film, cacheKey, seeded).shouldBe(WriteOutcome.Written)
    subject.clock.advanceSeconds(60)
    (subject, film)
  }

  private def movesRowsWrittenSince(subject: Subject, at: Instant): Int = {
    var rows = 0
    val _ = subject.repository.foreachRecordUpdatedSince(at)(_ => rows += 1)
    rows
  }

  private implicit class Loner[A](xs: Seq[A]) { def loneElement: A = { xs should have size 1; xs.head } }

  subjects.foreach { make =>
    val name = make().name

    "updateIfPresent under split writes" should s"[$name] write a slot-only change to movie_slots and no movies patch" in {
      val (s, film) = seededSubject(make)
      val after     = record(7.0, slot("new", Seq(Showtime(when, None))))
      s.repository.updateIfPresent(film, cacheKey, seeded, after) shouldBe true
      s.slots.findForFilm(film).get(Multikino.displayName).flatMap(_.synopsis) shouldBe Some("new")
      s.screenings.findForFilm(film).get(Multikino.displayName) shouldBe Some(Seq(Showtime(when, None)))
      movesRowsWrittenSince(s, start.plusSeconds(30)) shouldBe 0
      s.repository.findAll().loneElement.record shouldBe after
    }

    it should s"[$name] write a showtime-only change to screenings, leaving the slots and movies alone" in {
      val (s, film) = seededSubject(make)
      val later     = Seq(Showtime(when.plusHours(2), None))
      val after     = record(7.0, slot("old", later))
      s.repository.updateIfPresent(film, cacheKey, seeded, after) shouldBe true
      s.screenings.findForFilm(film).get(Multikino.displayName) shouldBe Some(later)
      s.slots.findForFilm(film).get(Multikino.displayName).flatMap(_.synopsis) shouldBe Some("old")
      movesRowsWrittenSince(s, start.plusSeconds(30)) shouldBe 0
    }

    it should s"[$name] patch movies for a field the split does not move, leaving the side rows alone" in {
      val (s, film) = seededSubject(make)
      val after     = record(8.5, slot("old", Seq(Showtime(when, None))))
      s.repository.updateIfPresent(film, cacheKey, seeded, after) shouldBe true
      movesRowsWrittenSince(s, start.plusSeconds(30)) shouldBe 1
      s.repository.findAll().loneElement.record.imdbRating shouldBe Some(8.5)
      s.slots.findForFilm(film).get(Multikino.displayName).flatMap(_.synopsis) shouldBe Some("old")
    }

    it should s"[$name] delete a slot the update drops" in {
      val (s, film) = seededSubject(make)
      val after     = seeded.copy(data = Map.empty)
      s.repository.updateIfPresent(film, cacheKey, seeded, after) shouldBe true
      s.slots.findForFilm(film) shouldBe empty
    }

    it should s"[$name] write nothing for an update that changes nothing" in {
      val (s, film) = seededSubject(make)
      s.repository.updateIfPresent(film, cacheKey, seeded, seeded) shouldBe true
      movesRowsWrittenSince(s, start.plusSeconds(30)) shouldBe 0
    }

    it should s"[$name] report an absent film as not present, writing no side rows" in {
      val (s, _) = seededSubject(make)
      val other  = FilmId("absent|2026")
      s.repository.updateIfPresent(other, cacheKey, seeded, record(7.0, slot("new", Nil))) shouldBe false
      s.slots.findForFilm(other) shouldBe empty
    }
  }
}
