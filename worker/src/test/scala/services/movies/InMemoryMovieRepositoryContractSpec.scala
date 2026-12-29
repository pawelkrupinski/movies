package services.movies

import models.FilmId

import models.*
import org.scalatest.LoneElement
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime
import tools.SpecClock.given
import ratchets.testsupport.ThePoint.thePoint

/**
 * The in-memory repository must make the same WRITE DECISIONS as the Mongo one, because a
 * fake that decides differently lets a spec pass against rules production does not follow —
 * which is the most expensive kind of green this repository has.
 *
 * THE CASE THAT CAUGHT IT. `MovieRepository.upsert` re-stitches a film's showtimes out of
 * `screenings` before writing, because a record can arrive stripped for cache residency and
 * `showtimesOf` would otherwise drop showtimes that `replaceFilm` then DELETES. When that
 * re-stitch READ fails, the film looks showtime-less for a reason that has nothing to do with
 * the film, so production patches slots individually rather than issuing the full replace that
 * prunes everything it cannot see. The fake issued the full replace unconditionally: seeded
 * screenings, one upsert of a cache-shaped record, and the film's showtimes were gone.
 *
 * `MovieRepositoryIntegrationSpec` pins the same rule against real Mongo. This is the unit-level
 * twin, and it exists so the two implementations cannot drift apart again — they now share the
 * decision in [[ScreeningsSplit.applyFilm]], and this is what proves the fake calls it.
 */
class InMemoryMovieRepositoryContractSpec extends AnyFlatSpec with Matchers with LoneElement {

  private val when  = LocalDateTime.of(2026, 8, 1, 20, 0)
  private val times = Seq(Showtime(when, None))
  private val title = "Restitch Read Failed"
  private val year  = Some(2026)

  private def screened  = SourceData(title = Some(title), showtimes = times)
  /** The cache-resident shape: the slot is there, its showtimes are not. */
  private def stripped  = SourceData(title = Some(title), showtimes = Nil)

  private def record(slot: SourceData) =
    MovieRecord(tmdbId = Some(TmdbId(7)), data = Map[Source, SourceData](Multikino -> slot))

  private def showtimesIn(store: InMemoryScreeningsRepository): Int =
    store.findAll().values.flatMap(_.values).map(_.size).sum

  "InMemoryMovieRepository.upsert" should "keep a film's screenings when the re-stitch read failed" in {
    val store = new InMemoryScreeningsRepository()
    // Seed through the ordinary path, so the rows land under the id and slot key production uses.
    new InMemoryMovieRepository(screenings = Some(store), normalizer = SingleCountryNormalizer.titleNormalizer).upsert(title, year, record(screened))
    showtimesIn(store) shouldBe 1

    // Now the same film written again by a repository whose screenings READS all fail, from a
    // record that carries the slot without its showtimes. Nothing about the film has changed;
    // the only thing that changed is that we could not read what is already there.
    val blind = new InMemoryMovieRepository(screenings = Some(new UnreadableScreeningsRepository(store)), normalizer = SingleCountryNormalizer.titleNormalizer)
    blind.upsert(title, year, record(stripped))

    // The showtimes must survive. Before the fake shared production's rule it issued
    // `replaceFilm(id, Map.empty)` here and this read 0.
    thePoint {
      showtimesIn(store) shouldBe 1
    }
  }

  it should "still write a film's screenings when the re-stitch read succeeded" in {
    val store = new InMemoryScreeningsRepository()
    val repository = new InMemoryMovieRepository(screenings = Some(store), normalizer = SingleCountryNormalizer.titleNormalizer)
    repository.upsert(title, year, record(screened))

    // The guard must not become "never write": a real change, read cleanly, still lands.
    val later = Seq(Showtime(when.plusHours(3), None))
    repository.upsert(title, year, record(SourceData(title = Some(title), showtimes = later)))

    store.findAll().values.flatMap(_.values).flatten.toSeq shouldBe later
  }

  // CLAUDE.md, "Read once": one write is one unit of work, so every row it lands in `screenings` and `movie_slots` is
  // stamped with the ONE instant the write read at its start. A clock that moves on every read gives a second read a
  // different answer, so a write reading twice stamps its rows apart.
  /** A store whose clock moves on with every read, and the instant each of its side rows was written at. */
  private final class StampedStore {
    private val clock      = new tools.MutableClock(java.time.Instant.parse("2026-09-07T10:00:00Z")).movingEachReadBy(java.time.Duration.ofSeconds(1))
    private val screenings = new InMemoryScreeningsRepository()
    private val slots      = new InMemorySlotsRepository()
    val repository = new InMemoryMovieRepository(screenings = Some(screenings), slots = Some(slots),
      normalizer = SingleCountryNormalizer.titleNormalizer, clock = clock)
    def rowStamps = screenings.rowWrittenAtChecked().required.toSeq ++ slots.rowWrittenAtChecked().required.toSeq
  }

  "InMemoryMovieRepository writes" should "stamp every side row of one whole-record write with one instant" in {
    val store = new StampedStore; import store.*
    repository.upsert(title, year, MovieRecord(tmdbId = Some(TmdbId(7)), data = Map[Source, SourceData](Multikino -> screened, KinoMuranow -> screened)))

    rowStamps.map(_._2).toSet should have size 1
  }

  it should "stamp every side row of one in-place update with one instant" in {
    val store = new StampedStore; import store.*
    val before     = MovieRecord(tmdbId = Some(TmdbId(7)), data = Map[Source, SourceData](Multikino -> screened, KinoMuranow -> screened))
    repository.upsert(title, year, before)
    val written    = rowStamps.toSet

    val moved = SourceData(title = Some(title + " (retitled)"), showtimes = Seq(Showtime(when.plusHours(3), None)))
    repository.updateIfPresent(title, year, before, before.copy(data = before.data.updated(Multikino, moved)))

    val rewritten = rowStamps.filterNot(written)
    rewritten.map((id, _) => SlotKeyed.slotKeyOf(id)).toSet should contain only Multikino.displayName
    rewritten should have size 2   // the slot's row and its screenings row
    rewritten.map((_, at) => at).toSet should have size 1
  }

  // The bounded catch-up for a silent change stream reads "every row written after this
  // instant" — off `movies.updatedAt` in Mongo, and off the same stamp here, kept by the
  // fake on every write so a spec about the catch-up cannot pass against rows it would
  // not find in production.
  "InMemoryMovieRepository.foreachRecordUpdatedSince" should "yield only the rows written after the instant, stitched" in {
    val clock  = new tools.MutableClock(java.time.Instant.parse("2026-09-07T10:00:00Z"))
    val t0     = clock.instant()
    val store  = new InMemoryScreeningsRepository()
    val repository = new InMemoryMovieRepository(screenings = Some(store), clock = clock, normalizer = SingleCountryNormalizer.titleNormalizer)
    repository.upsert("Written First", year, record(screened))
    clock.advanceSeconds(60)
    repository.upsert("Written Second", year, record(screened).copy(tmdbId = Some(TmdbId(8))))

    def updatedSince(since: java.time.Instant): Seq[StoredMovieRecord] = {
      val rows = Seq.newBuilder[StoredMovieRecord]
      repository.foreachRecordUpdatedSince(since)(rows += _) shouldBe tools.ScanOutcome.Complete
      rows.result()
    }
    // By id: a read row's TITLE is re-derived from its cinema slot (the same for both here).
    def idOf(t: String) = FilmId(StoredMovieRecord.keyFor(t, year, repository.normalizer))

    updatedSince(t0).map(_.id)                shouldBe Seq(idOf("Written Second")) // strictly after, like Mongo's $gt
    updatedSince(t0.plusSeconds(60))          shouldBe empty
    updatedSince(t0.minusSeconds(1)).map(_.id) should contain theSameElementsAs Seq(idOf("Written First"), idOf("Written Second"))
    // Stitched like every other read: the showtimes live in `screenings`, and a catch-up that
    // re-projected a showtime-less row would wipe the film's screenings off the site.
    updatedSince(t0).head.record.data.values.flatMap(_.showtimes) shouldBe times

    // An out-of-band write — the store changed, no change event — is exactly what the
    // catch-up exists to find.
    clock.advanceSeconds(60)
    repository.putEmbeddedOutOfBand("Written First", year, record(screened))
    thePoint {
      updatedSince(t0.plusSeconds(60)).map(_.id) shouldBe Seq(idOf("Written First"))
    }
  }

  /** A store holding the screened film, and the changes it has announced since, deletions among them. */
  private def watchedWithOneFilm() = {
    val repository = InMemoryMovieRepository.withSideRows(normalizer = SingleCountryNormalizer.titleNormalizer)
    repository.upsert(title, year, record(screened))
    val deliveries = new java.util.concurrent.atomic.AtomicInteger(0)
    repository.watchChanges(_ => { deliveries.incrementAndGet(); () }, _ => { deliveries.incrementAndGet(); () })
    (repository, deliveries)
  }

  // THE UNCHANGED WRITE. `MongoMovieRepository.upsert` skips a `movies` write whose document
  // equals the stored one (`MoviesUpsert.plan`, 6365b8e95) — a byte-identical `replaceOne`
  // still costs an oplog entry and a change-stream delivery to every consumer. The fake
  // announced every such write as a change, so over the fixture corpus the daily TMDB re-try
  // of unresolved rows — which puts back exactly what each row held — read as 283 writes and
  // 282 re-projections per sweep that production never makes.
  it should "announce nothing when an upsert changes nothing, as Mongo writes nothing" in {
    val (repository, deliveries) = watchedWithOneFilm()

    repository.upsert(title, year, record(screened))
    deliveries.get shouldBe 0

    // …and a real change still announces itself, or the rule would be "never notify".
    repository.upsert(title, year, record(screened).copy(tmdbId = Some(TmdbId(8))))
    thePoint {
      deliveries.get shouldBe 1
    }
  }

  it should "still announce a write that changed only the film's side rows" in {
    val (repository, deliveries) = watchedWithOneFilm()

    // Same `movies` document, one more showtime: production's screenings cursor re-delivers the
    // film, so the fake's single stream must too, or the projector never sees the showtime.
    repository.upsert(title, year, record(screened.copy(showtimes = times :+ Showtime(when.plusHours(2), None))))
    deliveries.get shouldBe 1
  }

  // The same rule for an in-place update: a showtime-only `updateIfPresent` leaves the `movies` row alone, and
  // production's screenings cursor still re-delivers the film (MovieChangeStream's side cursors), so the fake must.
  it should "still announce an in-place update that changed only the film's side rows" in {
    val (repository, deliveries) = watchedWithOneFilm()

    repository.updateIfPresent(title, year, record(screened), record(screened.copy(showtimes = times :+ Showtime(when.plusHours(2), None))))
    deliveries.get shouldBe 1
  }

  // Mongo holds `tmdbId` (and `key`) under UNIQUE indexes, and `upsert` refuses a write that
  // would give a film an identity another document already holds — slots and all. The fake
  // stored the second document happily, so every fold/merge spec ran against a store that
  // could hold two films for one tmdbId, which production cannot: the fold-order bug that
  // abandoned folds forever (26d5690c0) was invisible to every in-memory spec for exactly
  // this reason.
  "a write giving a film a tmdbId another document already holds" should
    "be refused whole, as the unique index refuses it" in {
    val slots      = new InMemorySlotsRepository()
    val repository = new InMemoryMovieRepository(screenings = Some(new InMemoryScreeningsRepository()), slots = Some(slots), normalizer = SingleCountryNormalizer.titleNormalizer)
    repository.upsert("First", year, record(screened)) shouldBe WriteOutcome.Written
    val second = MovieRecord(tmdbId = Some(TmdbId(7)), data = Map[Source, SourceData](Helios -> SourceData(title = Some("Second"))))
    repository.upsert("Second", year, second) shouldBe WriteOutcome.IdentityHeld
    repository.findAll().map(_.id.value) shouldBe Seq(StoredMovieRecord.keyFor("First", year, repository.normalizer))
    val secondId = StoredMovieRecord.keyFor("Second", year, repository.normalizer)
    thePoint {
      withClue("a refused write must not land its slots either: ") { slots.findForFilm(FilmId(secondId)) shouldBe empty }
    }
  }

  it should "still let the film that holds the tmdbId re-write itself" in {
    val repository = new InMemoryMovieRepository(normalizer = SingleCountryNormalizer.titleNormalizer)
    repository.upsert("First", year, record(screened)) shouldBe WriteOutcome.Written
    repository.upsert("First", year, record(screened).copy(imdbId = Some(ImdbId("tt1")))) shouldBe WriteOutcome.Written
  }

  // A read re-derives each row (stitch + `fromStorage`), and `findAll` does it for EVERY film —
  // over the fixture corpus, once per staging fold, that was over half of every end-to-end
  // boot's CPU. So a film nothing touched hands back the row already derived, and a film whose
  // stored row OR side rows moved is derived afresh, even when the side rows were written
  // straight to their own store rather than through this repository.
  "InMemoryMovieRepository.findAll" should "hand back the row it already derived for a film nothing touched" in {
    val repo = InMemoryMovieRepository.withSideRows(normalizer = SingleCountryNormalizer.titleNormalizer)
    repo.upsert(title, year, record(screened))
    val first = repo.findAll().loneElement
    repo.findAll().loneElement should be theSameInstanceAs first
  }

  it should "re-derive a film whose side rows were written behind its back" in {
    val screenings = new InMemoryScreeningsRepository()
    val slots      = new InMemorySlotsRepository()
    val repo = new InMemoryMovieRepository(screenings = Some(screenings), slots = Some(slots),
      normalizer = SingleCountryNormalizer.titleNormalizer)
    repo.upsert(title, year, record(screened))
    val film    = repo.findAll().loneElement
    val slotKey = slots.findForFilm(film.id).keys.loneElement

    val later = Showtime(when.plusHours(2), None)
    screenings.upsertSlot(film.id, slotKey, ListedShowtimes(times :+ later, None), _root_.tools.SpecClock.PinnedInstant)
    repo.findAll().loneElement.record.data(Multikino).showtimes shouldBe times :+ later

    slots.upsertSlot(film.id, slotKey, stripped.copy(runtimeMinutes = Some(99)), _root_.tools.SpecClock.PinnedInstant)
    thePoint {
      repo.findAll().loneElement.record.data(Multikino).runtimeMinutes shouldBe Some(99)
    }
  }
}
