package integration

import tools.{ProdFilm, SpecTimeouts}

import services.movies.ListedShowtimes

import models.{CinemaShowing, KinoPionier, MovieRecord, Showtime, Source, SourceData, ListingKey}
import org.mongodb.scala.{MongoClient, SingleObservableFuture}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer
import modules.moviestore.{MongoMovies, MovieStoreSources}
import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
import tools.ProdCoverage

import java.time.{Instant, LocalDateTime, ZoneOffset}
import scala.concurrent.Await
import tools.SpecClock.given

/**
 * That the production baseline counts a film whichever of the TWO homes its cinema
 * slots live in.
 *
 * `movies.sourceData` was split out into the `movie_slots` side collection, and the
 * split is still in progress: 259 of production's 940 rows carried their slots
 * embedded on the day this was written. The baseline read only the side collection,
 * so every one of those films was invisible to it — the guard was comparing the
 * replay's whole corpus against a fraction of production's.
 *
 * The cost was a leg that failed for a reason nobody could act on. Poland's sample
 * leg reported `films run=94 prod=73 — off by 28.8%`, which reads as the pipeline
 * minting 21 films production does not have. It was not: unioning the embedded slots
 * back in brought production's own count to 90 on the same repertoire, which is 4.4%
 * — the same figure the leg had reported while passing the day before. The size of
 * the error depends only on how many of the sampled films happen to be mid-migration,
 * so it moves with every re-record and cannot be read off the number.
 *
 * Matched on the SLOT KEY (`"<cinema>␟<titleKey>"`, `TitleNormalizer.slotKey`) rather
 * than on the slot's stored title, because the key is the one identity both homes
 * share — the embedded map is KEYED by it — and because a stored title is not
 * comparable to the corpus's: production strips a listing's decoration before storing
 * it ("The Room [dubbing]" is stored as "The Room"), so exact-title matching missed
 * those too.
 *
 * Requires MONGODB_URI; skips otherwise.
 */
class ProdCoverageIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private val database = MongoClient(mongoTarget.uri.value).getDatabase(tools.RunScopedDatabaseName.fresh("prod_coverage_spec"))

  private val movies     = MongoMovies.repository(
    MovieStoreSources(
      sharedDb = Some(database),
      clock = java.time.Clock.systemUTC(),
      normalizer = titleNormalizer,
      stopwatch = _root_.tools.Stopwatch.System))
  private val slots      = new MongoSlotsRepository(Some(database), stopwatch = _root_.tools.Stopwatch.System)
  private val screenings = new MongoScreeningsRepository(Some(database), stopwatch = _root_.tools.Stopwatch.System)

  /** Two films, identical in every way that matters except WHERE their cinema slot is
   *  stored: one migrated to `movie_slots`, one still embedded on the row. */
  private val sideKey     = titleNormalizer.slotKey(KinoPionier, "Ktoś całkiem obcy")
  private val embeddedKey = titleNormalizer.slotKey(KinoPionier, "Rambo: Pierwsza krew")
  private val sideListing     = ListingKey.Published(KinoPionier.displayName, "Ktoś całkiem obcy", None, Nil)
  private val embeddedListing = ListingKey.Published(KinoPionier.displayName, "Rambo: Pierwsza krew", None, Nil)

  override def beforeAll(): Unit = {
    val soon = LocalDateTime.ofInstant(Instant.now().plusSeconds(3600), ZoneOffset.UTC)

    // The migrated film: row carries no slots, they live in `movie_slots`.
    movies.upsert("side", Some(2024), MovieRecord(tmdbId = Some(1), data = Map.empty))
    slots.upsertSlot("side|2024", sideKey.displayName, SourceData(title = Some("Ktoś całkiem obcy")), _root_.tools.SpecClock.PinnedInstant)

    // The un-migrated film: slots still embedded, nothing in `movie_slots`.
    movies.upsert("embedded", Some(1982), MovieRecord(
      tmdbId = Some(2),
      data   = Map[Source, SourceData](embeddedKey -> SourceData(title = Some("Rambo: Pierwsza krew")))))

    // Both are SCREENING — the baseline counts only films with a future showtime.
    Seq("side|2024" -> sideKey -> sideListing, "embedded|1982" -> embeddedKey -> embeddedListing).foreach { case ((filmId, key), listing) =>
      screenings.upsertSlot(filmId, key.displayName, ListedShowtimes(Seq(Showtime(dateTime = soon, bookingUrl = None)), Some(listing)), _root_.tools.SpecClock.PinnedInstant)
    }
    // The model's own decision at each listing: it took the first film itself; the second's take a later stage made.
    Await.result(database.getCollection(services.identity.MongoIdentityTraceStore.Collection).insertMany(Seq(
      org.mongodb.scala.Document("_id" -> ListingKey.serialised(sideListing), "film" -> 1),
      org.mongodb.scala.Document("_id" -> ListingKey.serialised(embeddedListing), "film" -> org.mongodb.scala.bson.BsonNull()))).toFuture(),
      SpecTimeouts.Io)
  }

  override def afterAll(): Unit = {
    Await.result(database.drop().toFuture(), SpecTimeouts.Io)
    super.afterAll()
  }

  it should "count a film whose slots are still embedded, not only the migrated ones" in {
    val keys = Set(sideKey.displayName, embeddedKey.displayName)

    val baseline = ProdCoverage.of(database, Instant.now(), onlySlotKeys = Some(keys))

    withClue("a film mid-migration is still one of production's films: ") {
      baseline.films shouldBe 2
    }
    baseline.tmdbId shouldBe 2
  }

  // What a red band names its films from: each screening film with its id, the axes it holds and the slot keys
  // a replayed film joins it on — the same read the counts above are taken from.
  it should "read each screening film with its TMDB id, its covered axes and its screening slot keys" in {
    val films = ProdCoverage.films(database, Instant.now()).map(film => film.id -> (film.tmdbId, film.covered, film.slots)).toMap

    films("side|2024") shouldBe ((Some(1), Set("tmdbId"), Seq(sideKey.displayName)))
    films("embedded|1982") shouldBe ((Some(2), Set("tmdbId"), Seq(embeddedKey.displayName)))
  }

  // Which stage took each film's TMDB id: the model's own decision at its listings, read beside the screenings.
  it should "record whether production's model itself took each film, from its decisions at the film's listings" in {
    val films = ProdCoverage.films(database, Instant.now()).map(film => film.id -> film.modelTook).toMap

    films shouldBe Map("side|2024" -> ProdFilm.ModelTake.NamedByModel, "embedded|1982" -> ProdFilm.ModelTake.TakenPastModel)
  }
}
