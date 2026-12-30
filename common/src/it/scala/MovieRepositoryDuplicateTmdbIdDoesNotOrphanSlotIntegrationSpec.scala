package integration

import models.{FilmId, StoredMovieRecord, TmdbId}

import services.movies.SingleCountryNormalizer.titleNormalizer

import models.{MovieRecord, SourceData, Tmdb}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import modules.moviestore.MongoMovies
import tools.SpecClock.given

/**
 * A resolution that collides with a SIBLING document's `tmdbId` must refuse the
 * WHOLE write, `movie_slots` included — not land the slot and then discover the
 * `movies` write collides.
 *
 * That ordering (slots first, `movies` second, the duplicate-key failure on the
 * second swallowed with a log line) stranded three prod films permanently
 * invisible on 2026-09-16: each kept its previous `tmdbId: null`, while its
 * `movie_slots` `TMDB` slot silently carried a match the `movies` document never
 * recorded. Nothing ever revisited them, so the read model
 * pruned their cards while their cinemas still sold tickets. See
 * `docs/misresolution-sweep.md`.
 *
 * Requires MONGODB_URI; skips otherwise.
 */
class MovieRepositoryDuplicateTmdbIdDoesNotOrphanSlotIntegrationSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll with tools.IntegrationMongoSuite {

  private val isolatedDb = tools.IsolatedMongoDatabase.open(mongoTarget, "movies-dup-tmdbid-spec")

  private val db = isolatedDb.database
  override protected def afterAll(): Unit = {
    isolatedDb.drop()
    super.afterAll()
  }

  private val slots = MongoMovieStores.slots(db)
  private val repository = MongoMovies.repository(
    MongoMovieStores.sources(db, _root_.tools.SpecClock.Pinned, screenings = Some(MongoMovieStores.screenings(db)), slots      = Some(slots)))

  private val titleA = "__dup-tmdbid-sentinel-a__"
  private val titleB = "__dup-tmdbid-sentinel-b__"
  private val year   = Some(2026)
  private val sharedTmdbId = 999999

  "an upsert that collides with another document's tmdbId" should
    "refuse the whole write and leave that document's movie_slots untouched" in {
    val idA = StoredMovieRecord.keyFor(titleA, year, titleNormalizer)
    val idB = StoredMovieRecord.keyFor(titleB, year, titleNormalizer)
    try {
      // Film A claims the tmdbId first.
      repository.upsert(titleA, year, MovieRecord(tmdbId = Some(TmdbId(sharedTmdbId))))
      withClue("film A's own resolution must land: ") {
        repository.findByIdChecked(FilmId(idA)).answered.flatMap(_.record.tmdbId) shouldBe Some(TmdbId(sharedTmdbId))
      }

      // Film B exists, unresolved — every scraped film starts this way.
      repository.upsert(titleB, year, MovieRecord())

      // Film B's own resolution now (wrongly) lands on the SAME tmdbId A already holds,
      // carrying a `Tmdb` slot along with it — the shape a real resolution takes.
      val wrongMatch = SourceData(title = Some(titleA), synopsis = Some("actually A's film"))
      // The refusal is an ERROR an operator acts on (infra's WorkerErrorLogRate): the film is stuck unresolved until the holder is sorted out.
      val refused = _root_.tools.LogCapture.errorsThisThread(classOf[services.movies.MongoMovieRepository].getName) { // the repository's logger, shared by its write parts
        repository.upsert(titleB, year, MovieRecord(tmdbId = Some(TmdbId(sharedTmdbId)), data = Map(Tmdb -> wrongMatch)))
      }
      refused.size shouldBe 1
      refused.head should include (s"refused: another document already holds its key or its tmdbId=$sharedTmdbId — the film keeps its previous document")

      withClue("the colliding write must not set tmdbId on B: ") {
        repository.findByIdChecked(FilmId(idB)).answered.flatMap(_.record.tmdbId) shouldBe None
      }
      withClue("and must not leave a TMDB slot behind that B's movies document never recorded: ") {
        slots.findForFilm(FilmId(idB)).get(Tmdb.displayName) shouldBe None
      }
    } finally {
      repository.delete(titleA, year)
      repository.delete(titleB, year)
    }
  }
}
