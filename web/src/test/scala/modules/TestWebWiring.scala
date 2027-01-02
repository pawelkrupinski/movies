package modules

import models.StoredMovieRecord

import modules.webwiring.Wiring

import models.{Country, MovieRecord}
import services.MongoConnection
import settings.MongoAddress
import services.movies.InMemoryMovieRepository
import services.readmodel.{InMemoryReadModelRepository, ReadModelProjection, ReadModelReader}
import play.api.test.Helpers.stubControllerComponents

/** The web composition root over a DISABLED Mongo and an in-memory corpus, so a spec
 *  drives the real `Wiring` — every lazy val as production builds it — without a
 *  cluster. `seed` is projected through the real `ReadModelProjection`, exactly as
 *  the worker writes it, so boot's hydrate has production's single fill path.
 *  `country` is the deployment it boots as — handed in as `AppLoader` hands in the
 *  production one, never set in the environment. Override any member by name for what
 *  a spec needs to pin (the clock, a provider). */
open class TestWebWiring(
    seed: Seq[(String, Option[Int], MovieRecord)] = Seq.empty,
    val country: Country = Country.default) extends Wiring {
  // No knob set, whatever the shell running the specs holds (unit specs read no process environment:
  // NoRealDependenciesInUnitSpecsSpec); a spec pins one by overriding this with `Env.of(...)`.
  lazy val env: tools.Env = tools.Env.of()
  // No cluster: every connection the wiring opens at this address stays disabled — the
  // corpus, the users database and the /debug stacks alike — whatever MONGODB_URI the
  // shell holds (CI runs the unit suites with it set).
  val mongoAddress: MongoAddress = MongoAddress.Disabled
  // The process's Mongo write-error sink stays unbound: this JVM runs other specs alongside, and their stores must not
  // count into this wiring's registry (WebMetricsAtBootSpec, "a test wiring").
  protected def adoptMongoWriteErrors(series: tools.MongoWriteErrors.Series): Unit = ()
  // The /debug read-mirror is the one Mongo the wiring still opens from an env knob
  // (MONGODB_MOVIES_MIRROR_URI, a dev-only convenience), so it stays shut here too — the
  // /debug stacks would otherwise dial it with every OTHER country in tow.
  override protected lazy val debugExtraClient: Option[org.mongodb.scala.MongoClient]  = None
  override lazy val movieMirrorConnection: MongoConnection = mongoConnection
  override lazy val movieRepository = new InMemoryMovieRepository(seed, normalizer = titleNormalizer)
  override lazy val movieListingReader = services.movies.MovieListingReader.stripping(movieRepository)
  override lazy val readModelRepository: ReadModelReader = {
    val store = new InMemoryReadModelRepository()
    seed.foreach { case (title, year, record) =>
      val stored = StoredMovieRecord.synthesised(title, year, record, services.movies.SingleCountryNormalizer.titleNormalizer)
      store.upsertMovie(ReadModelProjection.resolve(stored, titleNormalizer)(using services.evidence.LatestTitleYear.of(clock)))
      ReadModelProjection.screenings(stored).foreach(store.upsertScreening)
    }
    store
  }

  // The real bundles, as production's: a controller resolves its deployment `Messages`
  // off these components, and the stub default has none (every key renders as itself).
  val controllerComponents = stubControllerComponents(messagesApi = testsupport.TestMessages.messagesApi)
  def environmentMode       = play.api.Mode.Test
  // Unmounted, as the specs' routes are.
  def mountPath             = "/"
  def messagesApi           = testsupport.TestMessages.messagesApi
  given materializer: org.apache.pekko.stream.Materializer = null

  /** Expose the protected data-layer start so a spec can drive it. */
  def boot(): Unit = start()
  /** …and the protected stop. */
  def shutdown(): Unit = stop()
}
