package modules

import modules.wiring.WorkerWiring

import clients.tools.FailingHttpFetch
import models.{Cinema, Country}
import services.MongoConnection
import services.cinemas.pl.FilmwebCinemaId
import tools.{HttpFetch, ObjectGraph, SameThreadExecutionBudget}

/** A whole worker wiring over a disabled Mongo whose network leaf refuses every call: what the specs
 *  that walk EVERY member a wiring declares build (`CountryIsolationMatrixSpec`, `WorkerWiringLifecycleSpec`). */
open class OfflineWorkerWiring(c: Country) extends WorkerWiring(c, new SameThreadExecutionBudget) {
  override lazy val mongoConnection: MongoConnection =
    new MongoConnection(settings.MongoConnectionSettings(None, settings.MongoDatabaseName("unused")), services.MongoRequirement.Optional)
  override protected def realHttpLeaf: HttpFetch = new FailingHttpFetch((_, url) => new java.io.IOException(s"no network in this spec: $url"))
  override def filmwebFallbackIds: Map[Cinema, FilmwebCinemaId] = Map.empty

  /** Build EVERY member the wiring declares — not a hand-kept list of the ones someone
   *  thought of, which a component added tomorrow would not be on — and name any that could
   *  not be built (the network leaf refuses every call). */
  def forceBoot(): Seq[(String, Throwable)] = {
    val failed = ObjectGraph.forceLazyMembers(this)
    registerCacheMetrics()
    failed
  }
}
