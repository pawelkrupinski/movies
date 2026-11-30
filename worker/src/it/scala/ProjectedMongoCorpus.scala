package integration

import org.mongodb.scala.MongoDatabase
import services.movies.SingleCountryNormalizer.titleNormalizer
import modules.moviestore.{MongoMovies, MovieStoreSources}
import services.movies.{MongoScreeningsRepository, MongoSlotsRepository}
import services.readmodel.{MongoReadModelRepository, ReadModelBoot, ReadModelProjector, ReadModelProjectorFixtures, ReadModelSweeper}
import tools.{IntegrationCorpusDatabase, IntegrationMongoTarget}

/** The production storage split — `movies` + `screenings` + `movie_slots` — with the real
 *  read model and a projector (and the sweeper over it), in a database of the suite's own (the projector reads
 *  and writes `web_*` whole, so a co-running spec's rows would be indistinguishable).
 *
 *  The projector is NOT subscribed: each spec attaches it to the repository's shared cursor
 *  itself (`repository.watchUpserts(projector.onMovieUpsert)`), next to whatever other
 *  listener it is asserting through. */
final class ProjectedMongoCorpus(db: MongoDatabase) {
  /** The corpus database's name — what an oplog count ([[tools.OplogWrites]]) is scoped to. */
  val databaseName: String = db.name
  val screenings = new MongoScreeningsRepository(Some(db), clock = _root_.tools.SpecClock.Pinned, stopwatch = _root_.tools.Stopwatch.System)
  val slots      = new MongoSlotsRepository(Some(db), clock = _root_.tools.SpecClock.Pinned, stopwatch = _root_.tools.Stopwatch.System)
  val repository = MongoMovies.watched(
    MovieStoreSources(
      Some(db),
      _root_.tools.SpecClock.Pinned,
      screenings = Some(screenings),
      slots = Some(slots),
      normalizer = titleNormalizer,
      stopwatch = _root_.tools.Stopwatch.System))
  val readModel  = new MongoReadModelRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)
  val projector  = ReadModelProjector(repository, readModel, readModel, stopwatch = _root_.tools.SpecStopwatch.Frozen, clock = tools.SpecClock.Pinned)
  val boot       = new ReadModelBoot(projector, ReadModelProjectorFixtures.scheduler())
  val sweeper    = ReadModelSweeper(projector.projection)

  private def close(): Unit = { readModel.close(); repository.close(); slots.close(); screenings.close() }
}

object ProjectedMongoCorpus {
  /** Run `body` over a fresh corpus database on `target`, named for `suite`, dropped afterwards. */
  def withCorpus[A](target: IntegrationMongoTarget, suite: String)(body: ProjectedMongoCorpus => A): A =
    IntegrationCorpusDatabase.withDatabase(target, suite) { db =>
      val corpus = new ProjectedMongoCorpus(db)
      try body(corpus) finally corpus.close()
    }
}
