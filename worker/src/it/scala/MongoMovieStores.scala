package integration

import modules.moviestore.MovieStoreSources
import org.mongodb.scala.MongoDatabase
import modules.moviestore.MongoMovies
import services.movies.{MongoMovieRepository, MongoScreeningsRepository, MongoSlotsRepository, ScreeningsRepository, SlotsRepository}
import services.movies.SingleCountryNormalizer.titleNormalizer

/** The movie store's sources as the integration specs open them: over the spec's database, on the system stopwatch and the
 *  default country's normalizer, the side collections only where a case wires them. */
object MongoMovieStores {

  def sources(db: MongoDatabase, clock: java.time.Clock,
              screenings: Option[ScreeningsRepository] = None, slots: Option[SlotsRepository] = None): MovieStoreSources =
    MovieStoreSources(Some(db), clock, stopwatch = _root_.tools.Stopwatch.System, normalizer = titleNormalizer, screenings = screenings, slots = slots)

  def screenings(db: MongoDatabase): MongoScreeningsRepository = new MongoScreeningsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)

  def slots(db: MongoDatabase): MongoSlotsRepository = new MongoSlotsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)

  /** The side collections of a migrated film, and the repository reading its slots from them (`split`), over one database. */
  final case class SplitStores(screenings: MongoScreeningsRepository, slots: MongoSlotsRepository, split: MongoMovieRepository & services.movies.MongoMovieChangeFeed)

  def split(db: MongoDatabase, clock: java.time.Clock = java.time.Clock.systemUTC()): SplitStores = {
    val (scr, slotsStore) = (screenings(db), slots(db))
    SplitStores(scr, slotsStore, MongoMovies.watched(sources(db, clock, screenings = Some(scr), slots = Some(slotsStore))))
  }
}
