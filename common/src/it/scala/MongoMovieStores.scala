package integration

import modules.moviestore.MovieStoreSources
import org.mongodb.scala.MongoDatabase
import modules.moviestore.{MongoMovies, MovieStoreTuning}
import services.movies.{MongoMovieRepository, MongoScreeningsRepository, MongoSlotsRepository, ScreeningsRepository, SlotsRepository}
import services.movies.SingleCountryNormalizer.titleNormalizer

/** The movie store's sources as the integration specs open them: over the spec's database, on the system stopwatch and the
 *  default country's normalizer, the side collections only where a case wires them. */
object MongoMovieStores {

  def sources(db: MongoDatabase, clock: java.time.Clock,
              screenings: Option[ScreeningsRepository] = None, slots: Option[SlotsRepository] = None): MovieStoreSources =
    MovieStoreSources(Some(db), clock, stopwatch = _root_.tools.Stopwatch.System, normalizer = titleNormalizer, screenings = screenings, slots = slots)

  /** [[sources]] with both side collections of `db` wired, as production's store is. */
  def splitSources(db: MongoDatabase, clock: java.time.Clock): MovieStoreSources =
    sources(db, clock, screenings = Some(screenings(db)), slots = Some(slots(db)))

  def screenings(db: MongoDatabase): MongoScreeningsRepository = new MongoScreeningsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)

  def slots(db: MongoDatabase): MongoSlotsRepository = new MongoSlotsRepository(Some(db), stopwatch = _root_.tools.Stopwatch.System)

  /** The side collections over one database and the repository reading its slots and showtimes from them, watching no change. */
  final case class SideStores(screenings: MongoScreeningsRepository, slots: MongoSlotsRepository, repository: MongoMovieRepository)

  def sideStores(db: MongoDatabase, clock: java.time.Clock, tuning: MovieStoreTuning = MovieStoreTuning()): SideStores = {
    val (showtimes, rows) = (screenings(db), slots(db))
    SideStores(showtimes, rows, MongoMovies.repository(sources(db, clock, screenings = Some(showtimes), slots = Some(rows)), tuning))
  }

  /** The side collections of a migrated film, and the repository reading its slots from them (`split`), over one database. */
  final case class SplitStores(screenings: MongoScreeningsRepository, slots: MongoSlotsRepository, split: MongoMovieRepository & services.movies.MongoMovieChangeFeed)

  def split(db: MongoDatabase, clock: java.time.Clock): SplitStores = {
    val (scr, slotsStore) = (screenings(db), slots(db))
    SplitStores(scr, slotsStore, MongoMovies.watched(sources(db, clock, screenings = Some(scr), slots = Some(slotsStore))))
  }
}
