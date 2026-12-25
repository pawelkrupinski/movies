package tools

import services.evidence.LatestTitleYear

import services.MongoConnection
import modules.moviestore.{MongoMovies, MovieStoreSources}

import java.nio.file.{Files, Paths}
import scala.jdk.CollectionConverters._
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * Dumps the distinct cinema + display titles from the prod `movies` collection
 * into a checked-in fixture, so `ProdTitlesNormalizationSpec` can replay the
 * real long-tail of production titles through the rule engine — the "tests
 * generated from prod db" requirement.
 *
 * Run against prod (read-only; the wrapper opens the ssh tunnel and supplies MONGODB_URI
 * from the Touch ID vault):
 *   scripts/with-prod-mongo.sh sbt 'common/Test/runMain tools.SnapshotProdTitlesToFixture'
 *
 * Re-run whenever you want fresh coverage; commit the regenerated fixture.
 */
object SnapshotProdTitlesToFixture {
  private val clock = java.time.Clock.systemUTC()

  // The latest year a title may name (`LatestTitleYear`), read off this clock once: the run is one unit of work.
  private given LatestTitleYear = LatestTitleYear.of(clock)
  private val Out = Paths.get("common/src/test/resources/fixtures/prod-movies/titles.txt")

  def main(args: Array[String]): Unit = {
    val connection = new MongoConnection(_root_.settings.ProcessConfiguration.resolve().toolMongoConnection, services.MongoRequirement.Required)
    val repository = MongoMovies.repository(
      MovieStoreSources(connection.database, clock, normalizer = titleNormalizer, stopwatch = _root_.tools.Stopwatch.System, screenings = None, slots = None))
    try {
      val records = repository.findAll()
      val titles = records
        .flatMap(r => r.record.evidence.titles + r.title)
        .map(_.trim).filter(_.nonEmpty).distinct.sorted
      Files.createDirectories(Out.getParent)
      Files.write(Out, titles.asJava)
      println(s"Wrote ${titles.size} distinct prod titles from ${records.size} records to $Out")
    } finally {
      repository.close()
      connection.close()
    }
  }
}
