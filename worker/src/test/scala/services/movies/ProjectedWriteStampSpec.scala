package services.movies

import models.{CacheKey, FilmId, MovieRecord, Multikino, Showtime, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.MutableClock
import ratchets.testsupport.ThePoint.thePoint

import java.time.{Duration, Instant, LocalDateTime}

/** The identity projection's writes stamp the cache's `lastModified` from the instant the projection read once
 *  (CLAUDE.md, "Read once"), never from a read of the cache's own clock: one projection, one answer. */
class ProjectedWriteStampSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val id         = FilmId("fstamp")
  private val filmKey        = CacheKey.stored("Stamp", "stamp|2026")
  private val first      = LocalDateTime.of(2036, 10, 7, 18, 0)
  private def film(hour: Int) = MovieRecord(data = Map(normalizer.slotKey(Multikino, "Stamp") ->
    SourceData(title = Some("Stamp"), releaseYear = Some(2026), showtimes = Seq(Showtime(first.plusHours(hour.toLong), None)))))
  private val projectionRead = Instant.parse("2036-10-07T12:00:00Z")

  private final class World {
    val clock  = new MutableClock(Instant.parse("2036-01-01T00:00:00Z")).movingEachReadBy(Duration.ofSeconds(1))
    val cache  = new CaffeineMovieCache(InMemoryMovieRepository.withSideRows(normalizer = normalizer), normalizer = normalizer, clock = clock, stringPool = new _root_.models.StringPool).bootHydrated()
    val reads  = clock.readCount // the cache's own boot reads, before any projected write
  }

  "a projected write" should "stamp the cache from the projection's instant, reading the cache's clock not at all" in {
    val w = new World
    w.cache.writeProjected(id, filmKey, film(0), projectionRead) shouldBe WriteOutcome.Written
    w.cache.patchProjected(id, filmKey, w.cache.get(filmKey).get, film(2), projectionRead.plusSeconds(1)) shouldBe WriteOutcome.Written
    w.cache.retireProjected(id, projectionRead.plusSeconds(2)) shouldBe WriteOutcome.Written
    thePoint {
      (w.clock.readCount - w.reads, w.cache.lastModified) shouldBe ((0, projectionRead.plusSeconds(2)))
    }
  }

  it should "keep the stamp strictly forward when the projection's instant is no later than the last stamp" in {
    val w = new World
    w.cache.writeProjected(id, filmKey, film(0), projectionRead)
    val stamped = w.cache.lastModified
    w.cache.writeProjected(id, filmKey, film(1), projectionRead.minusSeconds(5))
    thePoint {
      w.cache.lastModified.isAfter(stamped) shouldBe true
    }
  }
}
