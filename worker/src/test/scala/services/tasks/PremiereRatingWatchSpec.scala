package services.tasks

import models.{Country, ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cadence.InMemoryRatingCadenceStore
import models.FreshnessKind
import services.movies.{InMemoryMovieRepository, ListingSeed, HydratedMovieCache}
import services.movies.SingleCountryNormalizer.titleNormalizer
import ratchets.testsupport.ThePoint.thePoint

import java.time.{Clock, Instant, LocalDate, ZoneOffset}
import scala.concurrent.duration.*

class PremiereRatingWatchSpec extends AnyFlatSpec with Matchers {

  // "Jak żyć, żeby nie zwariować": PL release 2026-10-23, no Filmweb rating yet.
  private val Zwariowac = TmdbId(1489938)
  private val Release = LocalDate.parse("2026-10-23")
  private val FwKey   = s"${FreshnessKind.FilmwebRating.label}|tmdb:$Zwariowac"
  private val ImdbKey = s"${FreshnessKind.ImdbRating.label}|tmdb:$Zwariowac"
  private val RtKey   = s"${FreshnessKind.RtRating.label}|tmdb:$Zwariowac"

  private def at(instant: String): Clock = Clock.fixed(Instant.parse(instant), ZoneOffset.UTC)

  private def watch(clock: Clock, releases: Map[TmdbId, LocalDate] = Map(Zwariowac -> Release),
                    country: Country = Country.default): PremiereRatingWatch = {
    val cache = cacheWithJakZycRatedOnlyByImdb()
    new PremiereRatingWatch(cache, ids => releases.view.filterKeys(ids.toSet).toMap, country, clock)
  }

  /** A cache holding "Jak żyć, żeby nie zwariować", already rated by IMDb (a festival screening): Filmweb, RT and Metacritic have nothing. */
  private def cacheWithJakZycRatedOnlyByImdb() = {
    val cache = HydratedMovieCache.over(new InMemoryMovieRepository(normalizer = titleNormalizer))
    ListingSeed.row(cache, "Jak żyć, żeby nie zwariować")(_.copy(tmdbId = Some(Zwariowac), imdbId = Some(ImdbId("tt1")), imdbRating = Some(6.8)))
    cache
  }

  private val Fast = Some(services.cadence.RatingCadence.PremiereInterval)

  "PremiereRatingWatch" should "hold every source of a film five days before its release to the premiere interval, rated or not" in {
    val w = watch(at("2026-10-18T09:00:00Z"))
    Seq(FwKey, RtKey, ImdbKey).map(w.capFor) shouldBe Seq(Fast, Fast, Fast)
  }

  // Every reaper tick and handler pickup asks: one rebuild (the release dates are a Mongo read) once the set is stale,
  // the other askers answered from the last set meanwhile -- not queued behind the rebuild's read.
  it should "answer from the last set while another asker rebuilds it" in {
    val clock   = new _root_.tools.MutableClock(Instant.parse("2026-10-22T09:00:00Z"))
    val bound   = _root_.tools.SpecTimeouts.Io.toMillis
    val entered = new java.util.concurrent.CountDownLatch(1)
    val opened  = new java.util.concurrent.CountDownLatch(1)
    val reads   = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = cacheWithJakZycRatedOnlyByImdb()
    val w = new PremiereRatingWatch(cache, ids => {
      if reads.incrementAndGet() > 1 then { entered.countDown(); opened.await(bound, java.util.concurrent.TimeUnit.MILLISECONDS) }
      Map(Zwariowac -> Release).view.filterKeys(ids.toSet).toMap
    }, Country.default, clock)
    w.capFor(FwKey) shouldBe Fast                                        // the first build
    clock.advance(java.time.Duration.ofDays(1))                          // stale, and a new day: the dates are read again
    val rebuilding = java.util.concurrent.CompletableFuture.runAsync(() => { w.capFor(FwKey); () })
    val meanwhile =
      try {
        entered.await(bound, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
        _root_.tools.Answered.at("an ask while another rebuilds")(w.capFor(FwKey))
      } finally { opened.countDown(); rebuilding.get(bound, java.util.concurrent.TimeUnit.MILLISECONDS); () }
    thePoint { meanwhile shouldBe Fast }
  }

  it should "keep the last set when a rebuild fails, trying again only a full period later" in {
    val clock = new _root_.tools.MutableClock(Instant.parse("2026-10-22T09:00:00Z"))
    val reads = new java.util.concurrent.atomic.AtomicInteger(0)
    val cache = cacheWithJakZycRatedOnlyByImdb()
    val w = new PremiereRatingWatch(cache, ids => {
      if reads.incrementAndGet() > 1 then throw new java.io.IOException("mongo down")
      Map(Zwariowac -> Release).view.filterKeys(ids.toSet).toMap
    }, Country.default, clock)
    w.capFor(FwKey) shouldBe Fast                                         // the first build
    clock.advance(java.time.Duration.ofDays(1))                           // stale, and a new day: the dates are read again, and fail
    // ERROR: someone must act on a rebuild that keeps serving stale caps (WorkerErrorLogRate counts this line).
    val errors = _root_.tools.LogCapture.errorsThisThread(classOf[PremiereRatingWatch].getName) {
      w.capFor(FwKey) shouldBe Fast                                       // the last set stands
      w.capFor(FwKey) shouldBe Fast
    }
    reads.get() shouldBe 2                                                // the failed rebuild was not retried at every ask
    thePoint { errors shouldBe Seq(s"[${Country.default.code}] premiere rating watch rebuild failed: mongo down") }
  }

  // "Avengers: Doomsday": its RT score landed on its release day and the source left the watch at once, so a 51% stood
  // for 64h while RT fell to 44% (the owner, 2026-12-17). A rated source is held like an unrated one.
  it should "hold a source that already has a rating in the opening week" in {
    watch(at("2026-10-24T09:00:00Z")).capFor(ImdbKey) shouldBe Fast
  }

  it should "hold a film from a week before its release to a week after it, and leave it alone outside" in {
    Seq("2026-10-15T09:00:00Z", "2026-10-16T09:00:00Z", "2026-10-30T20:00:00Z", "2026-10-31T09:00:00Z")
      .map(t => watch(at(t)).capFor(FwKey)) shouldBe Seq(None, Fast, Fast, None)
  }

  it should "hold nothing for a film with no known release date" in {
    watch(at("2026-10-23T09:00:00Z"), releases = Map.empty).capFor(FwKey) shouldBe None
  }

  it should "never hold a source the country does not refresh (Filmweb outside Poland)" in {
    val uk = Country.all.find(!_.filmwebEnabled).get
    watch(at("2026-10-23T09:00:00Z"), country = uk).capFor(FwKey) shouldBe None
  }

  // The schedule the reaper and every rating handler share: a quiet film had backed off to 32h,
  // so a refresh early on its premiere day kept it waiting into the next.
  "RatingSchedule.dueWindow" should "make a backed-off film due again within the premiere interval, rated or not" in {
    val cadence = new InMemoryRatingCadenceStore
    val checked = Instant.parse("2026-10-17T04:00:00Z")
    (0 until 12).foldLeft(checked)((t, _) => { cadence.record(ImdbKey, None, t); t.plusSeconds(8 * 3600) })
    val last = Instant.parse("2026-10-23T04:00:00Z")
    services.cadence.RatingCadence.intervalFor(cadence.statsFor(ImdbKey)) shouldBe 32.hours

    // Around the premiere: due again once the 4h premiere interval has run.
    val premiere = RatingSchedule.dueWindow(cadence, watch(at("2026-10-23T09:00:00Z")).capFor)
    premiere.isDue(ImdbKey, Some(last), last.plusSeconds(4 * 3600)) shouldBe true
    // Past the window: the plain 32h cadence, boundary for boundary.
    val after = RatingSchedule.dueWindow(cadence, watch(at("2026-11-20T09:00:00Z")).capFor)
    val plain = new DueWindow(32.hours)
    (1 to 40).map(h => last.plusSeconds(h * 3600L)).foreach { t =>
      after.isDue(ImdbKey, Some(last), t) shouldBe plain.isDue(ImdbKey, Some(last), t)
    }
    thePoint { (1 to 40).exists(h => !after.isDue(ImdbKey, Some(last), last.plusSeconds(h * 3600L))) shouldBe true }
  }
}
