package services.cinemas

import models.{Cinema, CinemaMovie, Multikino, UkRoster}
import services.UptimeMonitor
import services.cinemas.ScriptedCinemaScraper.OneMovie
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{CinemaScraper, FallbackAfter, SourceFallbackScraper}
import services.fallback.{FallbackEvent, FallbackState, InMemoryFallbackStore}

import scala.concurrent.duration.*

import java.time.Instant

/** A [[SourceFallbackScraper]] on a scripted primary and fallback, a hand-moved clock and in-memory state, with what it
 *  recorded (the uptime buckets, the stored state, the fired events): the world the fallback specs of the scrapers and
 *  the worker drive. */
class FallbackHarness(
  primaryPlan: Seq[Either[Throwable, Seq[CinemaMovie]]],
  filmweb:     Option[CinemaScraper],
  base:        FiniteDuration = 10.minutes,
  grace:       FiniteDuration = 6.hours,
  trigger:     Option[FallbackAfter] = None,
  name:        String = "Filmweb",
  val cinema:  Cinema = Multikino,
  // Shared across harnesses to model a worker restart: a fresh scraper, the same persisted state.
  val store:   InMemoryFallbackStore = new InMemoryFallbackStore
) {
  // Buckets follow the harness clock, so a tick moved into a later 15-minute
  // bucket is judged on its own; on the wall clock every tick shared one bucket.
  val monitor = new UptimeMonitor(clock = new java.time.Clock {
    def instant(): Instant                     = clock
    def getZone: java.time.ZoneId              = java.time.ZoneOffset.UTC
    override def withZone(zone: java.time.ZoneId): java.time.Clock = this
  }, sleep = _ => ())
  val primary = ScriptedCinemaScraper(primaryPlan, forCinema = cinema, repeatLast = true)
  var clock: Instant = Instant.parse("2026-06-10T08:00:00Z")
  /** The state of a fallback listing nothing since `first`, last seen so now. */
  def emptySpellSince(first: Instant): Option[FallbackState.EmptySpell] = Some(FallbackState.EmptySpell(since = first, lastSeen = clock))
  val events = collection.mutable.ListBuffer.empty[(FallbackState, FallbackEvent)]
  val scraper = new SourceFallbackScraper(
    primary,
    fallback = () => filmweb, fallbackName = name, fallbackRef = () => Some("2180"),
    monitor, store,
    now = () => clock, baseBackoff = base, maxBackoff = 60.minutes, fallbackAfter = trigger.getOrElse(FallbackAfter.FailingFor(grace)),
    onEvent = (s, e) => events += ((s, e))
  )
  def bucket = monitor.history(cinema.displayName).last   // newest: history is oldest-first
  def state  = store.get(cinema.displayName)
  def advance(d: FiniteDuration): Unit = clock = clock.plusMillis(d.toMillis)
  /** Fail through the grace window into fallback, then re-probe (still down) once an hour for `hours`. */
  def onFallbackFor(hours: Int): Unit = {
    tickSwallowing()             // grace
    advance(6.hours + 1.minute)
    scraper.fetch()              // ENTER
    (1 to hours).foreach { _ => advance(1.hour); scraper.fetch() }   // past each backoff → PROBE_FAILED
  }
  /** Drive one failing tick, swallowing the re-raised throw a grace tick emits. */
  def tickSwallowing(): Unit = try { scraper.fetch(); () } catch { case _: RuntimeException => () }
}

object FallbackHarness {
  val Service: String = Multikino.displayName

  def boom = new RuntimeException("primary down")

  def filmwebWith(movies: Seq[CinemaMovie]): StubCinemaScraper = ScriptedCinemaScraper(List.fill(99)(Right(movies)))

  /** A venue with no fallback whose primary threw past its grace window: the tick that reached the window re-raised. */
  def uncoveredPastGrace(): FallbackHarness = {
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    intercept(h.scraper.fetch())
    h
  }

  /** [[uncoveredPastGrace]], then it stays down another hour and another day. */
  def uncoveredForDays(): FallbackHarness = {
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute); h.tickSwallowing()
    h.advance(1.hour); h.tickSwallowing()
    h.advance(1.day);  h.tickSwallowing()
    h
  }

  /** A rooftop venue (open May..September) whose spell began in April and is still down a day into its season. */
  def uncoveredIntoItsSeason(): FallbackHarness = {
    val h = new FallbackHarness(Seq(Left(boom)), filmweb = None, cinema = UkRoster("RooftopFilmClubStratfordRoofEast"))
    h.clock = Instant.parse("2027-04-30T08:00:00Z")
    h.tickSwallowing()
    h.advance(6.hours + 1.minute); h.tickSwallowing()   // 04-30 14:01: uncovered, off season
    h.advance(1.hour);             h.tickSwallowing()
    h.advance(10.hours);           h.tickSwallowing()   // 05-01 01:01: the season has begun
    h.advance(1.hour);             h.tickSwallowing()
    h.advance(1.day);              h.tickSwallowing()
    h
  }

  /** A venue with no fallback that was uncovered, recovered, and went down again past a second grace window. */
  def uncoveredAgainAfterRecovery(): FallbackHarness = {
    val h = new FallbackHarness(Seq(Left(boom), Left(boom), Right(OneMovie), Left(boom)), filmweb = None)
    h.tickSwallowing()
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()                        // spell 1 elapses
    h.advance(1.minute)
    h.scraper.fetch()                         // recovered: the grace clock is cleared
    h.advance(1.minute); h.tickSwallowing()   // spell 2 starts here, back inside the window
    h.advance(6.hours + 1.minute)
    h.tickSwallowing()                        // spell 2 elapses
    h
  }

  private def intercept(body: => Unit): Unit =
    try { body; throw new IllegalStateException("the scraper should have re-raised the primary's throw") } catch { case _: RuntimeException => () }
}
