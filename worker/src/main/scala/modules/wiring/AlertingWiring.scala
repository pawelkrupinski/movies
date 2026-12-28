package modules.wiring

import java.util.concurrent.TimeUnit

import scala.concurrent.duration.FiniteDuration

import services.alerts.{AlertBurst, BurstLimitedPager, FilmwebDropAlerter, TelegramAlertKind, TelegramNotifier}
import services.cinemas.common.ScrapeOutcomeListener
import services.metrics.worker.EnvGatedFeature
import settings.{AlertRoute, TelegramRoute, FilmwebDropThreshold, ProcessConfiguration}

/** The Telegram alerters, each wired only when its bot token + chat id are
 *  configured (absent in CI / local without secrets → no alerts). An alerter left
 *  off is NOT silent any more: [[alerterFeatures]] feeds the
 *  `kinowo_worker_alerter_enabled` gauge and the boot WARN (see [[EnvGatedFeature]]).
 *  See reference_fallback_telegram_channel. */
trait AlertingWiring { self: WorkerWiring =>
  private val AlertBurstWindow = FiniteDuration(1L, TimeUnit.HOURS)

  private def notifierFor(route: TelegramRoute): TelegramNotifier = new TelegramNotifier(httpFetch, route, country.code, workerMetrics.telegramNotifications.recorderFor(country.code))

  // Telegram alerter for fallback spells a day old, their recoveries, and uncovered venues. Posts to the dedicated
  // "Fallback to Filmweb" topic when a topic id is set.
  protected lazy val fallbackTelegramNotifier: Option[TelegramNotifier] =
    configuration.telegramRoute(AlertRoute.FilmwebFallback).toOption.map(notifierFor)

  // Per-venue fallback pages are burst-limited PER KIND (ENTER / RECOVERED /
  // UNCOVERED / the gone-venue page): an aggregator outage hands every venue on it
  // over at once, and a thousand pages bury the one that means something.
  private lazy val fallbackPagers: Option[BurstLimitedPager] =
    fallbackTelegramNotifier.map(notifier =>
      new BurstLimitedPager(notifier.send, AlertBurst(10, AlertBurstWindow), clock))

  protected def fallbackPager(kind: TelegramAlertKind): String => Unit =
    message => fallbackPagers.foreach(_.pagerFor(kind)(message))

  // Telegram alerter for the OTHER half of the Filmweb story: a venue whose sole
  // source IS Filmweb (no own-site fallback possible) going empty/404 because
  // Filmweb dropped it — a nudge to migrate it to an own-site scraper. Posts to
  // the dedicated "Filmweb Drops Cinemas" channel; off unless its chat id is set,
  // so CI / local without secrets raise no alerts.
  protected lazy val filmwebDropAlerter: Option[FilmwebDropAlerter] =
    configuration.telegramRoute(AlertRoute.FilmwebDrop).toOption.filter(_ => filmwebEnabled).map { route =>
      new FilmwebDropAlerter(filmwebOnlyCinemas, notifierFor(route).send(TelegramAlertKind.FilmwebDrop),
        configuration.filmwebDropThreshold(FilmwebDropThreshold(3)))
    }

  // The single drop-watcher shared across every UptimeRecordingScraper wrap (it
  // self-filters to the Filmweb-only venues), or a no-op when unconfigured.
  protected lazy val scrapeOutcomeListener: ScrapeOutcomeListener =
    filmwebDropAlerter.getOrElse(ScrapeOutcomeListener.NoOp)

  /** Which of this country's alerters are wired, read from the same routes as the
   *  alerters above so the gauge and the wiring cannot disagree. */
  lazy val alerterFeatures: Seq[EnvGatedFeature] = AlertingWiring.alerters(configuration, country.filmweb)

  /** Publish [[alerterFeatures]] and WARN, naming the missing keys, for any that is off. */
  def reportAlerters(): Unit = {
    workerMetrics.envGatedFeatures.recordAlerters(country.code, alerterFeatures)
    EnvGatedFeature.disabledWarning("alerter", alerterFeatures).foreach(w => logger.warn(s"[${country.code}] $w"))
  }
}

object AlertingWiring {
  /** Every alerter this country runs, on or off. The fallback route is every country's: it pages each
   *  fallback spell (Filmweb's or another aggregator's), the gone-venue alert and the closure sweep; its
   *  `filmweb_fallback` name is the one the alert rules and dashboards know it by. The Filmweb drop
   *  alerter is left out where Filmweb is not wired at all: off by design there, and a 0 would page for nothing. */
  def alerters(configuration: ProcessConfiguration, filmweb: models.FilmwebPath): Seq[EnvGatedFeature] = {
    def feature(name: String, route: AlertRoute) = EnvGatedFeature.from(name, configuration.telegramRoute(route))
    feature("filmweb_fallback", AlertRoute.FilmwebFallback) +:
      (if filmweb == models.FilmwebPath.Wired then Seq(feature("filmweb_drop", AlertRoute.FilmwebDrop)) else Nil)
  }
}
