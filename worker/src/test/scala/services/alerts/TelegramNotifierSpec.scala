package services.alerts

import clients.tools.{ConstantHttpFetch, ScriptedByUrlHttpFetch}
import settings.{TelegramBotToken, TelegramChatId, TelegramRoute, TelegramTopicId}

import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.metrics.PrometheusExposition
import tools.{HttpFetch, RequestJournal}

class TelegramNotifierSpec extends AnyFlatSpec with Matchers {

  /** Logs the URLs the notifier fetches (and answers empty). */
  private def capturingFetch = new RequestJournal(new ConstantHttpFetch(""))

  private val failing: HttpFetch = new ScriptedByUrlHttpFetch(_ => throw new RuntimeException("network down"))

  private def route(chat: Long = 1L) = TelegramRoute(TelegramBotToken("T"), TelegramChatId(chat), None)

  /** Sends one `kind` page through `http` for `country`, returning the rendered metrics. */
  private def sendOnce(http: HttpFetch, country: String, kind: TelegramAlertKind): String = {
    val registry = new PrometheusRegistry()
    val metrics  = new TelegramNotificationMetrics(Seq("pl", "us"), registry)
    new TelegramNotifier(http, route(), country, metrics.recorderFor(country)).send(kind)("Kino Praha\n  down → Filmweb")
    PrometheusExposition.render(registry)
  }

  "TelegramNotifier" should "build a sendMessage URL with chat id, topic and URL-encoded text" in {
    val http = capturingFetch
    new TelegramNotifier(http, TelegramRoute(TelegramBotToken("BOT:TOKEN"), TelegramChatId(-1003950886618L), Some(TelegramTopicId(2))),
      "pl", (_, _) => ()).send(TelegramAlertKind.GoneVenue)("Kino Praha down → Filmweb")

    http.gets.last should startWith ("https://api.telegram.org/botBOT:TOKEN/sendMessage?")
    http.gets.last should include ("chat_id=-1003950886618")
    http.gets.last should include ("message_thread_id=2")
    http.gets.last should include ("text=Kino+Praha+down+%E2%86%92+Filmweb")   // space→+, arrow + spaces encoded
  }

  it should "omit message_thread_id when no topic is set" in {
    val http = capturingFetch
    new TelegramNotifier(http, route(123L), "pl", (_, _) => ()).send(TelegramAlertKind.GoneVenue)("hi")
    http.gets.last should include ("chat_id=123")
    http.gets.last should not include "message_thread_id"
  }

  it should "swallow a delivery failure (never throw into the scrape tick)" in {
    noException should be thrownBy new TelegramNotifier(failing, route(), "pl", (_, _) => ()).send(TelegramAlertKind.GoneVenue)("x")
  }

  // A delivered page used to leave no trace at all, so nobody could count what was sent.
  it should "count a delivered page as sent, under its kind and country" in {
    val metrics = sendOnce(capturingFetch, "us", TelegramAlertKind.fallback("ENTER"))

    metrics should include ("""kinowo_worker_telegram_notifications_total{country="us",kind="fallback_enter",outcome="sent"} 1""")
    metrics should include ("""kinowo_worker_telegram_notifications_total{country="us",kind="fallback_enter",outcome="failed"} 0""")
  }

  it should "count a failed page as failed, under its kind and country" in {
    val metrics = sendOnce(failing, "pl", TelegramAlertKind.GoneVenue)

    metrics should include ("""kinowo_worker_telegram_notifications_total{country="pl",kind="gone_venue",outcome="failed"} 1""")
    metrics should include ("""kinowo_worker_telegram_notifications_total{country="pl",kind="gone_venue",outcome="sent"} 0""")
  }

  "TelegramNotificationMetrics" should "seed every country × known kind × outcome at 0, so the failure alert sees a first failure" in {
    val registry = new PrometheusRegistry()
    val _        = new TelegramNotificationMetrics(Seq("pl", "us"), registry)
    val text     = PrometheusExposition.render(registry)
    for c <- Seq("pl", "us"); k <- TelegramAlertKind.all; o <- TelegramOutcome.all do
      text should include (s"""kinowo_worker_telegram_notifications_total{country="$c",kind="${k.value}",outcome="$o"} 0""")
  }
}
