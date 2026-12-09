package modules.wiring

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.metrics.worker.EnvGatedFeature
import settings.{MissingSetting, ProcessConfiguration}

/**
 * The worker's Telegram alerters are wired only when their env vars are present, and
 * when the workers moved from Fly to k3s the chat/topic ids were left behind: the pods
 * had `TELEGRAM_BOT_TOKEN` and nothing else, and all three alerters were OFF for weeks
 * with nothing to say so. This pins what [[AlertingWiring.alerters]] reports for exactly
 * that environment, so the gauge and the boot WARN built from it name the gap.
 */
class AlertingWiringSpec extends AnyFlatSpec with Matchers {

  private def resolved(vars: Map[String, String]) = new ProcessConfiguration(tools.Env.of(vars.toSeq*))

  private val tokenOnly = Map("TELEGRAM_BOT_TOKEN" -> "bot:token")

  private val afterTheGitopsFix = tokenOnly ++ Map(
    "KINOWO_FALLBACK_TG_CHAT_ID"     -> "-1003950886618",
    "KINOWO_FALLBACK_TG_TOPIC_ID"    -> "2",
    "KINOWO_FILMWEB_DROP_TG_CHAT_ID" -> "-1003950886618",
    "KINOWO_FILMWEB_DROP_TG_TOPIC_ID" -> "5")

  "AlertingWiring.alerters" should "report every alerter off, naming its missing key, on the env k3s shipped with" in {
    AlertingWiring.alerters(resolved(tokenOnly), filmweb = models.FilmwebPath.Wired) shouldBe Seq(
      EnvGatedFeature("filmweb_fallback", Seq(MissingSetting("KINOWO_FALLBACK_TG_CHAT_ID"))),
      EnvGatedFeature("filmweb_drop", Seq(MissingSetting("KINOWO_FILMWEB_DROP_TG_CHAT_ID"))))
  }

  it should "report every alerter on once the chat ids are back" in {
    val alerters = AlertingWiring.alerters(resolved(afterTheGitopsFix), filmweb = models.FilmwebPath.Wired)
    alerters.map(_.name) shouldBe Seq("filmweb_fallback", "filmweb_drop")
    alerters.filterNot(_.enabled) shouldBe empty
  }

  it should "not report the Filmweb drop alerter for a country that has no Filmweb path" in {
    // Off by design there, not by misconfiguration: exporting a 0 would page for nothing.
    AlertingWiring.alerters(resolved(afterTheGitopsFix), filmweb = models.FilmwebPath.Absent).map(_.name) shouldBe Seq("filmweb_fallback")
  }

  // The fallback route pages every country's own-site fallbacks (Flicks, the German and Spanish
  // aggregators), the gone-venue alert and the closure sweep, not only Filmweb's: a country without
  // Filmweb missing its chat id had all of those off with no gauge and no WARN.
  it should "report the fallback route off in a country without Filmweb, which pages its other fallbacks" in {
    AlertingWiring.alerters(resolved(tokenOnly), filmweb = models.FilmwebPath.Absent) shouldBe Seq(
      EnvGatedFeature("filmweb_fallback", Seq(MissingSetting("KINOWO_FALLBACK_TG_CHAT_ID"))))
  }
}
