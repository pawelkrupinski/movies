package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import settings.*

import java.nio.file.Path

/** The values a process resolves from its environment that the other specs leave at their defaults: the deployed
 *  commit, the health port, the application mode, a credential, the heap-dump directory and two counted knobs. */
class ProcessConfigurationDefaultsSpec extends AnyFlatSpec with Matchers {

  private def resolvedFrom(vars: (String, String)*) = new ProcessConfiguration(Env.of(vars*))

  "The deployed GitHub commit" should "be GITHUB_SHA, else unknown" in {
    resolvedFrom("GITHUB_SHA" -> "abc123").githubCommit shouldBe GithubCommitSha("abc123")
    resolvedFrom().githubCommit shouldBe GithubCommitSha("unknown")
  }

  "The health port" should "be PORT when it is a number, else the default" in {
    resolvedFrom("PORT" -> "9001").healthPort(HealthPort(8080)) shouldBe HealthPort(9001)
    resolvedFrom("PORT" -> "not-a-port").healthPort(HealthPort(8080)) shouldBe HealthPort(8080)
    resolvedFrom().healthPort(HealthPort(8080)) shouldBe HealthPort(8080)
  }

  "The application mode" should "be read from APP_MODE in any of its spellings, and a stranger refused" in {
    resolvedFrom("APP_MODE" -> "Production").applicationMode shouldBe Some(ApplicationMode.Production)
    resolvedFrom("APP_MODE" -> "dev").applicationMode shouldBe Some(ApplicationMode.Development)
    resolvedFrom("APP_MODE" -> "test").applicationMode shouldBe Some(ApplicationMode.Test)
    resolvedFrom().applicationMode shouldBe None
    an[IllegalArgumentException] should be thrownBy resolvedFrom("APP_MODE" -> "staging").applicationMode
  }

  "The Google client secret" should "be GOOGLE_CLIENT_SECRET when set" in {
    resolvedFrom("GOOGLE_CLIENT_SECRET" -> "shh").googleClientSecret shouldBe Some(GoogleClientSecret("shh"))
    resolvedFrom().googleClientSecret shouldBe None
  }

  "The heap-dump directory" should "be KINOWO_HEAP_DUMP_DIR, else /data/heapdumps" in {
    resolvedFrom("KINOWO_HEAP_DUMP_DIR" -> "/tmp/dumps").heapDumpDirectory shouldBe HeapDumpDirectory(Path.of("/tmp/dumps"))
    resolvedFrom().heapDumpDirectory shouldBe HeapDumpDirectory(Path.of("/data/heapdumps"))
  }

  "The counted knobs" should "take their environment value, else the default handed in" in {
    resolvedFrom("KINOWO_BG_CONCURRENCY" -> "6").backgroundConcurrency(BackgroundConcurrency(2)) shouldBe BackgroundConcurrency(6)
    resolvedFrom().backgroundConcurrency(BackgroundConcurrency(2)) shouldBe BackgroundConcurrency(2)
    resolvedFrom("KINOWO_FILMWEB_DROP_THRESHOLD" -> "12").filmwebDropThreshold(FilmwebDropThreshold(5)) shouldBe FilmwebDropThreshold(12)
    resolvedFrom().filmwebDropThreshold(FilmwebDropThreshold(5)) shouldBe FilmwebDropThreshold(5)
  }

  "The settings' plain values" should "read back as the text or number the environment held" in {
    val resolved = resolvedFrom("COMMIT_SHA" -> "c0ffee", "KINOWO_SOURCE_REFRESH_RUN" -> "run-7", "KINOWO_COUNTRIES" -> "pl,zz",
      "KINOWO_SHARE_CARD_DIR" -> "/cards", "PORT" -> "9001", "GITHUB_SHA" -> "abc123")
    resolved.commit.value shouldBe "c0ffee"
    resolved.sourceRefreshRun.map(_.value) shouldBe Some("run-7")
    resolved.unknownCountryCodes.map(_.value) shouldBe Seq("zz")
    resolved.shareCardDirectory.value shouldBe "/cards"
    resolved.healthPort(HealthPort(8080)).value shouldBe 9001
    resolved.githubCommit.value shouldBe "abc123"
  }

  "A gated integration's missing settings" should "name each key it lacks, as text" in {
    resolvedFrom("DECODO_PROXY_USER" -> "u").missingFor(GatedIntegration.ResidentialProxy).map(_.value) shouldBe Seq("DECODO_PROXY_PASS")
    resolvedFrom("TMDB_API_KEY" -> "k").missingFor(GatedIntegration.Tmdb) shouldBe Nil
  }
}
