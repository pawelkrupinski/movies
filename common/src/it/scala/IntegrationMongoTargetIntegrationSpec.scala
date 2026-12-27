import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{Env, IntegrationMongoTarget, RunScopedDatabaseName}
import settings.{DatabasePerJvm, MongoDatabaseName, ProcessConfiguration}

class IntegrationMongoTargetIntegrationSpec extends AnyFlatSpec with Matchers {

  private val base = MongoDatabaseName("kinowo")

  "the integration prefix" should "stay the configured database unless each JVM is to have its own" in {
    IntegrationMongoTarget.prefixFor(base, DatabasePerJvm(false)) shouldBe base
  }

  it should "carry this JVM's pid when each JVM has its own, where the orphan sweep reads it back" in {
    val prefix = IntegrationMongoTarget.prefixFor(base, DatabasePerJvm(true))
    prefix.value shouldBe s"kinowo_pid${ProcessHandle.current().pid()}"
    RunScopedDatabaseName.owner(prefix.value) shouldBe Some(ProcessHandle.current().pid())
  }

  "a target resolved from the environment" should "take the per-JVM prefix when TEST_DATABASE_PER_JVM is set" in {
    def targetFrom(vars: (String, String)*) =
      IntegrationMongoTarget.from(new ProcessConfiguration(Env.of(("MONGODB_URI" -> "mongodb://127.0.0.1:1") +: vars*))).map(_.databasePrefix.value)
    targetFrom() shouldBe Some("kinowo")
    targetFrom("TEST_DATABASE_PER_JVM" -> "true") shouldBe Some(s"kinowo_pid${ProcessHandle.current().pid()}")
  }
}
