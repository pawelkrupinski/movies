package services.config

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.Env

class EnvConfigServiceSpec extends AnyFlatSpec with Matchers {

  private def service(
    app: String,
    overrides: EnvOverrideStore,
    registry: EnvRegistryStore,
    env: Env = Env.of()
  ) = new EnvConfigService(app, overrides, registry, env, threadPools = tools.ThreadPools.Unmanaged)

  /** An Env over `vars` that has already read `longKnobs` (so they sit in its registry). */
  private def envHaving(longKnobs: Seq[String], vars: (String, String)*): Env = {
    val env = Env.of(vars*)
    longKnobs.foreach(env.positiveLong(_, 5L))
    env
  }

  "publishTick" should "publish this app's non-secret knobs with their current values, dropping secrets" in {
    val registry = new InMemoryEnvRegistryStore
    val env = envHaving(Seq("KINOWO_A", "KINOWO_B"), "KINOWO_A" -> "5", "KINOWO_B" -> "9", "ZYTE_API_KEY" -> "secret")
    env.get("ZYTE_API_KEY")
    val svc = service("worker", new InMemoryEnvOverrideStore, registry, env)
    svc.publishTick()
    val keys = registry.all().map(_.key).toSet
    keys shouldBe Set("KINOWO_A", "KINOWO_B")             // ZYTE_API_KEY excluded
    registry.all().find(_.key == "KINOWO_A").flatMap(_.current) shouldBe Some("5")
  }

  it should "replace the prior publish so a key no longer read disappears" in {
    val registry = new InMemoryEnvRegistryStore
    service("worker", new InMemoryEnvOverrideStore, registry, envHaving(Seq("KINOWO_OLD", "KINOWO_KEEP"))).publishTick()
    service("worker", new InMemoryEnvOverrideStore, registry, envHaving(Seq("KINOWO_KEEP"))).publishTick()
    registry.all().map(_.key).toSet shouldBe Set("KINOWO_KEEP")
  }

  // The service publishes the knobs of the Env it was HANDED — not some
  // process-wide registry another wiring (or spec) has been reading into.
  it should "publish only the knobs its own Env has read" in {
    val registry = new InMemoryEnvRegistryStore
    envHaving(Seq("KINOWO_ELSEWHERE"))
    service("worker", new InMemoryEnvOverrideStore, registry, envHaving(Seq("KINOWO_MINE"))).publishTick()
    registry.all().map(_.key).toSet shouldBe Set("KINOWO_MINE")
  }

  // Boot order (CLAUDE.md, "No IO at construction"): building the Mongo store reads nothing; start() reads the overrides
  // before it installs them, so an Env read right after the boot step sees a stored flip.
  "start" should "read the stored overrides before it installs them, and building the store reads none" in {
    val reads = new java.util.concurrent.atomic.AtomicInteger
    val documents = new OverrideDocuments {
      def readAll(): scala.util.Try[Map[String, String]] = { reads.incrementAndGet(); scala.util.Success(Map("KINOWO_FLIPPED" -> "9")) }
      def put(key: String, value: String): scala.util.Try[Unit] = scala.util.Success(())
      def remove(key: String): scala.util.Try[Unit] = scala.util.Success(())
    }
    val overrides = new MongoEnvOverrideStore(Seq(documents))
    reads.get shouldBe 0
    val env = Env.of("KINOWO_FLIPPED" -> "1")
    val svc = new EnvConfigService("worker", overrides, new InMemoryEnvRegistryStore, env, tickInterval = settings.ConfigRefreshInterval(scala.concurrent.duration.Duration(1, "hour")),
      threadPools = tools.ThreadPools.Unmanaged)
    try {
      svc.start()
      env.positiveInt("KINOWO_FLIPPED", 3) shouldBe 9
      reads.get should be >= 1
    } finally svc.stop()
  }

  it should "install the override store into its own Env and no other" in {
    val overrides = new InMemoryEnvOverrideStore
    overrides.set("KINOWO_FLIPPED", "9")
    val mine  = Env.of("KINOWO_FLIPPED" -> "1")
    val other = Env.of("KINOWO_FLIPPED" -> "1")
    val svc = service("worker", overrides, new InMemoryEnvRegistryStore, mine)
    try {
      svc.start()
      mine.positiveInt("KINOWO_FLIPPED", 3)  shouldBe 9
      other.positiveInt("KINOWO_FLIPPED", 3) shouldBe 1
    } finally svc.stop()
  }

  // Both stores swallowed their Mongo failures, so a tick that could neither read the overrides nor publish the knobs
  // completed env-config-publish all the same: flips stopped arriving with no stale alert to say so.
  "publishTick" should "not complete its tick when the stores could not be read or written" in {
    val unreachable = org.mongodb.scala.MongoClient("mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200&connectTimeoutMS=200")
    try {
      val db    = Some(unreachable.getDatabase("unreachable"))
      val ticks = new tools.RecordingTickRecorder
      def tick(svc: EnvConfigService): Unit = tools.ScheduledTick.recorded("env-config-publish",
        scala.concurrent.duration.Duration(30, "seconds"), play.api.Logger(getClass), ticks)(svc.publishTick())
      tick(service("worker", new MongoEnvOverrideStore(db), new InMemoryEnvRegistryStore))
      tick(service("worker", new InMemoryEnvOverrideStore, new MongoEnvRegistryStore(db), envHaving(Seq("KINOWO_MINE"))))
      ticks.completedRuns shouldBe empty
      tick(service("worker", new InMemoryEnvOverrideStore, new InMemoryEnvRegistryStore))
      ticks.completedRuns should have size 1
    } finally unreachable.close()
  }
}
