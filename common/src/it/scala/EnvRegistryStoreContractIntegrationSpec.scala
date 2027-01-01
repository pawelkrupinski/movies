package integration

import org.mongodb.scala.SingleObservableFuture
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.config.{EnvRegistryStore, InMemoryEnvRegistryStore, MongoEnvRegistryStore, RegisteredKnob}
import tools.Env

/** One contract, held by the knobs' in-memory twin and by the Mongo store: an app's publish replaces its own
 *  slice (a key no longer read disappears), an unchanged publish is answered written, and other apps' slices stay. */
class EnvRegistryStoreContractIntegrationSpec extends AnyFlatSpec with Matchers with tools.IsolatedDatabaseSuite {

  protected def databasePurpose: String = "env-registry"

  private val knobA = RegisteredKnob("worker", "KINOWO_A", Env.Kind.Int, Some("1"), Some("1"))
  private val knobB = RegisteredKnob("worker", "KINOWO_B", Env.Kind.Str, None, Some("on"))
  private val webKnob = RegisteredKnob("web", "KINOWO_W", Env.Kind.Long, Some("60"), None)

  private def behaves(name: String, newStore: () => EnvRegistryStore): Unit = {
    s"the $name registry" should "list what every app published" in {
      val store = newStore()
      store.publish("worker", Seq(knobA, knobB)) shouldBe true
      store.publish("web", Seq(webKnob)) shouldBe true
      store.all().toSet shouldBe Set(knobA, knobB, webKnob)
    }

    it should "replace an app's slice on publish, dropping a key no longer read and keeping other apps" in {
      val store = newStore()
      store.publish("worker", Seq(knobA, knobB))
      store.publish("web", Seq(webKnob))
      val changedA = knobA.copy(current = Some("2"))
      store.publish("worker", Seq(changedA)) shouldBe true
      store.publish("worker", Seq(changedA)) shouldBe true   // unchanged: nothing to write, still written
      store.all().toSet shouldBe Set(changedA, webKnob)
    }
  }

  behaves("in-memory", () => new InMemoryEnvRegistryStore)
  // One collection per run of the suite's database: each Mongo store starts from the emptied collection.
  behaves("Mongo", () => {
    await(isolated.database.getCollection("env_registry").drop().toFuture())
    new MongoEnvRegistryStore(Some(isolated.database))
  })
}
