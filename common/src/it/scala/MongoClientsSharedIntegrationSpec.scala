package tools

import com.mongodb.{ConnectionString, MongoClientSettings}
import org.mongodb.scala.{Document, SingleObservableFuture}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A shared client is dialled and authenticated before it is handed out, so the caller's first read finds a live pool. */
class MongoClientsSharedIntegrationSpec extends AnyFlatSpec with Matchers with IntegrationMongoSuite {

  "a shared client" should "answer a command as soon as it is handed out" in {
    val client = MongoClients.shared(MongoClientSettings.builder().applyConnectionString(new ConnectionString(mongoTarget.uri.value))
      .codecRegistry(org.mongodb.scala.MongoClient.DEFAULT_CODEC_REGISTRY).build())
    try {
      val reply = scala.concurrent.Await.result(client.getDatabase("admin").runCommand(Document("ping" -> 1)).toFuture(), SpecTimeouts.Io)
      reply("ok").asNumber.doubleValue shouldBe 1.0
    } finally client.close()
  }
}
