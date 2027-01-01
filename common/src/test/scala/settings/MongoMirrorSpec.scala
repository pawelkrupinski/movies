package settings

import com.mongodb.ConnectionString
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.TimeUnit

/** The local prod mirror's connection: a database of its own named for the one it mirrors, opened to fail fast. */
class MongoMirrorSpec extends AnyFlatSpec with Matchers {

  private val mirror = MirrorMongoUri("mongodb://127.0.0.1:28017")

  "The mirror's client" should "give up selecting a server after the mirror timeout" in {
    MongoMirror.clientSettings(mirror).getClusterSettings.getServerSelectionTimeout(TimeUnit.MILLISECONDS) shouldBe
      MongoMirror.Timeout.toMillis
  }

  "A country's mirror connection" should "name the mirrored database and fail fast" in {
    val connection = MongoMirror.forDatabase(mirror, "kinowo_uk")
    connection.database shouldBe MongoDatabaseName("kinowo_uk_prod_mirror")
    connection.serverSelectionTimeout.map(_.value) shouldBe Some(MongoMirror.Timeout)
  }

  "A link" should "count as loopback only when every host is, bracketed IPv6 included" in {
    MongoConnectionSettings.isLoopbackLink(new ConnectionString("mongodb://[::1]:27017")) shouldBe true
    MongoConnectionSettings.isLoopbackLink(new ConnectionString("mongodb://localhost,127.0.0.2:27017")) shouldBe true
    MongoConnectionSettings.isLoopbackLink(new ConnectionString("mongodb://localhost,db.internal:27017")) shouldBe false
  }
}
