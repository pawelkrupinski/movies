package services.identity.staging

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.Duration

/** What [[IdentityStaging.publish]] files and [[IdentityStaging.ofCountry]] reads back, over the in-memory documents. */
class StagingPublishSpec extends AnyFlatSpec with Matchers {
  private val take = StagedTake(film = None, title = None, basis = "NoCandidate", confidence = 0.0)
  private def cluster(key: String, resolvedAt: Option[Long] = None) =
    StagedCluster(key = key, listings = Nil, listingCount = 0, take = take, modelGaps = 0, onTmdb = false, questions = Nil, questionCount = 0,
      attempted = 0, since = 1L, resolvedAt = resolvedAt)
  private val beat = StagingBeat(5000L, 2, 2, 1, Map.empty, 0)

  "a publish" should "file each staging cluster, resolved one and beat under its own id, and read back only the staging clusters" in {
    val documents = new InMemoryStagingDocuments
    val staging   = new IdentityStaging(documents)
    staging.publish("PL", Seq(cluster("a"), cluster("b")), Nil, beat, resolved = Seq(cluster("c", Some(4000L))), keptFor = Duration.ofMillis(100))
    (documents.index().map(_.id).toSet, staging.ofCountry("PL").map(_.key).toSet, staging.ofCountry("UK")) shouldBe
      ((Set("PL|c|a", "PL|c|b", "PL|r|c", "PL|beat"), Set("a", "b"), Nil))
  }

  "a cluster" should "be staging until it is resolved" in {
    (cluster("a").staging, cluster("a", Some(4000L)).staging) shouldBe ((true, false))
  }

  "a publish" should "remove the clusters it holds no more by their key" in {
    val documents = new InMemoryStagingDocuments
    val staging   = new IdentityStaging(documents)
    staging.publish("PL", Seq(cluster("a"), cluster("b")), Nil, beat)
    staging.publish("PL", Nil, Seq("a"), beat)
    staging.ofCountry("PL").map(_.key) shouldBe Seq("b")
  }
}
