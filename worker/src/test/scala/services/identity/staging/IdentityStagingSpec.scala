package services.identity.staging

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.MutableClock

import java.time.Instant

/** The staging store: a country's clusters and beat as published, read for every country at once, each country from its
 *  own cursor — so a poll carries the clusters written since, and the keys that say which are gone. */
class IdentityStagingSpec extends AnyFlatSpec with Matchers {
  private val clock = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
  private def store() = new IdentityStaging(new InMemoryStagingDocuments)

  private def cluster(key: String) = StagedCluster(key, Seq(StagedListing("Kino Muza", s"Film $key")), 1,
    StagedTake(None, None, "NoEvidence", 0.0), modelGaps = 1, onTmdb = false,
    Seq(StagedQuestion("FamilySearch", "imdb", s"imdb|title|Film $key", StagedQuestion.NotAttempted)), 1, 0, since = clock.millis())
  private def beat(staging: Int) = StagingBeat(clock.millis(), staging, staging, 0, Map("FamilySearch" -> staging), staging)

  "A country's staging clusters" should "be its cluster entries alone: no other country's, no resolution, no beat" in {
    val at    = clock.instant()
    val index = Seq(StagingEntry("pl|c|a", "pl", "cluster", at), StagingEntry("pl|r|a", "pl", "resolved", at),
      StagingEntry("pl|beat", "pl", "beat", at), StagingEntry("uk|c|b", "uk", "cluster", at))
    IdentityStaging.clusterIdsOf(index, "pl") shouldBe Seq("pl|c|a")
    IdentityStaging.clusterIdsOf(index, "de") shouldBe Nil
  }

  /** A store Poland published clusters a and b to, and the UK cluster c. */
  private def polandAndUkPublished() = {
    val staging = store()
    staging.publish("pl", Seq(cluster("a"), cluster("b")), Nil, beat(2))
    staging.publish("uk", Seq(cluster("c")), Nil, beat(1))
    staging
  }

  "The staging store" should "hand back what a country published, every country at once, its beat included" in {
    val staging = polandAndUkPublished()

    val read = staging.read(Map.empty)
    read.map(_.country) shouldBe Seq("pl", "uk")
    read.head.changed.map(_.key).sorted shouldBe Seq("a", "b")
    read.head.keys.sorted shouldBe Seq("a", "b")
    read.head.beat.map(_.staging) shouldBe Some(2)
    read(1).changed shouldBe Seq(cluster("c"))
    staging.ofCountry("uk") shouldBe Seq(cluster("c"))
  }

  it should "carry from each country's cursor only the clusters written since, and the keys still held" in {
    val staging = polandAndUkPublished()
    val cursors = staging.read(Map.empty).flatMap(c => c.cursor.map(c.country -> _)).toMap

    clock.advanceSeconds(20)
    staging.publish("pl", Seq(cluster("d")), removed = Seq("a"), beat(2))
    val read = staging.read(cursors)
    // what was written since, and once more what was written AT the cursor: a publish's writes straddling a read
    read.head.changed.map(_.key).sorted shouldBe Seq("b", "d")
    read.head.keys.sorted shouldBe Seq("b", "d")
    read.head.cursor shouldBe Some(clock.instant())
    // nothing moved in the UK since its cursor: the cluster written AT it again, never one before it
    read(1).changed.map(_.key) shouldBe Seq("c")
    read(1).cursor shouldBe cursors.get("uk")
  }

  it should "read a take written before its explanation was kept as one without" in {
    val docs = new InMemoryStagingDocuments
    val old  = play.api.libs.json.Json.toJson(cluster("a")).as[play.api.libs.json.JsObject]
    val take = (old \ "take").as[play.api.libs.json.JsObject] - "explanation"
    docs.put(Seq(StagingDoc("pl|cluster|a", "pl", "cluster", clock.instant(), play.api.libs.json.Json.stringify(old + ("take" -> take)))))
    new IdentityStaging(docs).ofCountry("pl").map(_.take.explanation) shouldBe Seq(Nil)
  }

  it should "read nothing of a store that holds nothing" in {
    store().read(Map.empty) shouldBe Nil
    store().ofCountry("pl") shouldBe Nil
  }

  it should "keep a resolution until `keptFor` after it resolved, or after the publish when it names no time" in {
    val written = scala.collection.mutable.ListBuffer.empty[StagingDoc]
    val memory  = new InMemoryStagingDocuments
    val docs    = new StagingDocuments {
      def index(): Seq[StagingEntry]                    = memory.index()
      def bodies(ids: Seq[String]): Map[String, String] = memory.bodies(ids)
      def put(more: Seq[StagingDoc]): Unit              = { written ++= more; memory.put(more) }
      def remove(ids: Seq[String]): Unit                = memory.remove(ids)
    }
    val resolvedAt = clock.millis() - 60000
    new IdentityStaging(docs).publish("pl", Nil, Nil, beat(0),
      resolved = Seq(cluster("a").copy(resolvedAt = Some(resolvedAt)), cluster("b")), keptFor = java.time.Duration.ofHours(2))
    written.filter(_.kind == "resolved").map(d => d.id -> d.expireAt).toMap shouldBe Map(
      "pl|r|a" -> Some(Instant.ofEpochMilli(resolvedAt).plusSeconds(7200)), "pl|r|b" -> Some(clock.instant().plusSeconds(7200)))
  }

  it should "be in memory without a database" in {
    val staging = IdentityStaging.in(None)
    staging.publish("pl", Seq(cluster("a")), Nil, beat(1))
    staging.ofCountry("pl") shouldBe Seq(cluster("a"))
  }
}
