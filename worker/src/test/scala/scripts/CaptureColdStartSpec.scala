package scripts

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{IdentityJudgements, ScratchDirectories, UnmatchedClusters}

import java.nio.file.Files

/** A capture's cold start ([[CaptureColdStart]]): the stage applied while its answers arrive settles on the takes the
 *  capture's replay makes with every answer there, and says what it served on the way. */
class CaptureColdStartSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private lazy val es = UnmatchedClusters.read(UnmatchedClusters.fixturePath(models.Country.all.find(_.code == "es").get))

  "A capture's cold start" should "settle on the takes the capture's replay makes with every answer present" in {
    val (settled, applies) = CaptureColdStart.settle(es)
    applies.recorded should be > 1 // answers arrived after the first apply
    UnmatchedClusters.takes(es, settled) shouldBe UnmatchedClusters.takes(es, UnmatchedClusters.replay(es))
  }

  it should "write each apply's served-none count and each unsteady listing, for the takes check to judge" in {
    val out = tempDirectory("ratchet-transient")
    new UnmatchedClustersRatchet.Run(UnmatchedClusters.Directory, IdentityJudgements.CheckedIn, out, measure = true, countries = Set("es")).writeTransient()
    val lines = Files.readAllLines(out.resolve("ratchet-transient.tsv")).toArray.toSeq.map(_.toString)
    lines.head shouldBe CaptureColdStart.Header
    val none = lines.tail.map(_.split("\t", -1)).filter(_(0) == "none")
    none.map(_(1)).toSet shouldBe Set("es")
    none.map(_(2).toInt) shouldBe none.indices.map(_ + 1) // the applies, in order
    none.map(_(3).toInt).last shouldBe 0 // the settled take serves what it settles on
  }
}
