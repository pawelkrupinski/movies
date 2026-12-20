package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ListBuffer
import scala.sys.process.*

/**
 * THE COUPLING TABLES' MOVIES-ONLY CHECKS RUN IN MAIN (rv-movies, 2026-12-20). CouplingSpec held three checks the shared
 * ratchets library does not (the data registries `models.City`, `models.Country` and `PolishVenueRegistry` never exempt from
 * fan-out; the layer table placing every package; the baseline's row shape and limits); shr-J4b deleted it with the old measure
 * code and they were lost. `scripts/ci/coupling_tables.py` holds them now, and its self-test runs each over the real tree and
 * over a planted violation (red). A Python check outside the sbt test layers would run only when the tool-self-tests paths
 * change, not on a push to the tables, so Main runs it here.
 */
class CouplingTablesSpec extends AnyFlatSpec with Matchers {

  /** The command's exit code and everything it printed. */
  private def run(command: String*): (Int, String) = {
    val output = ListBuffer.empty[String]
    val exit   = Process(command).!(ProcessLogger(output += _, output += _))
    (exit, output.mkString("\n"))
  }

  "the coupling tables check" should "find the real tables clean, scanning production sources and packages" in {
    val (exit, output) = run("python3", "scripts/ci/coupling_tables.py")
    withClue(output) { exit shouldBe 0 }
    output should include regex "scanned [0-9]+ production sources, [0-9]+ packages, [0-9]+ limits"
  }

  "its self-test" should "pass: every check shown red on a planted violation" in {
    val (exit, output) = run("python3", "scripts/ci/coupling_tables_test.py")
    withClue(output) { exit shouldBe 0 }
  }
}
