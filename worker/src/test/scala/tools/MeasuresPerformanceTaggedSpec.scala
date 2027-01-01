package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * A test case that MEASURES the JVM (heap through `tools.ThreadAllocation` / `tools.costs.AllocationMeter`, CPU through
 * `tools.costs.CpuMeter`, retained heap through `tools.costs.HeapMeter`) carries `taggedAs MeasuresPerformance`, or the
 * mutation run aborts: stryker4s's instrumentation allocates inside the code under test, so a bound written for the
 * plain build fails in stryker's initial test run, which fails the whole module's job (Code reports 52976613528:
 * `ListingKeySpec` read 694144 bytes against a bound of 630275). scripts/code_reports.py excludes the tag from the mutation
 * run (`-l tools.costs.MeasuresPerformance`); every other run keeps the tagged cases. A case that also asserts behaviour is
 * split, the behaviour left untagged: it is what kills mutants.
 *
 * A case is a flat-spec header (`it should "..." in {`, `"x" should "y" in {`) up to the next header; a meter read in
 * it, or in a helper written after it, asks the tag on that header. A file without a header (a hand-run bench) has no case.
 */
class MeasuresPerformanceTaggedSpec extends AnyFlatSpec with Matchers {
  import MeasuresPerformanceTaggedSpec.*

  "the lint" should "flag a measuring case without the tag, and no other" in {
    untaggedMeasures("""class A {
      |  it should "allocate little" in {
      |    tools.ThreadAllocation.of(work)._2 should be < 10L
      |  }
      |  "b" should "be tagged" taggedAs MeasuresPerformance in {
      |    AllocationMeter.median()(work)
      |  }
      |  it should "count" in { work shouldBe 1 }
      |}""".stripMargin) shouldBe Seq(2)
    untaggedMeasures("""object Bench { def main(args: Array[String]): Unit = tools.costs.CpuMeter.fastest()(work) }""") shouldBe empty
    untaggedMeasures("""  it should "take long" in {
      |    // CpuMeter.fastest() is the way to bound this
      |    work shouldBe 1
      |  }""".stripMargin) shouldBe empty
  }

  "every measuring test case" should "carry the MeasuresPerformance tag the mutation run excludes" in {
    val files = ScalaSourceScan.scalaFiles(ScalaSourceScan.TestRoots)
    files.size should be > 200
    val offenders = files.filterNot(p => SpellsTheShapes.exists(p.endsWith)).flatMap { path =>
      ScalaSourceScan.quoted(path, untaggedMeasures(ScalaSourceScan.codeOf(path)))
    }
    withClue("Add `taggedAs MeasuresPerformance` (tools.costs) to the case header, or split the behaviour from the measurement:\n" +
      offenders.mkString("\n") + "\n")(offenders shouldBe empty)
  }
}

object MeasuresPerformanceTaggedSpec {
  /** The lints whose own self-tests spell the shapes they look for in strings. */
  private val SpellsTheShapes = Seq("MeasuresPerformanceTaggedSpec.scala", "LoadIndependentTestsSpec.scala", "NoHandRolledAllocationMeasurementSpec.scala")
  private val Header = """(?m)^([ \t]*)(?:it|they|"[^"\n]*")[ \t]+(?:should|must|can)[ \t]+"(?:[^"\\\n]|\\.)*"[ \t]*(taggedAs[ \t]+[\w.]+[ \t]+)?in[ \t]*\{""".r
  private val Meter  = """\b(?:ThreadAllocation|AllocationMeter|CpuMeter|HeapMeter)\.""".r

  /** The 1-based lines of the case headers of `source` whose case measures and lacks the tag. A case runs from its header to the
   *  first later line closing at the header's indentation (a helper written after it is no part of it). */
  def untaggedMeasures(source: String): Seq[Int] = {
    val code = source.linesIterator.map(ScalaSourceScan.code).mkString("\n")
    Header.findAllMatchIn(code).toVector.collect {
      case header if !Option(header.group(2)).exists(_.contains("MeasuresPerformance")) &&
          Meter.findFirstIn(caseBody(code, header)).isDefined =>
        code.substring(0, header.start).count(_ == '\n') + 1
    }
  }

  private def caseBody(code: String, header: scala.util.matching.Regex.Match): String = {
    val close = ("\n" + header.group(1) + "}").r.findFirstMatchIn(code.substring(header.end))
    code.substring(header.end, close.fold(code.length)(header.end + _.start))
  }
}
