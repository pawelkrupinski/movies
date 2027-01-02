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
 * So a tagged case asserts ONLY on what a meter read: the subject of each `should` / `assert` in it (or, for `thrownBy`, the
 * code run) names a meter or a value defined from one -- `val bytes = AllocationMeter.median()(..)`, a helper that reads a
 * meter, a value of such a helper. Of `val (result, bytes) = ThreadAllocation.of(..)` only `bytes` is a reading. A count a
 * budget holds (`PerformanceBudgets.X.check(n)`) is no `should` and stays with its case.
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

  it should "flag an assertion of a tagged case that is not on a meter's reading, and no other" in {
    behaviourInTagged("""class A {
      |  private def allocated(work: => Any): Long = tools.ThreadAllocation.of(work)._2
      |  it should "be both" taggedAs MeasuresPerformance in {
      |    val (built, bytes) = tools.ThreadAllocation.of(build())
      |    built.size shouldBe 2
      |    withClue(s"$bytes bytes: ")(bytes should be < 10L)
      |    assert(built.nonEmpty)
      |    allocated(build()) should be < 10L
      |    CpuMeter.fastest()((1 to 2).foreach(_ => built.next shouldBe 3)) should be < 5.seconds
      |    val doubled = AllocationMeter.median()(build())
      |    a[TestFailedException] should be thrownBy budget.check(doubled)
      |    a[TestFailedException] should be thrownBy build()
      |    tools.costs.CpuMeter.fastest() {
      |      build()
      |    } should be < 1.second
      |  }
      |  it should "behave" in { build().size shouldBe 2 }
      |}""".stripMargin) shouldBe Seq(5, 7, 9, 12)
    behaviourInTagged("""  it should "measure" taggedAs MeasuresPerformance in {
      |    val now = AllocationMeter.once(build())
      |    now should be < 1L
      |  }""".stripMargin) shouldBe empty
  }

  "every MeasuresPerformance case" should "assert only on what a meter read" in {
    val files = ScalaSourceScan.scalaFiles(ScalaSourceScan.TestRoots)
      .filterNot(p => SpellsTheShapes.exists(p.endsWith) || p.endsWith("MeasuresPerformance.scala"))
    val tagged = files.map(p => p -> ScalaSourceScan.codeOf(p)).filter(_._2.contains("taggedAs MeasuresPerformance"))
    tagged.map((_, code) => taggedCases(code).size).sum should be > 40
    // every spelled tag is on a header the lint reads, so no tagged case escapes it
    tagged.foreach((path, code) => withClue(s"$path: ")(taggedCases(code).size shouldBe "taggedAs MeasuresPerformance".r.findAllIn(code).size))
    val offenders = tagged.flatMap((path, code) => ScalaSourceScan.quoted(path, behaviourInTagged(code)))
    withClue("A MeasuresPerformance case is left out of the mutation run: move these assertions to an untagged case:\n" +
      offenders.mkString("\n") + "\n")(offenders shouldBe empty)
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

  private val Reading    = """\b(?:ThreadAllocation|AllocationMeter|CpuMeter|HeapMeter|ThreadCpuClock)\b|\.allocatedBytes\b""".r
  private val Pair       = """^\s*(?:_root_\.)?(?:tools\.)?(?:costs\.)?(?:ThreadAllocation|AllocationMeter)\.of\b""".r
  private val Definition = """\b(?:val|var|def)\s+(\([^)]*\)|\w+)""".r
  private val Assertion  = """\b(?:should|shouldBe|shouldEqual|shouldNot|must|mustBe|mustNot)\b|\bassert(?:Result)?\s*\(""".r
  private val Literal    = "(?s)\"\"\".*?\"\"\"|\"(?:\\\\.|[^\"\\\\\n])*\"".r

  /** `source` with comments dropped and every string emptied, line numbers kept. */
  private def bare(source: String): String = Literal.replaceAllIn(source.linesIterator.map(ScalaSourceScan.code).mkString("\n"),
    found => "\"\"" + "\n" * found.matched.count(_ == '\n'))

  private def headers(code: String) = Header.findAllMatchIn(code).toVector
  private def isTagged(header: scala.util.matching.Regex.Match) = Option(header.group(2)).exists(_.contains("MeasuresPerformance"))

  /** The headers of `source`'s tagged cases. */
  def taggedCases(source: String): Seq[Int] = { val code = bare(source); headers(code).filter(isTagged).map(_.start) }

  /** The 1-based lines of the assertions in `source`'s tagged cases whose subject is no meter's reading. */
  def behaviourInTagged(source: String): Seq[Int] = {
    val code   = bare(source)
    val bodies = headers(code).map(header => (header, header.end, header.end + caseBody(code, header).length))
    bodies.collect { case (header, from, to) if isTagged(header) =>
      // what the case sees: its own definitions, and those of no case (the helpers)
      val outside = bodies.foldRight(code) { case ((_, a, b), rest) => rest.patch(a, "", b - a) }
      val names   = readings(outside + "\n" + code.substring(from, to))
      Assertion.findAllMatchIn(code.substring(from, to)).filterNot(found => onReading(subject(code, from + found.start, from + found.end), names))
        .map(found => code.substring(0, from + found.start).count(_ == '\n') + 1)
    }.flatten.distinct
  }

  private def onReading(text: String, names: Set[String]): Boolean =
    Reading.findFirstIn(text).isDefined || names.exists(name => ("(?<![\\w.])" + name + "(?!\\w)").r.findFirstIn(text).isDefined)

  /** The names `code` defines from a meter's reading, directly or through one another. */
  private def readings(code: String): Set[String] = {
    val definitions = Definition.findAllMatchIn(code).toVector.flatMap { found =>
      valueOf(code, found.end).map { value =>
        val named = """\w+""".r.findAllIn(found.group(1)).toVector
        (if Pair.findFirstIn(value).isDefined && named.sizeIs > 1 then named.takeRight(1) else named.filterNot(_ == "_")) -> value
      }
    }
    Iterator.iterate(Set.empty[String])(known => known ++ definitions.collect { case (named, value) if onReading(value, known) => named }.flatten)
      .sliding(2).collectFirst { case Seq(before, after) if before == after => after }.getOrElse(Set.empty)
  }

  private val Opening = "([{"
  private val Closing = ")]}"

  /** What is defined by the definition whose name ends at `from`: the text after its `=`, to the end of the line that
   *  closes every bracket it opened. None for a definition without one. */
  private def valueOf(code: String, from: Int): Option[String] = {
    var depth = 0
    var at    = from
    while at < code.length && !(depth == 0 && (code(at) == '\n' || code(at) == '=' && !code.startsWith("=>", at))) do {
      if Opening.contains(code(at)) then depth += 1 else if Closing.contains(code(at)) then depth -= 1
      at += 1
    }
    Option.when(at < code.length && code(at) == '=')(expression(code, at + 1))
  }

  private def expression(code: String, from: Int): String = {
    var at    = code.indexWhere(!_.isWhitespace, from) max from
    val start = at
    var depth = 0
    while at < code.length && depth >= 0 && !(depth == 0 && code(at) == '\n') do {
      if Opening.contains(code(at)) then depth += 1 else if Closing.contains(code(at)) then depth -= 1
      at += 1
    }
    code.substring(start, at)
  }

  /** What the assertion spelled at `start until end` is about: the expression before `should`, the code after
   *  `thrownBy`, or `assert`'s arguments. */
  private def subject(code: String, start: Int, end: Int): String =
    if code.substring(start, end).startsWith("assert") then ScalaSourceScan.argumentsAt(code, end - 1)
    else if expression(code, end).contains("thrownBy") then { val rest = expression(code, end); rest.substring(rest.indexOf("thrownBy") + 8) }
    else {
      var at    = start - 1
      var depth = 0
      def stops: Boolean = depth == 0 && (Opening.contains(code(at)) || code(at) == ';' || code.startsWith("=>", at - 1) ||
        code(at) == '\n' && !code.substring(at + 1, start).trim.startsWith(".") && code.substring(at + 1, start).trim.nonEmpty)
      while at > 0 && !stops do {
        if Closing.contains(code(at)) then depth += 1 else if Opening.contains(code(at)) then depth -= 1
        at -= 1
      }
      code.substring(at + 1, start)
    }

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
