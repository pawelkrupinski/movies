package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import testsupport.ModuleSources

import java.nio.file.{Files, Path}

/**
 * Unit specs share one JVM per module and run IN PARALLEL, so a spec that switches a JVM-wide
 * default switches it for every suite running beside it. TextNormalizationSpec once set a Turkish
 * default locale for one test: measured with a bystander thread, 739 of its 43.6 million
 * default-locale `toLowerCase` calls came back with a dotless `ı` while that test looped. A spec
 * that needs another default runs its code in a [[ChildJvm]] started with it instead.
 *
 * System properties are the same kind of global. A spec that set `KINOWO_COUNTRY` to boot one
 * country's wiring set it for every web suite beside it, and one that cleared a property it never
 * restored left the next suite reading a value nobody chose. The code under test takes a typed
 * value instead — a `Country`, a `MongoAddress`, an `Env` built over a map — which the spec
 * constructs, and only a composition root resolves that value from the process. A setting the
 * JDK itself reads is exercised in a [[ChildJvm]] started with it.
 *
 * A flight recording is the same kind of global, and a fatal one: it turns on the JDK's recorder for the whole JVM, and
 * a chunk write that recorder cannot finish aborts the process (`guarantee(successful_write)` in `JfrStorage::write`).
 * Main #3471's worker test JVM died so while ProfileEndpointSpec's real recording ran, failing every worker suite. A spec
 * records in a [[ChildJvm]]: the entry point that child runs is the one file allowed to start a recording.
 */
class JvmDefaultsLintSpec extends AnyFlatSpec with Matchers {

  private val Mutators = """\b(Locale|TimeZone)\s*\.\s*setDefault\s*\(""".r

  /** `System.setProperty` / `clearProperty` / `setProperties`, and `sys.props` written through
   *  any of its mutating forms (`+=`, `-=`, `++=`, `--=`, `update`, `put`, `remove`, `clear`,
   *  `sys.props(key) = value`). Reads are fine: they change nothing another suite sees. */
  private val PropertyMutators =
    """\bSystem\s*\.\s*(setProperty|clearProperty|setProperties)\s*\(|\bsys\s*\.\s*props\s*(\+\+?=|--?=|\.\s*(update|put|remove|clear|addOne|subtractOne)\b|\([^()]*\)\s*=(?!=))""".r

  /** A flight recording started: the worker's recorder, the JDK's `jdk.jfr.Recording` / `RecordingStream`, the recorder
   *  reached directly, or anything taken from `jdk.jfr` by import (specs' own `Recording` fakes are no recorder). */
  private val FlightRecordings =
    """\bnew\s+(?:JfrFlightRecorder|jdk\.jfr\.(?:consumer\.)?Recording(?:Stream)?)\s*\(|\bFlightRecorder\s*\.\s*getFlightRecorder\b|\bimport\s+jdk\.jfr\b""".r

  /** file → why it may start a flight recording. */
  private val FlightRecordingAllowed: Map[String, String] = Map(
    "worker/src/it/scala/modules/FlightRecorderChild.scala" ->
      "the entry point FlightRecorderIntegrationSpec runs in a ChildJvm of its own: no spec's shared JVM ever records",
  )

  private def testSources: Seq[Path] =
    ModuleSources.scalaFiles("test", "it", "page", "fixtures").filter(_.getFileName.toString != "JvmDefaultsLintSpec.scala")

  "specs" should "never change the JVM's default locale or time zone" in {
    val offenders = testSources.filter(path => Mutators.findFirstIn(Files.readString(path)).isDefined)
    withClue("run the code under that default in a ChildJvm started with it (-Duser.language=…, -Duser.timezone=…): ") {
      offenders.map(ModuleSources.named) shouldBe empty
    }
  }

  they should "never set or clear a JVM system property" in {
    val offenders = testSources.filter(path => PropertyMutators.findFirstIn(Files.readString(path)).isDefined)
    withClue("hand the code under test a typed value (a Country, a MongoAddress, an Env.of(...)) resolved from the " +
      "process only at its composition root; for a property the JDK itself reads, run the code in a ChildJvm " +
      "started with it (-Dname=value): ") {
      offenders.map(ModuleSources.named).sorted shouldBe empty
    }
  }

  they should "never start a flight recording in their shared JVM" in {
    val offenders = testSources.filter(path => FlightRecordings.findFirstIn(Files.readString(path)).isDefined)
      .map(ModuleSources.named).filterNot(FlightRecordingAllowed.contains)
    withClue("record in a ChildJvm (see FlightRecorderIntegrationSpec): a recorder write that fails aborts the whole " +
      "JVM, every suite beside the spec with it: ") {
      offenders.sorted shouldBe empty
    }
  }

  "the flight-recording allowance" should "name only files that still start one" in {
    val stale = FlightRecordingAllowed.keys.filterNot { file =>
      val path = ModuleSources.root.resolve(file)
      Files.exists(path) && FlightRecordings.findFirstIn(Files.readString(path)).isDefined
    }
    stale shouldBe empty
  }
}
