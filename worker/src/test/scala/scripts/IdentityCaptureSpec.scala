package scripts

import tools.ScratchDirectories
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Path
import scala.jdk.CollectionConverters._
import tools.ThePoint.thePoint

/** `scripts/identity-capture.sh`'s decisions: what it reads from its arguments and the environment, what each country's
 *  JVM is handed, when a recording's corpus and tree are fetched again, and what it reports. */
class IdentityCaptureSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  import IdentityCapture._

  private val layout = Layout(Path.of("/repo"), Path.of("/repo/target/identity-capture"))

  // ── arguments ──

  "The arguments" should "default to every country, largest first, a 12 GB heap and a real run" in {
    val o = parse(Nil).toOption.get
    thePoint {
      o.countries shouldBe Seq("us", "de", "uk", "pl", "es")
      o.heap shouldBe "12g"
      o.dryRun shouldBe false
    }
  }

  they should "name countries in any order and case, and run them largest first" in {
    thePoint {
      parse(Seq("ES", "pl", "--dry-run", "--heap", "8g")).toOption.get shouldBe Options(Seq("pl", "es"), dryRun = true, heap = "8g")
    }
  }

  they should "refuse a country the corpus does not record, and an unknown flag" in {
    thePoint {
      parse(Seq("fr")).left.toOption.get should include("fr")
      parse(Seq("--fast")).left.toOption.get should include("--fast")
    }
  }

  they should "force a capture or a fill, never both" in {
    thePoint {
      parse(Seq("--capture", "pl")).toOption.get.forced shouldBe Some(Mode.Capture)
      parse(Seq("--fill")).toOption.get.forced shouldBe Some(Mode.Fill)
      parse(Nil).toOption.get.forced shouldBe None
      parse(Seq("--capture", "--fill")).isLeft shouldBe true
    }
  }

  they should "run two countries side by side unless told otherwise" in {
    thePoint {
      parse(Nil).toOption.get.parallel shouldBe 2
      parse(Seq("--parallel", "3")).toOption.get.parallel shouldBe 3
      parse(Seq("--parallel", "0")).isLeft shouldBe true
    }
  }

  // ── countries side by side ──

  "The countries side by side" should "be as many as asked, as memory holds and as there are countries" in {
    thePoint {
      budget(requested = 2, countries = 5, heap = "12g", memoryGb = 36) shouldBe Budget(parallel = 2, perHost = 2)
      budget(requested = 3, countries = 5, heap = "12g", memoryGb = 36) shouldBe Budget(parallel = 2, perHost = 2)
      budget(requested = 2, countries = 5, heap = "12g", memoryGb = 16) shouldBe Budget(parallel = 1, perHost = 4)
      budget(requested = 4, countries = 1, heap = "8g", memoryGb = 64) shouldBe Budget(parallel = 1, perHost = 4)
      budget(requested = 2, countries = 5, heap = "12g", memoryGb = 8) shouldBe Budget(parallel = 1, perHost = 4)
    }
  }

  "A heap" should "read in gigabytes, as the JVM spells it" in {
    thePoint {
      heapGigabytes("12g") shouldBe 12
      heapGigabytes("12G") shouldBe 12
      heapGigabytes("8192m") shouldBe 8
    }
  }

  /** A run over the caller's own corpus, tree and family seed — nothing fetched, nothing exported — each country's JVM
   *  answered by `jvm`: its success, what it printed, and what the run said. */
  private def runOf(countries: Seq[String], jvm: Job => Ran): (Boolean, String) = {
    val dir = tempDirectory("identity-capture-spec")
    val effects = new Effects {
      def newestRecording(): Option[String] = fail("the caller's corpus needs no lookup")
      def fetchCorpus(run: String, cc: String, layout: Layout): Long = fail("the caller's corpus is not fetched")
      def fetchTree(run: String, cc: String, layout: Layout): Long = fail("the caller's tree is not fetched")
      def exportFamilies(db: String, into: Path): Long = fail("the caller's seed needs no export")
      def run(job: Job): Ran = jvm(job)
    }
    val env = Map("KINOWO_IDENTITY_CORPUS_DIR" -> dir.toString, "KINOWO_FIXTURE_ROOT" -> dir.toString,
      "KINOWO_IDENTITY_FAMILY_SEED" -> dir.toString, "KINOWO_IDENTITY_UNMATCHED_CAPTURE" -> dir.toString)
    val lines = new tools.Collected[String]
    val ok = capture(parse(countries).toOption.get, env, Layout(dir, dir), effects, "cp", Nil, "abc", memoryGb = 64,
      out = line => { lines += line; () })
    (ok, lines.toSeq.mkString("\n"))
  }

  private def captured(cc: String, more: String*) = Ran(0, s"[full-$cc] captured 10 listings in 5 clusters" +: more)

  "The run" should "start the largest countries first and never hold more JVMs than its budget" in {
    val now = new java.util.concurrent.atomic.AtomicInteger
    val peak = new java.util.concurrent.atomic.AtomicInteger
    val started = java.util.Collections.synchronizedList(new java.util.ArrayList[String])
    val pair = new java.util.concurrent.CyclicBarrier(2)
    val (ok, said) = runOf(Seq("pl", "es", "us", "uk"), { job =>
      started.add(job.cc); peak.accumulateAndGet(now.incrementAndGet(), math.max)
      // two JVMs at once or none: each waits for a partner, which a run one at a time never sends
      pair.await(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
      now.decrementAndGet()
      captured(job.cc)
    })
    thePoint {
      ok shouldBe true
      peak.get shouldBe 2
      started.asScala.take(2).toSet shouldBe Set("us", "uk")
      said should include("2 side by side")
    }
  }

  it should "capture again while each capture reads pages the last one's clusters newly ask, up to its bound" in {
    // 2026-10-07: UK's second capture from an empty store met a new cluster whose page it read, and stopped there
    val again = "[full-uk] read 1 of 1 venue page(s) the tree lacks live — capture again to read them"
    val runs  = new java.util.concurrent.ConcurrentHashMap[String, Integer]
    val (ok, said) = runOf(Seq("uk", "us"), { job =>
      val n = runs.merge(job.cc, 1, (a, b) => a + b)
      if (job.cc == "us" || n < 3) captured(job.cc, again.replace("full-uk", s"full-${job.cc}")) else captured(job.cc)
    })
    thePoint {
      ok shouldBe true
      runs.asScala.toMap shouldBe Map("uk" -> 3, "us" -> 4)
      said should include("uk: its capture read venue pages the tree lacks — capturing once more")
      said should include("us: capture again (2)")
    }
  }

  it should "fail, naming the country, when a country's JVM fails or is killed" in {
    // 2026-10-07: Spain's JVM, hung on an IMDb body read, was killed and the run still ended well
    val (ok, said) = runOf(Seq("pl", "es", "de"), {
      case job if job.cc == "es" => Ran(143, Seq("[full-es] capture round 1: 5 open family question(s), 0 poster(s)"))
      case job if job.cc == "de" => Ran(137, captured("de").log)
      case job                   => captured(job.cc)
    })
    thePoint {
      ok shouldBe false
      said should include("FAILED: de, es")
      said should include("es: FAILED — its JVM exited 143 (killed by signal 15)")
      said should include("de: FAILED — its JVM exited 137 (killed by signal 9)")
      said should not include "pl: FAILED"
    }
  }

  // ── capture or fill ──

  private val now = Inputs("37", "abc")

  "A country" should "fill when its fixture's inputs are unchanged: the same recording, the same resolver code" in {
    thePoint {
      choose("pl", fixture = true, stamped = Some(now), current = Some(now), forced = None) shouldBe
        Choice("pl", Mode.Fill, "the fixture's decisions are current: recording 37, resolver code abc")
    }
  }

  it should "capture when it has no fixture yet" in {
    thePoint {
      choose("pl", fixture = false, stamped = None, current = Some(now), forced = None).mode shouldBe Mode.Capture
    }
  }

  it should "capture when the fixture's inputs were never stamped" in {
    thePoint {
      choose("pl", fixture = true, stamped = None, current = Some(now), forced = None) shouldBe
        Choice("pl", Mode.Capture, "pl.inputs is missing: the fixture's inputs are unknown")
    }
  }

  it should "capture when a newer recording moved the corpus" in {
    thePoint {
      choose("pl", fixture = true, stamped = Some(Inputs("36", "abc")), current = Some(now), forced = None) shouldBe
        Choice("pl", Mode.Capture, "the corpus moved: captured from recording 36, now 37")
    }
  }

  it should "capture when the code deciding the model's decisions changed" in {
    thePoint {
      choose("pl", fixture = true, stamped = Some(Inputs("37", "old")), current = Some(now), forced = None) shouldBe
        Choice("pl", Mode.Capture, "the resolver's code changed since the capture (old → abc)")
    }
  }

  it should "capture when no recording is at hand to compare with" in {
    thePoint {
      choose("pl", fixture = true, stamped = Some(now), current = None, forced = None).mode shouldBe Mode.Capture
    }
  }

  it should "do what it was told, and refuse to fill a fixture that is not there" in {
    thePoint {
      choose("pl", fixture = true, stamped = Some(now), current = Some(now), forced = Some(Mode.Capture)) shouldBe
        Choice("pl", Mode.Capture, "--capture given")
      choose("pl", fixture = true, stamped = None, current = Some(now), forced = Some(Mode.Fill)) shouldBe
        Choice("pl", Mode.Fill, "--fill given")
      an[IllegalArgumentException] should be thrownBy choose("pl", fixture = false, stamped = None, current = Some(now), forced = Some(Mode.Fill))
    }
  }

  "A fixture's inputs" should "round-trip through their stamp file" in {
    thePoint {
      Inputs.parse(Inputs("37", "abc").render) shouldBe Some(Inputs("37", "abc"))
      Inputs.parse("garbage") shouldBe None
    }
  }

  "The code deciding the model's decisions" should "be the resolver and what feeds it, never the agreement stage" in {
    thePoint {
      isDecisionInput("identity/src/main/scala/services/identity/IdentityResolver.scala") shouldBe true
      isDecisionInput("identity/src/main/resources/identity-weights.json") shouldBe true
      isDecisionInput("common/src/main/scala/services/titles/rules/ExtraTitleRules.scala") shouldBe true
      isDecisionInput("common/src/main/resources/title-rules.tsv") shouldBe true
      isDecisionInput("worker/src/it/scala/IdentityShadow.scala") shouldBe true
      isDecisionInput("identity/src/main/scala/services/identity/agreement/AgreementStage.scala") shouldBe false
      isDecisionInput("web/src/main/scala/controllers/MovieController.scala") shouldBe false
    }
  }

  "A fill" should "hand its tool the country, the fixture to fill, and where its live answers come from and are kept" in {
    thePoint {
      fillArguments("de", Map("KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY" -> "k", FamilyUri -> "mongodb://prod"), layout) shouldBe Seq("de",
        "--capture", "/repo/test/resources/fixtures/identity-unmatched",
        "--agreement-cache", "/repo/target/identity-capture/agreement-cache",
        "--poster-cache", "/repo/target/identity-capture/posters")
    }
  }

  // ── the environment each country's JVM is handed ──

  "A country's capture" should "be handed every directory it reads or writes, each the layout's where the caller named none" in {
    thePoint {
      captureArguments("uk", Map.empty, layout) shouldBe Seq("uk",
        "--out", "/repo/test/resources/fixtures/identity-unmatched",
        "--corpus-dir", "/repo/target/identity-capture/corpus",
        "--fixtures", "/repo/target/identity-capture/trees/test/resources/fixtures",
        "--agreement-cache", "/repo/target/identity-capture/agreement-cache",
        "--family-seed", "/repo/target/identity-capture/families",
        "--poster-cache", "/repo/target/identity-capture/posters")
      captureArguments("pl", Map("KINOWO_IDENTITY_CORPUS_DIR" -> "/mine"), layout).sliding(2).toSeq should contain(Seq("--corpus-dir", "/mine"))
    }
  }

  "A country's environment" should "give the country its own Mongo database, the TMDB key off its command line" in {
    thePoint {
      environment("uk", Mode.Capture, Map("KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY" -> "k"), perHost = 2) shouldBe Map(
        "KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY" -> "k",
        "MONGODB_URI"                       -> "mongodb://127.0.0.1:28017/?directConnection=true",
        "MONGODB_DB"                        -> "kinowo_capture_uk",
        "KINOWO_IDENTITY_LIVE_PER_HOST"     -> "2")
    }
  }

  it should "keep the caller's Mongo, and never hand the family export's prod URI to the capture" in {
    val env = environment("pl", Mode.Capture, Map("MONGODB_URI" -> "mongodb://127.0.0.1:27017/", FamilyUri -> "mongodb://prod",
      "KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY" -> "k"), perHost = 4)
    thePoint {
      env("MONGODB_URI") shouldBe "mongodb://127.0.0.1:27017/"
      env.values.toSeq should not contain "mongodb://prod"
    }
  }

  it should "hand a fill no Mongo: it seeds none, so the run never dials one to drop its databases" in {
    thePoint {
      environment("uk", Mode.Fill, Map("MONGODB_URI" -> "mongodb://127.0.0.1:27017/", "KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY" -> "k"),
        perHost = 2) shouldBe Map("KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY" -> "k", "KINOWO_IDENTITY_LIVE_PER_HOST" -> "2")
    }
  }

  "The recording's inputs" should "be fetched only where the caller named no directory of their own" in {
    thePoint {
      managedCorpus(Map.empty) shouldBe true
      managedCorpus(Map("KINOWO_IDENTITY_CORPUS_DIR" -> "/mine")) shouldBe false
      managedTree(Map.empty) shouldBe true
      managedTree(Map("KINOWO_FIXTURE_ROOT" -> "/mine")) shouldBe false
    }
  }

  // ── artefact currency ──

  "The newest recording" should "be the run scripts/identity-capture.sh found and handed over, none when it found none" in {
    val repo = tempDirectory("identity-capture-spec")
    thePoint {
      new Live(repo, Map(NewestRecordingVariable -> " 37407719592\n")).newestRecording() shouldBe Some("37407719592")
      new Live(repo, Map(NewestRecordingVariable -> "")).newestRecording() shouldBe None
      new Live(repo, Map.empty).newestRecording() shouldBe None
      // main hands Live only the Variables it names: without this one every capture read "not looked up" and
      // failed for want of a recording (Identity capture run 3221, 2026-10-27).
      Variables should contain(NewestRecordingVariable)
    }
  }

  "A country's recording" should "be fetched when nothing is there yet" in {
    thePoint {
      currency(present = None, newest = Some("37")) shouldBe Fetch("37", "nothing downloaded yet")
    }
  }

  it should "be kept when it is the newest successful recording's" in {
    thePoint {
      currency(present = Some("37"), newest = Some("37")) shouldBe Keep("37", "already the newest recording's (run 37)")
    }
  }

  it should "be fetched again when a newer recording succeeded" in {
    thePoint {
      currency(present = Some("36"), newest = Some("37")) shouldBe Fetch("37", "run 36 is older than the newest recording, 37")
    }
  }

  it should "be kept, said so, when the newest recording was not looked up" in {
    thePoint {
      currency(present = Some("36"), newest = None) shouldBe Keep("36", "the newest recording was not looked up")
      currency(present = None, newest = None) shouldBe Missing("no recording downloaded, and the newest was not looked up")
    }
  }

  // ── the child JVM ──

  "A country's JVM" should "take sbt's own options with the capture's heap in place of sbt's" in {
    thePoint {
      jvmOptions(Seq("# a comment", "-Xmx4g", "", "-XX:+ExitOnOutOfMemoryError", "-Djava.awt.headless=true"), "12g") shouldBe
        Seq("-Xmx12g", "-XX:+ExitOnOutOfMemoryError", "-Djava.awt.headless=true")
    }
  }

  it should "run the capture tool and the fill tool, never a spec, and fail on their exit alone" in {
    val commands = java.util.Collections.synchronizedList(new java.util.ArrayList[Seq[String]])
    val (ok, said) = runOf(Seq("pl", "de"), { job =>
      commands.add(job.command)
      // a tool's exit is its verdict: a capture printed in full does not stand when it exited 1
      if (job.cc == "de") Ran(1, captured("de").log :+ "[full-de] FAILED: the capture replays asking what it never answered") else captured(job.cc)
    })
    thePoint {
      commands.asScala.map(_.dropWhile(_ != "cp").drop(1).take(2)).toSet shouldBe Set(Seq(CaptureTool, "de"), Seq(CaptureTool, "pl"))
      commands.asScala.flatten should not contain "org.scalatest.tools.Runner"
      ok shouldBe false
      said should include("de: FAILED — its JVM exited 1")
      // the JVM's own verdict, in the run's output: CI keeps the log only in an artifact
      said should include("  [full-de] FAILED: the capture replays asking what it never answered")
      failure(Ran(0, Nil)) shouldBe None
    }
  }

  it should "echo a failed JVM's verdict, else its last lines" in {
    thePoint {
      failureLines(Seq("compiling", "[full-uk] FAILED: no corpus", "bye")) shouldBe Seq("[full-uk] FAILED: no corpus")
      failureLines(Seq("a", "java.lang.OutOfMemoryError: Java heap space")) shouldBe Seq("java.lang.OutOfMemoryError: Java heap space")
      failureLines((1 to 20).map(_.toString), most = 3) shouldBe Seq("18", "19", "20")
    }
  }

  it should "report the listings it captured" in {
    thePoint {
      capturedListings(Seq("[full-de] captured 1234 listings in 900 clusters; 5 queries")) shouldBe Some(1234)
      capturedListings(Seq("nothing")) shouldBe None
    }
  }

  // ── the report ──

  "The report" should "list every phase with its time and throughput, and the total" in {
    val text = report(Seq(Phase("download pl", 10.0, Some(200.0 -> "MB")), Phase("capture pl", 120.0, Some(600.0 -> "listings"))), wall = 130.0)
    thePoint {
      text should include("download pl")
      text should include("20.0 MB/s")
      text should include("5.0 listings/s")
      text should include("total")
      text should include("2m10s")
    }
  }
}
