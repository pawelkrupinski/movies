package deploy

import java.nio.file.Files

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import tools.ScratchDirectories

import scala.sys.process.Process

/** The weekly exemption report (`.github/workflows/coupling-exemptions.yml`; the owner, 2026-11-19: agent exemptions
 *  "reported weekly"). The week's new rows reach the run's summary, and when there are any, one owner-assigned issue
 *  (report-scheduled-run's `alert`). A week with none raises no alert, so the next clean run closes that issue. The
 *  same report lists the week's `Fix-Replay: none` exemptions (the owner, 2026-11-20: a gate red's fix that agentctl
 *  ran no replay of, "listed in the owner's weekly report like exemptions"). The list step's script runs here with
 *  `scripts/design-rules/weekly_exceptions.py` and `scripts/ci/fix_replay_exemptions.py` stubbed to print what the real
 *  ones print. And
 *  it names the STALE exemptions (the owner, 2026-11-20): the slack step's `sbt couplingExemptionSlack`, stubbed here,
 *  lists every `class` row whose suggested cut would bring its class within the fan-out limit, and any raises the issue.
 *  The one list also carries the week's `Design:` trailers (the owner, 2026-11-30), each with its reason and rows. */
class CouplingExemptionsWorkflowSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  private lazy val workflow = RepoFile.read(".github/workflows/coupling-exemptions.yml")
  private lazy val list     = RepoFile.stepScript(workflow, "List the week's exceptions")
  private lazy val slack    = RepoFile.stepScript(workflow, "Read every class exemption's slack")
  private lazy val standing = RepoFile.stepScript(workflow, "List the standing kept exceptions (monthly)")

  private val Standing =
    """# Standing kept exceptions (on origin/main)
      |
      |## Mixed methods and clock-read call chains kept as exceptions (scala-mixed-exceptions.tsv): 1
      |- worker/a/B.scala:B.run (added 2026-12-03): retry loop: each attempt's own outcome decides the next wait
      |""".stripMargin

  /** The monthly step run against a stub `weekly_exceptions.py --standing` and the event `event`: (exit, summary, outputs). */
  private def runStanding(report: String, event: String): (Int, String, String) = {
    val dir  = tempDirectory("coupling-standing")
    val stub = dir.resolve("scripts/design-rules/weekly_exceptions.py")
    Files.createDirectories(stub.getParent)
    Files.writeString(dir.resolve("report.md"), report)
    Files.writeString(stub, "#!/usr/bin/env bash\n[ \"$*\" = '--standing' ] || exit 9\ncat \"$(dirname \"$0\")/../../report.md\"\n")
    stub.toFile.setExecutable(true)
    val (summary, output) = emptyStepFiles(dir)
    val exit = Process(Seq("bash", "-e", "-o", "pipefail", "-c", standing), dir.toFile, "RUNNER_TEMP" -> dir.toString,
      "GITHUB_STEP_SUMMARY" -> summary.toString, "GITHUB_OUTPUT" -> output.toString, "GITHUB_EVENT_NAME" -> event).!
    (exit, Files.readString(summary), Files.readString(output))
  }

  private val Slack =
    """# Exemption slack
      |
      |Every `class` exemption row: 1 of 2 would come within the limit (9): `Asker` 12 -> 9.
      |
      |## `services.identityadapters.Asker`: 12 -> 9 (within the limit: the exemption may be stale)
      |
      |## `services.movies.Repository`: 20 -> 18
      |""".stripMargin

  /** The slack step run against a stub sbt writing `report` to the task's out path: (its exit, the summary, the outputs). */
  private def runSlack(report: String): (Int, String, String) = {
    val dir  = tempDirectory("coupling-slack")
    val bin  = Files.createDirectories(dir.resolve("bin"))
    Files.writeString(dir.resolve("slack-report.md"), report)
    val sbt  = bin.resolve("sbt")
    Files.writeString(sbt, "#!/usr/bin/env bash\nset -- $1\n[ \"$1\" = couplingExemptionSlack ] || exit 9\ncp \"$(dirname \"$0\")/../slack-report.md\" \"$2\"\n")
    sbt.toFile.setExecutable(true)
    val (summary, output) = emptyStepFiles(dir)
    // the stub first on the step's PATH, set by the shell itself
    val exit = Process(Seq("bash", "-e", "-o", "pipefail", "-c", s"PATH=\"$bin:$$PATH\"\n$slack"), dir.toFile,
      "RUNNER_TEMP" -> dir.toString, "GITHUB_STEP_SUMMARY" -> summary.toString, "GITHUB_OUTPUT" -> output.toString).!
    (exit, Files.readString(summary), Files.readString(output))
  }

  private val Listed =
    """# Exception rows and Design: trailers since 7d (on origin/main)
      |
      |- 2026-11-19 abc123def Clustering exempt
      |  Coupling: exempt Clustering — pipeline stage: clusters a family's members
      |  + coupling-exemptions.tsv: class	services.identity.Clustering	2026-11-19	pipeline stage: clusters a family's members	exempt
      |- 2026-11-30 0a1b2c3d4 prod_tunnel: a lock per port
      |  Design: seams/tool_locks.py is the cross-process lock adapter
      |  + design-rules.tsv: adapter	py	scripts/lib/seams/tool_locks.py	files
      |""".stripMargin
  private val NoneListed =
    """# Exception rows and Design: trailers since 7d (on origin/main)
      |
      |No exception rows added and no `Design:` trailers.
      |""".stripMargin

  private val NonesListed =
    """# Fix-Replay exemptions since 7d (on origin/main)
      |
      |- 2026-11-20 0a1b2c3d4 Fixes-Red: 2600: the hosted runner lost its disk mid-job (infra); no code path replays it
      |  commit: web: the fix
      |""".stripMargin
  private val NoNones =
    """# Fix-Replay exemptions since 7d (on origin/main)
      |
      |No `Fix-Replay: none` exemptions.
      |""".stripMargin

  /** The list step run against stub reports printing `report` and `nones`: (its exit, the summary, the outputs). */
  private def runList(report: String, nones: String = NoNones): (Int, String, String) = {
    val dir  = tempDirectory("coupling-exemptions")
    val stub = dir.resolve("scripts/design-rules/weekly_exceptions.py")
    val replays = dir.resolve("scripts/ci/fix_replay_exemptions.py")
    Files.createDirectories(replays.getParent)
    Files.createDirectories(stub.getParent)
    Files.writeString(dir.resolve("report.md"), report)
    Files.writeString(dir.resolve("nones.md"), nones)
    Files.writeString(stub, "#!/usr/bin/env bash\n[ \"$*\" = '--since 7d' ] || exit 9\ncat \"$(dirname \"$0\")/../../report.md\"\n")
    Files.writeString(replays, "#!/usr/bin/env bash\n[ \"$*\" = '--since 7d' ] || exit 9\ncat \"$(dirname \"$0\")/../../nones.md\"\n")
    Seq(stub, replays).foreach(_.toFile.setExecutable(true))
    val (summary, output) = emptyStepFiles(dir)
    val exit = Process(Seq("bash", "-e", "-o", "pipefail", "-c", list), dir.toFile,
      "RUNNER_TEMP" -> dir.toString, "GITHUB_STEP_SUMMARY" -> summary.toString, "GITHUB_OUTPUT" -> output.toString).!
    (exit, Files.readString(summary), Files.readString(output))
  }

  /** The step's summary and output files, created empty under `dir`. */
  private def emptyStepFiles(dir: java.nio.file.Path): (java.nio.file.Path, java.nio.file.Path) = {
    val (summary, output) = (dir.resolve("summary.md"), dir.resolve("output"))
    Seq(summary, output).foreach(Files.writeString(_, ""))
    (summary, output)
  }

  "the list step" should "run the weekly report and put it in the run's summary" in {
    val (exit, summary, _) = runList(Listed)
    exit shouldBe 0
    summary should include("services.identity.Clustering")
    summary should include("  Design: seams/tool_locks.py is the cross-process lock adapter")
  }

  it should "say how many commits add exception rows or a Design: trailer, for the issue" in {
    val (_, _, output) = runList(Listed)
    output should startWith("found=2 commit(s) adding exception rows or a Design: trailer and 0 Fix-Replay: none exemption(s) this week")
  }

  it should "list the week's Fix-Replay: none exemptions in the summary and raise the issue for them alone" in {
    val (exit, summary, output) = runList(NoneListed, NonesListed)
    exit shouldBe 0
    summary should include("Fixes-Red: 2600: the hosted runner lost its disk mid-job (infra)")
    output should startWith("found=0 commit(s) adding exception rows or a Design: trailer and 1 Fix-Replay: none exemption(s) this week")
  }

  it should "find nothing in a week with no new rows, and still pass" in {
    val (exit, summary, output) = runList(NoneListed)
    exit shouldBe 0
    summary should include("No exception rows added and no `Design:` trailers.")
    summary should include("No `Fix-Replay: none` exemptions.")
    output shouldBe ""
  }

  "the monthly standing step" should "list every kept row in the summary and count them for the issue on a manual run" in {
    val (exit, summary, output) = runStanding(Standing, "workflow_dispatch")
    exit shouldBe 0
    summary should include("B.run (added 2026-12-03): retry loop")
    output should startWith("kept=1 mixed method(s) or clock-read call chain(s) kept as exceptions")
  }

  it should "find nothing when no row is kept" in {
    val (exit, _, output) = runStanding("# Standing kept exceptions (on origin/main)\n\n- none\n", "workflow_dispatch")
    exit shouldBe 0
    output shouldBe ""
  }

  "the slack step" should "put every class exemption's slack in the summary and count the stale ones for the issue" in {
    val (exit, summary, output) = runSlack(Slack)
    exit shouldBe 0
    summary should include("## `services.movies.Repository`: 20 -> 18")
    output should startWith("stale=1 class exemption(s) whose suggested cut would bring the class within the fan-out limit")
  }

  it should "find nothing stale when no class would come within the limit, and still pass" in {
    val (exit, _, output) = runSlack(Slack.linesIterator.filterNot(_.contains("may be stale")).mkString("\n"))
    exit shouldBe 0
    output shouldBe ""
  }

  "the families step" should "name the frozen families of implementations to review, from the baseline, as the job's output" in {
    val exemptions = RepoFile.jobs(RepoFile.withoutComments(workflow))("exemptions")
    exemptions should include("families: ${{ steps.families.outputs.families }}")
    exemptions should include("scripts/design-rules/weekly_exceptions.py --families")
  }

  "the report job" should "raise the owner's issue exactly when the list found rows or a Design: trailer, a family to review, or the slack a stale exemption" in {
    val report = RepoFile.jobs(RepoFile.withoutComments(workflow))("report")
    report should include("needs: [exemptions, slack]")
    report should include("alert: ${{ needs.exemptions.outputs.found != '' || needs.exemptions.outputs.kept != '' || needs.exemptions.outputs.families != '' || needs.slack.outputs.stale != '' }}")
    report should include("found: ${{ needs.exemptions.outputs.found }} ${{ needs.exemptions.outputs.kept }} ${{ needs.exemptions.outputs.families }} ${{ needs.slack.outputs.stale }}")
    report should include("uses: ./.github/actions/report-scheduled-run")
  }
}
