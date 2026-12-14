package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * A hung CI row is cut at a bound set from what the rows really take, not at the runner's default 360 minutes.
 *
 * Measured over every Main and branch-CI run to 2026-10-26: the longest GREEN ci.yml row
 * took 31 min (`test (worker-identity)`, 1857 s; p99 of every row under 21 min), while a hung `integration-test (rest)`
 * held its runner 59 min before failing. And `identity-run`'s longest green job ran 162 min (run 965, a five-country
 * command whose own step took 9515 s), so its bound stays above that rather than at the ~45 min its mean (10 min)
 * suggested: a bound below a legitimate run is a red run nobody caused.
 *
 * The rule ablation's `ablate` row (identity-rule-ablation.yml): its longest green ablation step took 1416 s (run 560)
 * and its longest green job 1699 s (run 525), against a 30-minute job bound -- so Identity rule ablation #2376, under a
 * loaded runner, was cut at 1613 s into the step. And a JOB timeout cancels the `if: always()` upload of the row's
 * state too, so the round it resolved was lost with its log. So the step carries its own bound (bounded-step.sh), above
 * its longest green run, and the job's leaves the layout before it and the reap and upload after it room to run.
 */
class CiRowTimeoutSpec extends AnyFlatSpec with Matchers {

  private def timeoutOf(block: String): Option[Int] =
    RepoFile.withoutComments(block).linesIterator.map(_.trim).collectFirst {
      case s"timeout-minutes: $n" => n.takeWhile(_.isDigit).toInt
    }

  private val LongestGreenRowMinutes         = 31
  private val LongestGreenIdentityRunMinutes = 162
  private val LongestGreenAblationStepMinutes = 24
  /** The ablate row's steps before and after its ablation: the layout took up to 472 s (run 335), setup, Mongo, the
   *  reap and the upload a few minutes more. */
  private val AblationRowOverheadMinutes = 10

  "every ci.yml row" should "carry a timeout above its longest green run and well under the 360-minute default" in {
    // Not rows: scope plans them in seconds, and deps resolves a changed build once before them (its own bound).
    val jobs = RepoFile.jobs(RepoFile.read(".github/workflows/ci.yml")) - "scope" - "deps"
    jobs should not be empty
    jobs.foreach { case (job, block) =>
      withClue(s"$job: ") {
        val t = timeoutOf(block).getOrElse(fail(s"$job has no timeout-minutes"))
        t should be > LongestGreenRowMinutes + 5
        t should be <= 45
      }
    }
  }

  private lazy val identityRun = RepoFile.jobs(RepoFile.read(".github/workflows/identity-run.yml"))("run")
  private def beforeSteps(job: String) = job.linesIterator.takeWhile(!_.trim.startsWith("steps:")).mkString("\n")
  /** The longest green no-recording run (scripts/ci-sbt's measure lane: testUnit, fail-before proofs): job 39.1 min, its
   *  command step 38 min, p95 30.6, of the last 40 green runs (gh run list / view, 2026-12-07). */
  private val LongestGreenMeasureStepMinutes = 38
  private val CiSbtCommandBoundMinutes       = 60

  /** `timeout-minutes: ${{ needs.plan.outputs.recording == '' && A || B }}` read as (A, B): A for a run with no recording
   *  (scripts/ci-sbt's), B for a replay sweep over one. */
  private def bounds(timeout: String): (Int, Int) = timeout.trim match {
    case s"$${{ needs.plan.outputs.recording == '' && $a || $b }}" => (a.trim.toInt, b.trim.toInt)
    case other                                                      => fail(s"`$other` is not `$${{ needs.plan.outputs.recording == '' && A || B }}`")
  }

  private def jobTimeout(job: String): String =
    RepoFile.withoutComments(beforeSteps(job)).linesIterator.map(_.trim).collectFirst { case s"timeout-minutes: $t" => t }
      .getOrElse(fail("identity-run's run job has no timeout-minutes"))

  "identity-run's run job" should "be cut well before 600 minutes, but never before a legitimate run ends" in {
    val (measure, recording) = bounds(jobTimeout(identityRun))
    recording should be >= LongestGreenIdentityRunMinutes * 6 / 5
    recording should be <= 240
    withClue("a run with no recording is ci-sbt's measure lane, which two hung runs held for 1-2 h: ") {
      measure should be >= CiSbtCommandBoundMinutes + 10
      measure should be <= 90
    }
  }

  "identity-run's command step" should "carry its own bound, run bounded and be reaped, so a hung sbt is cut and its log uploaded" in {
    val steps = WorkflowText.steps(identityRun)
    val step  = steps.find(_.get("name").contains("Run the command")).getOrElse(fail("no `Run the command` step"))
    val (measure, recording) = bounds(step.getOrElse("timeout-minutes", fail("the command step has no timeout-minutes of its own: the job's cancels the log upload")))
    measure shouldBe CiSbtCommandBoundMinutes
    measure should be >= LongestGreenMeasureStepMinutes * 3 / 2
    recording should be < bounds(jobTimeout(identityRun))._2
    step.getOrElse("run", "").dropWhile(c => c == '|' || c.isWhitespace) should startWith(". scripts/ci/bounded-step.sh")
    val after = steps.dropWhile(!_.get("name").contains("Run the command")).drop(1).head
    after.get("run") shouldBe Some("scripts/ci/bounded-step.sh --reap")
    after.get("if") shouldBe Some("always()")
  }

  private lazy val ablate      = RepoFile.jobs(RepoFile.read(".github/workflows/identity-rule-ablation.yml"))("ablate")
  private def ablateStep(name: String) =
    WorkflowText.steps(ablate).find(_.get("name").exists(_.startsWith(name))).getOrElse(fail(s"the ablate row has no step `$name`"))

  "the rule ablation's ablate row" should "cut its ablation step above its longest green run, leaving the job room to upload what it resolved" in {
    val step = ablateStep("Ablate").get("timeout-minutes").map(_.trim.takeWhile(_.isDigit).toInt)
      .getOrElse(fail("the ablation step has no timeout-minutes of its own: the JOB's timeout cancels the upload after it"))
    val job  = timeoutOf(ablate.linesIterator.takeWhile(!_.trim.startsWith("steps:")).mkString("\n"))
      .getOrElse(fail("the ablate row has no timeout-minutes"))
    step should be >= LongestGreenAblationStepMinutes * 7 / 5
    job should be >= step + AblationRowOverheadMinutes
    job should be <= 60
  }

  it should "upload each configuration's done marker, and a resumed run restore the round it was cut in" in {
    // IdentityRuleAblation skips a configuration whose done-<cc> is there: a cut row's resolved configurations are kept
    WorkflowText.steps(ablate).flatMap(_.get("with")).mkString("\n") should include("ablation/round-*/*/*/done-*")
    ablateStep("Carry on").getOrElse("run", "") should include("round-")
  }

  it should "stop the ablation at its own deadline, inside the step's bound, so an unfinished round ends green and resumable" in {
    // Identity rule ablation #2400: the default two recordings need ~60 minutes; the step's 34 cut them, and red
    val step     = ablateStep("Ablate")
    val deadline = step.getOrElse("run", "") match {
      case s"$_--deadline-minutes $n $_" => n.takeWhile(_.isDigit).toInt
      case _                             => fail("the ablation runs with no --deadline-minutes: an unfinished round is cut by the step's bound")
    }
    val bound = step.get("timeout-minutes").map(_.trim.takeWhile(_.isDigit).toInt).getOrElse(fail("no step bound"))
    // the deadline is read at each configuration (up to ~2 minutes apart), then sbt gets 30 s to end and the report is written
    deadline should be <= bound - 4
    deadline should be >= LongestGreenAblationStepMinutes
  }

  "the rule ablation's collect job" should "merge the state each ablate row uploads, where the upload puts it" in {
    // the upload's paths share the workspace, not ablation/ (ablation.out sits beside it): `shards/*/state.json` matched
    // nothing, and every collect since went red with no report. Then download-artifact@v6 put a lone row's artifact
    // straight into shards/ (run 42377038878): the download nests every artifact by name, and --merge searches shards/
    val collect = RepoFile.jobs(RepoFile.read(".github/workflows/identity-rule-ablation.yml"))("collect")
    WorkflowText.steps(ablate).flatMap(_.get("with")).mkString("\n") should include("ablation.out")
    WorkflowText.steps(collect).flatMap(_.get("uses")).mkString("\n") should include("./.github/actions/download-artifacts")
    WorkflowText.steps(collect).flatMap(_.get("run")).mkString("\n") should include("--merge shards ")
  }
  private lazy val orderScala = RepoFile.jobs(RepoFile.read(".github/workflows/order-independence.yml"))("scala")
  /** The longest green `Unit specs` step of a scala leg: 71 min (Order independence #144, 2026-12-14); the steps
   *  before it (checkout, JDK, the dependency warm-up) up to 8 min, the record and telemetry uploads after it 1. */
  private val LongestGreenOrderUnitMinutes = 71
  private val OrderLegOverheadMinutes      = 12

  "order-independence's scala legs" should "bound their unit specs inside the job, so an overrun keeps its record and host telemetry" in {
    // Order independence #145: both legs ran 2-5x slower in the heavy identity specs on a ci-runner averaging 6.6
    // concurrent jobs (4.2 on the green #144) and hit the JOB's 105 minutes: cancelled, so neither the order record
    // nor job-telemetry's finish (`!cancelled()`, the load1 / PSI series) ran, and the contention had to be rebuilt
    // by hand. A step bound fails the step instead: the job is not cancelled and both uploads run.
    val steps = WorkflowText.steps(orderScala)
    val unit  = steps.find(_.get("name").exists(_.startsWith("Unit specs"))).getOrElse(fail("no `Unit specs` step"))
    val step  = unit.get("timeout-minutes").map(_.trim.takeWhile(_.isDigit).toInt)
      .getOrElse(fail("the unit specs step has no timeout-minutes of its own: the JOB's timeout cancels the uploads after it"))
    val job   = timeoutOf(beforeSteps(orderScala)).getOrElse(fail("the scala leg has no timeout-minutes"))
    withClue("a contended leg is a legitimate run, not a hang: ") { step should be >= LongestGreenOrderUnitMinutes * 2 }
    job should be >= step + OrderLegOverheadMinutes
    job should be <= 180
    unit.getOrElse("run", "").dropWhile(c => c == '|' || c.isWhitespace) should startWith(". scripts/ci/bounded-step.sh")
    val after = steps.dropWhile(!_.get("name").exists(_.startsWith("Unit specs"))).drop(1).head
    after.get("run") shouldBe Some("scripts/ci/bounded-step.sh --reap")
    after.get("if") shouldBe Some("always()")
  }
}
