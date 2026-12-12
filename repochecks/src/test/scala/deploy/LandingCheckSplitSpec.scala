package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * THE SPLIT CHECK (scripts/lib/pre_push_hook/pre_push_push.py split, PREPUSH_ONLY / PREPUSH_ELSEWHERE): the landing check's jobs share the hook's
 * selected checks and run at once. In one job they ran one after another under one 80-minute cap, and landing check run
 * 4025 (a 124-path batch) ran out of it with three checks still to go after the page area's 37 minutes (the page area
 * has since moved to Main: below).
 */
class LandingCheckSplitSpec extends AnyFlatSpec with Matchers {
  private lazy val jobs = RepoFile.jobs(RepoFile.read(".github/workflows/precommit-check.yml"))

  /** The check's verdict is its check jobs' (the VERDICT_JOBS line, read by agentctl and the hook's remote pass): a job
   *  the line does not name would be judged only if it failed, so every job of the workflow is a check the line names. */
  "the landing check" should "name every one of its jobs among the verdict's" in {
    val line = RepoFile.read(".github/workflows/precommit-check.yml").linesIterator.map(_.trim)
      .collectFirst { case s"VERDICT_JOBS: $globs" => globs }.getOrElse(fail("no VERDICT_JOBS line"))
    val globs = line.split(",").map(_.trim).filter(_.nonEmpty).toSeq
    def matches(glob: String, name: String) =
      name.matches(glob.split("\\*", -1).map(java.util.regex.Pattern.quote).mkString(".*"))
    val names = jobs.map { case (id, job) =>
      job.linesIterator.map(_.trim).collectFirst { case s"name: $n" => n }.getOrElse(id)
    }
    names should not be empty
    names.filterNot(n => globs.exists(matches(_, n))) shouldBe empty
  }

  /** The owner, 2026-12-03 moved the identity area, the integration rows (itrest, itidentity) and ESLint, with the snapshot
   *  stamp, the roster drift, the drift guards and actionlint, to Main; 2026-12-06 moved identity, itidentity, itrest and
   *  eslint BACK (a week of `analyze --type check --verdict`: 4.2 / 1.3 / 2.2 / 0.2 catches per 100 changes, ~10 Main reds
   *  escaped since): the integration rows get their throwaway MongoDB again, in the sbt share. The snapshot stamp, the
   *  roster drift, the drift guards and actionlint stay with Main's rows (THE GATE reads them: .github/gating-checks.tsv). */
  "the landing check" should "run the identity area and the integration rows, and leave the cheap lints to Main" in {
    jobs.keySet shouldBe Set("check")
    val rest = jobs("check")
    rest should include("start-mongo-replset")
    rest should include("PREPUSH_HEAVY_MONGODB_URI")
    rest should include("scripts/ci/commit-rules-ci.sh --base \"$(git merge-base HEAD origin/main)\" --rules allowlists")
    val plan = RepoFile.read("scripts/lib/pre_push_hook/plan/pre_push_plan.py")
    plan should include("""AFTER_LANDING = ("snapshot", "driftguards", "actionlint", "drift", "identitydrift")""")
    RepoFile.read("scripts/land_precheck.py") should include("""AFTER_LANDING = "driftguards actionlint"""")
    val gate = RepoFile.read(".github/gating-checks.tsv")
    Seq("test (worker-identity)", "test (worker-identity-2)", "test (heavy1)", "test (heavy2)", "test (rest)",
        "integration-test (identity)", "integration-test (rest)", "e2e (corpus)", "commit rules")
      .foreach(row => gate should include(s"main.yml\t$row\t"))
    gate should include("identity-takes.yml\ttakes-drift (poland)\t")
    val ci = RepoFile.jobs(RepoFile.read(".github/workflows/ci.yml"))
    ci("test") should include("scripts/read-model-snapshot-inputs.sh check HEAD")
    ci("test") should include("scripts/ci/generated-artefacts-drift.sh")
    ci("test") should include("actionlint")
    ci("e2e") should include("run: npm run lint")
    ci("integration-test") should include("run: sbt itAll")
    ci("commit-rules") should include("run: scripts/ci/commit-rules-ci.sh")
  }

  /** The identity area and the integration rows ran after the sbt check in one job (run 48943040859: 667 + 593 + 97 +
   *  41 s); since 2026-12-12 (the owner: "try it and measure") they are a third share beside it, `area`. */
  "the landing check" should "run its checks as three shards of one matrix, the sbt share, the area share and the rest" in {
    val check = jobs("check")
    check should include("name: check (${{ matrix.share }})")
    check should include("share: [rest, sbt, area]")
    check should include("fail-fast: false")
    check should not include "SHARE: rest"
    check should include("SHARE: ${{ matrix.share }}")
    RepoFile.step(check, "The change's commits keep the allow-list ratchet") should include("if: matrix.share == 'rest'")
    val share = RepoFile.read("scripts/ci/precommit_share.py")
    share should include("""SBT_CHECKS = "sbt"""")
    share should include("""AREA_CHECKS = "identity itrest itidentity e2ecorpus"""")
  }

  /** The job sets up sbt, Node and the tools only when the hook would run a check there (the hook's own selection,
   *  PREPUSH_LIST=1: precommit-share.sh); its hook step always runs, so a selection the cheap step missed fails there
   *  rather than going unchecked. */
  "the check job" should "set up only for a share with checks, its hook step never skipped" in {
    RepoFile.step(jobs("check"), "The pre-push hook's checks of the change") should not include "if:"
    jobs("check") should include("if: steps.share.outputs.checks != ''")
  }

  /** 8 of Main's 14 code reds in the five days to 2026-10-30 were in integration-test or e2e rows nothing ran before the
   *  push (ci-failures-2026-10-30 §2.1): the landing check ran the ones the change can move, as Main runs them -- in the
   *  rest's job since 2026-11-18. The integration rows left it 2026-12-03 and came back 2026-12-06 (above), with
   *  their MongoDB; e2e (corpus) needs none, as Main's e2e rows run with none. */
  "the landing check" should "run the heavy row the change can move in the rest's job, with no slot of its own" in {
    jobs.keySet should not contain "heavy"
    val share = RepoFile.read("scripts/ci/precommit_share.py")
    share should include("""[("PREPUSH_HEAVY_ROWS", "1"), ("PREPUSH_ELSEWHERE", f"{SBT_CHECKS} {AREA_CHECKS}")]""")
    share should include("""("PREPUSH_ONLY", SBT_CHECKS if share == "sbt" else AREA_CHECKS)""")
    jobs("check").linesIterator.map(_.trim).filter(_.startsWith("MONGODB_URI:")).toSeq shouldBe empty
  }

  "the heavy rows" should "run Main's own commands" in {
    val rows = RepoFile.read("scripts/lib/pre_push_hook/checks/pre_push_heavy.py")
    rows should include("""return heavy_row(c, "itrest", "itAll", "IT_ROW=rest")""")
    rows should include("""return heavy_row(c, "itidentity", "itAll", "IT_ROW=identity")""")
    rows should include("""return heavy_row(c, "e2ecorpus", "e2eCorpus")""")
    val ci = RepoFile.read(".github/workflows/ci.yml")
    ci should include("run: sbt itAll")
    ci should include("cmd: e2eRest")
    ci should include("cmd: e2eCorpus")
    RepoFile.commandAlias("itAll") should not be empty
  }

  /** The rest's hook ran `scripttests` (143-186 s) and then `sbt` (96-385 s), one after the other, in 5 of 5 sampled runs
   *  (2026-11-18): they share nothing, so the job runs the hook twice at once (scripts/ci/hook-beside.sh), the script
   *  self-tests alone beside every other check of the share. */
  "the rest's job" should "run the script self-tests beside its other checks, not after them" in {
    val step = RepoFile.step(jobs("check"), "The pre-push hook's checks of the change")
    step should include("""timeout --kill-after=60 80m scripts/ci/hook-beside.sh scripttests -- scripts/hooks/pre-push "$PREPUSH_MODE" "$PREPUSH_RANGE"""")
    step should include("CHECKS: ${{ steps.share.outputs.checks }}")
    // ... with run-script-tests' tree check off: it moves what it did not find aside, and the rest's itrest had just
    // fetched the GitOps manifests (landing checks 44984605717, 44998261508: the deploy specs found no infra/kubernetes)
    RepoFile.read("scripts/ci/hook_beside.py") should include(""""PREPUSH_ONLY": check, "RUN_SCRIPT_TESTS_TREE_CHECK": "0"""")
  }

  "the pre-push hook" should "run only the checks its share names, and say which it leaves to the other jobs" in {
    // the run is Python's since the hook's stage 2 (shell-to-Python migration, section 10): pre_push_push.split
    val push = RepoFile.read("scripts/lib/pre_push_hook/pre_push_push.py")
    push should include("def split(say: Say, env: Mapping[str, str], checks: List[str]) -> List[str]:")
    push should include("left to the landing check's other job(s): ")
  }
}
