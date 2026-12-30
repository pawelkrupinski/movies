package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * THE DEVELOPMENT TOOLING'S OWN TESTS RUN OFF THE GATE (ci-failures-2026-10-30, recommendation 1): the script
 * self-tests and identity-slice's old-ref compile turned Main red 12 times in five days, each about time or process
 * lifecycle on a loaded host, none about a user-visible behaviour. The script self-tests run in tool-self-tests.yml, on
 * every push to main touching what they test, and before landing in the pre-push hook's `scripttests` check. The
 * old-ref compile is a row of Main since 2026-11-21 (the owner, "(5)"), and runs before landing no more (OldRefRowSpec).
 */
class ToolSelfTestsOffGateSpec extends AnyFlatSpec with Matchers {
  private lazy val ci    = RepoFile.withoutComments(RepoFile.read(".github/workflows/ci.yml"))
  private lazy val tools = RepoFile.read(".github/workflows/tool-self-tests.yml")

  /** The `on.push.paths` list of tool-self-tests.yml. */
  private lazy val paths: Seq[String] = {
    val lines = RepoFile.block(RepoFile.block(tools, "on"), "push").linesIterator.toVector
    val start = lines.indexWhere(_.trim == "paths:")
    require(start >= 0, "tool-self-tests.yml's push has no `paths:`")
    lines.drop(start + 1).takeWhile(l => l.trim.isEmpty || l.trim.startsWith("-") || l.trim.startsWith("#"))
      .map(_.trim).filter(_.startsWith("-")).map(_.stripPrefix("-").trim.stripPrefix("'").stripSuffix("'"))
  }

  /** GitHub's `paths:` glob: `**` crosses directories, `*` does not. */
  private def covers(pattern: String, path: String): Boolean =
    path.matches(pattern.split("\\*\\*", -1).map(_.split("\\*", -1).map(java.util.regex.Pattern.quote).mkString("[^/]*")).mkString(".*"))

  "Main's CI (ci.yml)" should "run neither the script self-tests nor the old-ref compile (main.yml's own row does)" in {
    RepoFile.jobs(ci).keySet should not contain "script-tests"
    ci should not include "scripts/run-script-tests"
    ci should not include "identity-slice-old-ref-test.sh"
  }

  "tool-self-tests.yml" should "run every script self-test, on pushes to main, and the old-ref compile no more" in {
    val jobs = RepoFile.jobs(tools)
    jobs("script-tests") should include("run: scripts/run-script-tests")
    jobs.keySet should not contain "old-ref-compile"
    tools should not include "identity-slice-old-ref-test.sh"
    RepoFile.block(tools, "on") should include("branches: [main]")
  }

  // the e2e scenarios clone the job's checkout, and land-precheck refuses a shallow clone (4ada731e7d): the job's default
  // depth of 1 failed them on the first run no landing check had stood in for (#1487)
  it should "run them over a checkout with its whole history" in {
    val jobs = RepoFile.jobs(tools)
    Seq("script-tests", "floor-script-tests", "macos-script-tests").filterNot(jobs(_).contains("fetch-depth: 0")) shouldBe empty
  }

  // the owner, 2026-11-18: 165 runner-minutes in two days ran again what the landing check had run on the same tree
  it should "skip them for a tree a landing check passed, by its tree and the run's conclusion, never a branch name" in {
    val jobs = RepoFile.jobs(tools)
    jobs("plan") should include("scripts/ci/landing_check_for_tree.py \"$(git rev-parse 'HEAD^{tree}')\"")
    jobs("plan") should include("actions: read")
    jobs("plan") should not include "github.ref"
    jobs("script-tests") should include("needs: [ plan ]")
    jobs("script-tests") should include("if: ${{ needs.plan.outputs.run == 'true' }}")
    RepoFile.read("scripts/ci/landing_check_for_tree.py") should include("head_commit.tree_id")
  }

  it should "run on a change under every root scripts/run-script-tests searches" in {
    val roots = """(?m)^(?:Roots=|ROOTS = )"([^"]*)"""".r.findFirstMatchIn(RepoFile.read("scripts/run-script-tests"))
      .getOrElse(fail("run-script-tests names no Roots")).group(1).split("\\s+").toSeq
    roots should not be empty
    roots.filterNot(r => paths.contains(s"$r/**")) shouldBe empty
  }

  "the pre-push hook" should "still run the script self-tests before a change touching them lands, the old refs no more" in {
    // the check is Python's since the hook's stage 5 (scripts/lib/pre_push_hook/checks/pre_push_scripttests.py)
    val check = RepoFile.read("scripts/lib/pre_push_hook/checks/pre_push_scripttests.py")
    check should include("RUNNER = \"scripts/run-script-tests\"")
    check should include("[RUNNER, \"--changed\"")
    RepoFile.read("scripts/lib/pre_push_hook/checks/pre_push_registry.py") should not include "\"oldrefs\""
    RepoFile.read("scripts/lib/pre_push_hook/plan/pre_push_plan.py") should not include "\"oldrefs\""
  }

  it should "run on a change to every checked-in file the judgements lint's self-test reads" in {
    // identity_judgements_lint_test.py lints the checked-in judgements, expected matches and hard clusters: a commit
    // touching only those (2a4ac45c47c1's duplicated Lowther rows) ran no self-test, and its fix (4e3cb7b02cf1) ran
    // none either, so Tool self-tests #74..#76 stayed red on main though the files were mended.
    val read = Seq("test/resources/fixtures/identity-judgements.tsv", "test/resources/fixtures/identity-unmatched/expected-matches.tsv") ++
      Seq("pl", "uk", "de", "es", "us").map(cc => s"test/resources/fixtures/corpus/expected-hard-clusters-$cc.txt")
    read.filterNot(f => java.nio.file.Files.isRegularFile(java.nio.file.Paths.get(f))) shouldBe empty
    read.filterNot(f => paths.exists(covers(_, f))) shouldBe empty
  }
}
