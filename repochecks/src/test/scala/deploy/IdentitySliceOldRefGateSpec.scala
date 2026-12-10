package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * main.yml's `old-ref-compile` row (since 2026-11-21, the owner's "(5)": before it the landing check's `oldrefs` and,
 * off the gate, tool-self-tests.yml; ci.yml's integration-test before those) compiles identity-slice's
 * and title-trace's tool files into a pinned old ref only when a push touches
 * what the tools bring to that ref: the ref is pinned, so nothing else can change the verdict. The gate lists the
 * tool files by path, so a file added to either's tool files (identity-slice's scripts/identity-slice-tool-files.txt,
 * title-trace's scripts/title-trace-tool-files.txt) but not to the gate would ship unchecked — the exact
 * breakage (83b869548's `Capture.live`, 2026-10-17/18's `Listing.properTitle` and TitleFacts: every older ref
 * failed to compile) the check exists to catch.
 */
class IdentitySliceOldRefGateSpec extends AnyFlatSpec with Matchers {
  private val Workflow = ".github/workflows/main.yml"
  private lazy val gate = RepoFile.step(RepoFile.read(Workflow),
    "Did this change touch what identity-slice brings to an old ref?")

  /** The `patterns: |` block scalar's lines. */
  private lazy val patterns: Seq[String] = RepoFile.literalBlockLines(gate, "patterns: |")

  /** The gate's and the cache key's lists read as the matcher reads them (wildcards and `!` exclusions included). */
  private def covers(patterns: Seq[String], path: String): Boolean = ChangedPathsFilter(patterns).matches(path)

  /** The tools that drop their tool files into an old ref, each checked by scripts/identity-slice-old-ref-test.sh, and
   *  the list identity-slice reads its tool files from. */
  private val SliceToolFiles = "scripts/identity-slice-tool-files.txt"
  private val TraceToolFiles = "scripts/title-trace-tool-files.txt"
  /** identity-slice's Python modules (scripts/identity_slice_cli*.py, its tests aside): what hands the ref its files. */
  private lazy val sliceModules: Seq[String] =
    RepoFile.listed("scripts")(f => f.getName.startsWith("identity_slice_cli") && f.getName.endsWith(".py") &&
      !f.getName.endsWith("_test.py") && !f.getName.endsWith("_fixture.py")).map(f => s"scripts/${f.getName}")
  private lazy val tools = Seq("scripts/identity-slice", SliceToolFiles, "scripts/title-trace", "scripts/title_trace.py",
    TraceToolFiles) ++ sliceModules

  /** identity-slice's and title-trace's lists: one path a line, `#` lines comments. */
  private def listed(list: String): Seq[String] = {
    val files = RepoFile.read(list).linesIterator.map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).toSeq
    withClue(list)(files should not be empty)
    files
  }
  private lazy val toolFiles: Seq[String] = (listed(SliceToolFiles) ++ listed(TraceToolFiles)).distinct

  "the old-ref compile's gate" should "cover every tool file identity-slice and title-trace drop into an old ref" in {
    toolFiles should not be empty
    toolFiles.filterNot(f => covers(patterns, f)) shouldBe empty
  }

  it should "cover identity-slice's Python modules" in {
    sliceModules should contain("scripts/identity_slice_cli.py")
    sliceModules.filterNot(f => covers(patterns, f)) shouldBe empty
  }

  /** THE ONE SOURCE: the modules are a wildcard family, so a new `scripts/identity_slice_cli_*.py` is gated and keyed
   *  with no edit to main.yml (2026-12-10: a module added by hand to four lists, the next would have hit it again). */
  it should "cover a Python module added tomorrow, in the gate and the cache key, but not its tests" in {
    val key = RepoFile.step(RepoFile.read(Workflow), "Restore identity-slice's compiled old ref")
    val hashed = """hashFiles\(([^)]*)\)""".r.findFirstMatchIn(key).map(_.group(1)).getOrElse(fail("the key hashes no files"))
      .split(",").map(_.trim.stripPrefix("'").stripSuffix("'")).toSeq
    for (module <- Seq("scripts/identity_slice_cli_brand_new_values.py", "scripts/identity_slice_cli_extra.py"))
      withClue(module) { covers(patterns, module) shouldBe true; covers(hashed, module) shouldBe true }
    for (other <- Seq("scripts/identity_slice_cli_brand_new_values_test.py", "scripts/identity_slice_cli_fixture.py"))
      withClue(other) { covers(patterns, other) shouldBe false; covers(hashed, other) shouldBe false }
  }

  it should "cover the scripts that lay the ref out and the check itself" in {
    for (f <- tools ++ Seq("scripts/identity-tools", "scripts/identity_tools_cli.py",
                  "scripts/lib/identity_tooling/ci/identity_gate_commands.py", "scripts/tool-conventions",
                  "scripts/tool_conventions_cli.py", "scripts/lib/cli/tool_conventions.py",
                  "scripts/identity-slice-old-ref-test.sh", Workflow))
      withClue(f) { covers(patterns, f) shouldBe true }
  }

  /** Through the plan's run decision (main.yml's `gates`), which also runs the compile to save the old refs'
   *  dependencies (OldRefDepsCacheSpec): the gate's answer is still what runs it for a change. */
  it should "be what the compile is conditioned on" in {
    val jobs    = RepoFile.jobs(RepoFile.read(Workflow))
    val verdict = RepoFile.step(jobs("old-ref-compile"), "identity-slice's tool files still compile into a ref from before them")
    verdict should include("bash scripts/identity-slice-old-ref-test.sh")
    jobs("old-ref-compile") should include("if: ${{ needs.gates.outputs.old-ref-compile == 'true' }}")
    jobs("gates") should include("old-ref-compile: ${{ steps.old-ref-run.outputs.run }}")
    val decide = RepoFile.step(jobs("gates"), "Does the old-ref compile run?")
    decide should include("CHANGED: ${{ steps.slice-tools.outputs.changed }}")
    decide should include("""if [ "$CHANGED" = true ]; then echo "run=true"""")
  }

  /** 2026-11-21: diffed from the push's `before`, a tool change in a push whose queued Main run a newer push replaced
   *  was never compiled. The gate diffs from where the compile last passed on main (refs/verified/old-ref-compile,
   *  scripts/ci/verified_ref.py: verified_ref_test.py's replaced run), and only a green compile on main advances it. */
  it should "diff from where the compile last passed on main, which only a green compile moves" in {
    val jobs = RepoFile.jobs(RepoFile.read(Workflow))
    RepoFile.step(jobs("gates"), "Where did the old-ref compile last pass on main?") should include(
      "bash scripts/ci/verified-ref.sh base old-ref-compile")
    gate should include("base: ${{ steps.old-ref-base.outputs.base }}")
    val advance = RepoFile.step(jobs("old-ref-compile"), "Record where the old-ref compile last passed on main")
    advance should include("run: bash scripts/ci/verified-ref.sh advance old-ref-compile")
    advance should include("steps.old-ref-verdict.outcome == 'success'")
    advance should include("github.ref == 'refs/heads/main'")
    jobs("old-ref-compile") should include("contents: write")
    jobs("old-ref-compile") should include("fetch-depth: 0")
  }

  /** Kept by a step of its own, red or green: an `actions/cache` step saves only on a green job, so a cold tree that
   *  missed the verdict's ceiling was never kept and every run after started cold again (Main 1820). */
  it should "keep what a red compile got through, under a key of its own the restore's prefix finds" in {
    val ci      = RepoFile.read(Workflow)
    val restore = RepoFile.step(ci, "Restore identity-slice's compiled old ref")
    val keep    = RepoFile.step(ci, "Keep identity-slice's compiled old ref, red or green")
    restore should include("uses: actions/cache/restore@")
    keep should include("uses: actions/cache/save@")
    keep should include("!cancelled()")
    keep should include("steps.old-ref-verdict.outcome != 'success'")
    keep should include("key: ${{ steps.old-ref-cache.outputs.cache-primary-key }}-${{ github.run_id }}")
    keep should include("path: ${{ runner.temp }}/kinowo-identity/refs")
    restore should include("id: old-ref-cache")
    RepoFile.step(ci, "identity-slice's tool files still compile into a ref from before them") should include("id: old-ref-verdict")
    ci.indexOf("Keep identity-slice's compiled old ref") should be > ci.indexOf("identity-slice-old-ref-test.sh\n")
  }

  /** The verdict's wait gives up at its ceiling with the compile still running, and a red verdict is exactly when the
   *  tree is kept: saved mid-write, its class files and zinc analysis disagree for every later restore (as convergence
   *  run #1880's abandoned sbt compiled beside the suite's). */
  it should "end the compile's JVMs before the tree is kept, whenever it is kept" in {
    val ci   = RepoFile.read(Workflow)
    val stop = RepoFile.step(ci, "End the old-ref compile's JVMs before its tree is kept")
    stop should include("""scripts/ci/stop-stray-sbt.sh "$RUNNER_TEMP/kinowo-identity/refs"""")
    stop should include("!cancelled() && github.ref == 'refs/heads/main'")
    stop should not include ("old-ref-verdict")
    ci.indexOf("End the old-ref compile's JVMs") should be > ci.indexOf("identity-slice-old-ref-test.sh\n")
    ci.indexOf("End the old-ref compile's JVMs") should be < ci.indexOf("Keep identity-slice's compiled old ref")
  }

  /** The job's checkout is shallow, so a floor the old-ref test compiles into but the step does not fetch fails
   *  as "no commit … in this SHALLOW clone": 68370c42d added 9bb54c1a4 to the test only, and Main went red (1807). */
  it should "fetch every floor the old-ref test compiles into" in {
    val start  = RepoFile.step(RepoFile.read(Workflow),
      "identity-slice's tool files still compile into a ref from before them")
    val floors = """(?m)^floor\(\)(.*)$""".r.findFirstMatchIn(RepoFile.read("scripts/identity-slice-old-ref-test.sh"))
      .map(m => """\b[0-9a-f]{40}\b""".r.findAllIn(m.group(1)).toSeq).getOrElse(fail("the old-ref test defines no floor()"))
    val fetch = start.linesIterator.find(_.trim.startsWith("git fetch")).getOrElse(fail("the step fetches nothing"))
    floors should not be empty
    floors.filterNot(fetch.contains) shouldBe empty
  }

  /** The compiled old tree is cached by the tool files: one the key missed would restore a tree compiled with its old
   *  copy as an EXACT hit — no save, and no difference for zinc to see beyond the file's own mtime. */
  it should "restore the compiled old ref before the compile, keyed by every tool file" in {
    val ci      = RepoFile.read(Workflow)
    val restore = RepoFile.step(ci, "Restore identity-slice's compiled old ref")
    restore should include("path: ${{ runner.temp }}/kinowo-identity/refs")
    ci.indexOf("Restore identity-slice's compiled old ref") should be < ci.indexOf("bash scripts/identity-slice-old-ref-test.sh")
    val hashed = """hashFiles\(([^)]*)\)""".r.findFirstMatchIn(restore).map(_.group(1)).getOrElse(fail("the key hashes no files"))
      .split(",").map(_.trim.stripPrefix("'").stripSuffix("'")).toSeq
    (toolFiles ++ tools).filterNot(f => covers(hashed, f)) shouldBe empty
  }
}
