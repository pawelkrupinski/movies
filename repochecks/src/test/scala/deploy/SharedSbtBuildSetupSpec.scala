package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The sbt jobs set up their build through ONE composite action (`.github/actions/setup-sbt-build`):
 *  the JDK, the sbt runner and the build cache were a trio copy-pasted into each job, the same 12
 *  lines and the same `sbt-target-` key every time, and copies of a key drift apart. The convergence
 *  legs' `convergence-setup` is the deliberate exception: it keys off git's index and skips the sbt-2
 *  disk cache, because every workspace glob walks a restored enrichment tree of up to 127k files. */
class SharedSbtBuildSetupSpec extends AnyFlatSpec with Matchers {
  private val Action = ".github/actions/setup-sbt-build/action.yml"
  private val EverySource = "hashFiles('build.sbt', 'project/build.properties', 'project/plugins.sbt', '**/src/main/**/*.scala', " +
    "'**/src/test/**/*.scala', '**/src/fixtures/**/*.scala', '**/src/it/**/*.scala', '**/src/page/**/*.scala', 'web/src/main/resources/**')"
  private val Adopters = Seq(
    ".github/workflows/identity-capture.yml",
    ".github/workflows/identity-refit.yml",
    ".github/workflows/identity-decorations.yml",
    ".github/workflows/ci.yml",
    ".github/workflows/nightly-stress.yml"
  )

  "the sbt workflows" should "set up their sbt build through the shared action, not the trio" in {
    Adopters.foreach { file =>
      val text = RepoFile.withoutComments(RepoFile.read(file))
      withClue(s"$file: ") {
        text should include("uses: ./.github/actions/setup-sbt-build")
        text should not include "uses: ./.github/actions/setup-jdk"
        text should not include "uses: sbt/setup-sbt@"
        text should not include "uses: ./.github/actions/sbt-target-cache"
      }
    }
  }

  "the shared action" should "install the JDK through setup-jdk and cache through sbt-target-cache" in {
    val action = RepoFile.read(Action)
    action should include("uses: ./.github/actions/setup-jdk")
    action should include("uses: sbt/setup-sbt@v1")
    action should include("uses: ./.github/actions/sbt-target-cache")
  }

  it should "key the default build cache as the shared sbt-target family, falling back to its newest entry" in {
    val action = RepoFile.read(Action)
    action should include(s"format('sbt-target-{0}-{1}', runner.os, $EverySource)")
    action should include("format('sbt-target-{0}-', runner.os)")
  }

  /** A key that leaves out a source directory its job compiles (`fixtures`, `it`, `page`) is an EXACT hit after a change
   *  to that directory alone, and an exact hit on an `exact-hit-is-current` key skips the exporter invalidation, so the
   *  entry it vouches for is not this commit's compile after all. The unit, integration and e2e rows compile worker's
   *  `fixtures` (its Test and It classpaths carry them, e2e depends on them) and their keys left it out until
   *  2026-10-24. The two other writers of the shared family hash the same set as the action, or one family has two
   *  definitions of its sources. */
  "every sbt-target-<os>- writer" should "hash every source directory a full build compiles" in {
    Seq(".github/workflows/decoration-discovery.yml", ".github/workflows/country-fixture-artifact.yml").foreach { file =>
      withClue(s"$file: ") { RepoFile.read(file) should include(s"key: sbt-target-$${{ runner.os }}-$${{ $EverySource }}") }
    }
    val key = RepoFile.read("scripts/ci/sbt-sources-key.sh")
    key should include("':(glob)**/src/fixtures/**/*.scala'")
    key.linesIterator.find(_.trim.startsWith("e2e)")).getOrElse(fail("no e2e set")) should include("${common[@]}")
  }

  /** Heap is each sbt call's own `-J-Xmx`: one job's calls differ, so a job-wide input would change some. */
  it should "leave the JVM heap to each sbt invocation" in {
    RepoFile.withoutComments(RepoFile.read(Action)) should not include "Xmx"
    // The refit's job is one script now; its JVM sets its own heap.
    RepoFile.read("scripts/identity_refit.py") should include("-Xmx{self.env.get('IDENTITY_REFIT_HEAP') or '12g'}")
  }

  /** Each Main sbt job keys a family of its own: a row compiles only its own modules' tests, so one shared entry
   *  would hand each row the other's half. NO FAMILY'S PREFIX IS ANOTHER'S: the unit rows once keyed
   *  `sbt-target-<os>-unit-<row>-` and integration-test the action's default `sbt-target-<os>-`, so `-unit-worker-`
   *  fell back to the `worker-identity`/`worker-scripts` rows' entries (no web classes) and the default prefix to any
   *  unit row's (no it classes): 232 + 214 + 147 sources recompiled per row on 4 of 11 Main runs to 2026-10-22. */
  "Main's sbt jobs" should "key a build-cache family each, no prefix of another's" in {
    val ci = RepoFile.read(".github/workflows/ci.yml")
    val unit = RepoFile.jobs(ci)("test")
    unit should include("target-cache-key: sbt-target-unit-${{ matrix.shard }}-${{ runner.os }}-${{ hashFiles('build.sbt', 'project/build.properties', 'project/plugins.sbt', '**/src/main/**/*.scala', '**/src/test/**/*.scala', '**/src/fixtures/**/*.scala', 'web/src/main/resources/**') }}")
    unit should include("sbt-target-unit-${{ matrix.shard }}-${{ runner.os }}-\n")
    unit should include("sbt-target-${{ runner.os }}-\n")
    unit should not include "sbt-target-${{ runner.os }}-unit-"
    unit should include("target-cache-exact-hit-is-current: 'true'")
    val android = RepoFile.jobs(ci)("mobile-local-server")
    android should include("java-version: 21")
    android should include("target-cache-key: sbt-target-android-ls-${{ runner.os }}-${{ hashFiles('build.sbt', 'project/build.properties', 'project/plugins.sbt', '**/src/main/**/*.scala', '**/src/test/**/*.scala', '**/src/fixtures/**/*.scala', '**/src/page/**/*.scala', 'web/src/main/resources/**') }}")
    val integration = RepoFile.jobs(ci)("integration-test")
    integration should include("target-cache-key: sbt-target-it-${{ runner.os }}-${{ hashFiles('build.sbt', 'project/build.properties', 'project/plugins.sbt', '**/src/main/**/*.scala', '**/src/test/**/*.scala', '**/src/fixtures/**/*.scala', '**/src/it/**/*.scala', 'web/src/main/resources/**') }}")
    integration should include("sbt-target-it-${{ runner.os }}-\n")
    integration should include("target-cache-exact-hit-is-current: 'true'")
    val e2e = RepoFile.jobs(ci)("e2e")
    e2e should include("target-cache-key: sbt-target-e2e-${{ runner.os }}-${{ steps.sbt-key.outputs.e2e }}")
    e2e.indexOf("id: sbt-key") should be < e2e.indexOf("uses: ./.github/actions/setup-sbt-build")
    val stress = RepoFile.read(".github/workflows/nightly-stress.yml")
    stress should include("target-cache-restore-only: 'true'")
    stress should not include "target-cache-key"
  }

  "the decorations relearn" should "restore no build cache, as before the trio was shared" in {
    RepoFile.read(".github/workflows/identity-decorations.yml") should include("target-cache: 'false'")
  }

  "a caller's own target-cache key" should "fall back only to the prefixes it names, never the shared family" in {
    RepoFile.read(Action) should include(
      "restore-keys: ${{ inputs.target-cache-key == '' && format('sbt-target-{0}-', runner.os) || inputs.target-cache-restore-keys }}")
  }

  /** The exporter invalidation recompiles a few sources (and what zinc re-checks behind them) on every restore: 7-26 s
   *  of each Main row on a push that changed no Scala. An exact hit skips it only where the caller vouches the entry is
   *  this commit's own compile, never by default. */
  "an exact build-cache hit" should "skip the exporter invalidation only where the caller opts in" in {
    val cache = RepoFile.read(".github/actions/sbt-target-cache/action.yml")
    cache should include("default: 'false'")
    cache should include("inputs.exact-hit-is-current == 'true'")
    cache should include("steps.cache.outputs.cache-hit == 'true'")
    cache should include("run: scripts/ci/sbt-invalidate-exporters.sh")
    RepoFile.read(Action) should include("exact-hit-is-current: ${{ inputs.target-cache-exact-hit-is-current }}")
  }

  /** sbt keys the compiled `build.sbt` (`project/target/config-classes`) by its definitions' text, not their lines: a
   *  restored one keeps an older build.sbt's setting positions when only the lines above a definition moved, and
   *  ImagePathGateSpec then read whole project definitions as one setting (Main #4155). */
  "a build cache restored from another commit" should "drop the compiled build.sbt, whose setting positions go stale" in {
    val steps = RepoFile.read(".github/actions/sbt-target-cache/action.yml").split("\n    - ").toVector
    def running(command: String) = steps.filter(_.contains(s"run: $command"))
    val drops = running("rm -rf project/target/config-classes")
    drops should have size 1
    def condition(step: String) = step.substring(step.indexOf("if:"), step.indexOf("shell:"))
    drops.map(condition) shouldBe running("scripts/ci/sbt-invalidate-exporters.sh").map(condition)
  }
}
