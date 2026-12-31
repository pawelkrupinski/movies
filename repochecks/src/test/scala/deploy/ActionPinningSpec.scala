package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * Every workflow action must name a version tag, never a moving branch.
 *
 * `@master` re-resolves on every run, so the action a workflow executes is
 * whatever upstream pushed last — the build is not reproducible, an upstream
 * regression lands with no commit here, and there is nothing to bisect when a
 * step starts behaving differently. It is also the shape a compromised action
 * rides in on, since a branch can be force-pushed and a release tag usually is
 * not.
 *
 * `superfly/flyctl-actions/setup-flyctl@master` was the only one left in this
 * repo — every other action here is already `@v<major>` — and it is the step
 * that flaked the deploy on 2026-08-30. Its `v1` tag pointed at exactly the
 * commit `master` did (`ed8efb33`) when it was pinned, so the pin changed
 * nothing about what runs; it only stopped the version from drifting silently.
 *
 * A version tag rather than a SHA is deliberate: it matches how the other
 * twenty-odd actions here are pinned, and a major tag still collects compatible
 * upstream fixes. Nothing in this repo bumps a bare SHA, so one would rot.
 *
 * Tests run with the repo root as CWD, so the workflow directory resolves
 * directly.
 */
class ActionPinningSpec extends AnyFlatSpec with Matchers {
  private val MovingRef = """uses:\s*(\S+)@(master|main)\b""".r

  "every workflow action" should "be pinned to a version tag, not a moving branch" in {
    val workflows = RepoFile.workflows()
    workflows should not be empty

    val floating = for
      file <- workflows
      line <- RepoFile.read(file.getPath).linesIterator.filterNot(_.trim.startsWith("#"))
      hit  <- MovingRef.findFirstMatchIn(line)
    yield s"${file.getName}: ${hit.group(1)}@${hit.group(2)}"

    withClue("an action on a moving branch re-resolves on every run: ") {
      floating shouldBe empty
    }
  }

  /** `ubuntu-latest` is a label GitHub moves under us — to 26.04 from 2026-10-19
   *  (actions/runner-images#14748) — so a job on it changes OS with no commit here, and nothing
   *  to bisect when it turns red. Every job, and every runner input's default, names its image. */
  "every CI job" should "run on a named Ubuntu image, not ubuntu-latest" in {
    val floating = for
      path <- RepoFile.ciFiles()
      line <- RepoFile.withoutComments(RepoFile.read(path)).linesIterator
      if line.contains("ubuntu-latest")
    yield s"$path: ${line.trim}"

    withClue("`ubuntu-latest` moves to a new Ubuntu with no commit here: ") {
      floating shouldBe empty
    }
  }

  /** `swift-actions/setup-swift@v2` refreshes swift.org's signing keys from hkp://keyserver.ubuntu.com on every toolchain
   *  download, with no way to skip it, and aborts the step when that keyserver fails: it held Main red twice on
   *  2026-11-11 (#2388, #2390). A job installs Swift with scripts/ci/install-swift.sh, which checks the tarball against
   *  a pinned SHA-256 and asks no keyserver. */
  "every CI job" should "install Swift without setup-swift's keyserver refresh" in {
    val viaSetupSwift = for
      path <- RepoFile.ciFiles()
      line <- RepoFile.withoutComments(RepoFile.read(path)).linesIterator
      if line.contains("swift-actions/setup-swift@")
    yield s"$path: ${line.trim}"

    withClue("setup-swift's keyserver refresh fails the step whenever keyserver.ubuntu.com does; use scripts/ci/install-swift.sh: ") {
      viaSetupSwift shouldBe empty
    }
  }

  /** Playwright's browser builds and the apt debs `--with-deps` pulls are per Ubuntu release
   *  (`chromium-<rev>` is the same directory name on 24.04 and 26.04). Keyed on `runner.os`
   *  alone, a 24.04 cache would restore onto a 26.04 runner and be reused forever. */
  "the Playwright browser and apt-deb caches" should "key on the runner image" in {
    val action = RepoFile.read(".github/actions/run-page-test/action.yml")
    val keys   = """(?m)^\s*key:\s*(playwright-.*)$""".r.findAllMatchIn(action).map(_.group(1)).toSeq
    keys should have size 2
    all(keys) should include ("steps.browser-slug.outputs.image")
  }

  /** actions/create-github-app-token@v3 deprecates `app-id` ("Use 'client-id' instead"), warning on every run
   *  (renovate.yml, 2026-11-10). The action reads `client-id || app-id` into the same JWT issuer, which GitHub
   *  accepts as either the App's numeric id or its client id, so `client-id` takes SYNC_PR_APP_ID unchanged. */
  "every create-github-app-token step" should "name the App by client-id, not the deprecated app-id" in {
    val Step = """(?s)uses:\s*actions/create-github-app-token@\S+(.*?)(?=\n\s*-\s|\z)""".r
    val deprecated = for
      path <- RepoFile.ciFiles()
      step <- Step.findAllMatchIn(RepoFile.withoutComments(RepoFile.read(path)))
      if """(?m)^\s*app-id:""".r.findFirstIn(step.group(1)).isDefined
    yield path

    withClue("create-github-app-token's `app-id` is deprecated, use `client-id`: ") {
      deprecated shouldBe empty
    }
  }

  /** The Sync Bot App token is minted in ONE place, `.github/actions/sync-bot-token`: a workflow calling
   *  create-github-app-token itself is a second copy of the block (it was eight, in seven workflows). */
  "the Sync Bot App token" should "be minted only by the sync-bot-token composite action" in {
    val direct = for
      path <- RepoFile.ciFiles()
      if !path.endsWith("sync-bot-token/action.yml")
      if RepoFile.withoutComments(RepoFile.read(path)).contains("actions/create-github-app-token@")
    yield path

    withClue("use ./.github/actions/sync-bot-token, not create-github-app-token directly: ") {
      direct shouldBe empty
    }
    RepoFile.read(".github/actions/sync-bot-token/action.yml") should include("actions/create-github-app-token@")
  }
}
