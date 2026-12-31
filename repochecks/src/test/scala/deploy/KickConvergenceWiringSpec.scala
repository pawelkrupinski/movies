package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * How main.yml starts the convergence suites: which workflows it dispatches, and
 * that it does so when ci ends, red or green, behind nothing else.
 *
 * Tests run with the repo root as CWD, so the workflow path resolves directly.
 */
class KickConvergenceWiringSpec extends AnyFlatSpec with Matchers {
  private lazy val mainYml = RepoFile.read(".github/workflows/main.yml")

  private def job(name: String): String = RepoFile.block(mainYml, name)

  /**
   * Through the pipeline-path gate (ConvergenceDispatchGateSpec), which names each suite: the
   * country suite and its identity-model twin (IdentityModelConvergenceWiringSpec). The United
   * States ran from a workflow of its own, dispatched beside them, until its legs went hermetic;
   * it is a row of the shared suites since 2026-09-30. A dispatch naming the retired build would
   * fail the job on a workflow that is not there.
   */
  "kick-convergence" should "dispatch the convergence builds that run every country, and not the retired US one" in {
    job("kick-convergence") should include("""kick-convergence.sh "$GITHUB_SHA" "$GITHUB_REF_NAME" "Identity model convergence"""")
    job("kick-convergence") should not include "US convergence"
  }

  /**
   * Convergence waits for ci and dispatches when ci ENDS, red or green (2026-12-31): the account runs 20 hosted jobs at
   * once, ci alone fans out 21, and convergence with its takes run, kicked at t=0, took the runners ci's fan-out needed --
   * 26 of the 29 Main runs of 2026-12-29..31 whose ci rows started late (1-24 min) were behind exactly these two. Behind ci
   * they take the runners ci gives back. What it must still never be: skipped by a red ci (2026-10-15: behind `ci` with no
   * `!cancelled()`, a red Main run never dispatched, 1 h 40 min between the Arsenal client's push and its first
   * convergence run), nor behind the publishes or `gates` (nothing it judges reads them).
   */
  it should "start the convergence suite when ci ends, behind ci and the seconds-long plan alone" in {
    job("kick-convergence") should include("needs: [ ci, gates ]\n")
  }

  /** A failed tier gate (a deployed-marker read) says nothing about the commit, and the dispatch no longer waits on
   *  one: only a cancelled run skips it. */
  it should "dispatch unless the run was cancelled" in {
    job("kick-convergence") should include("if: ${{ !cancelled() }}\n")
  }
}
