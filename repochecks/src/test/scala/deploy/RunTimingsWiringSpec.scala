package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * Every completed run's job and step timings reach Grafana's "CI — build timings" board from OUTSIDE GitHub Actions: the
 * CI timings poller (scripts/ci/timings_poller.py), a systemd timer on monitoring-1
 * (infra/nix/modules/roles/ci-timings-poller.nix) that lists the completed runs and reports each one
 * (scripts/ci/ci_timings.py). It sees every workflow's runs, the token-dispatched ones too, with nothing to wire per
 * workflow.
 *
 * NO RUN REPORTS ANOTHER, NOR ITSELF. Until 2026-12-01 a workflow, Report run timings, started on `workflow_run:
 * completed` of every workflow -- one extra run in the Actions list per run (the owner: "it clutters the actions") --
 * and the four workflows a GITHUB_TOKEN dispatch starts reported from inside, as a last `timings` job. And never inside
 * the run (the owner, 2026-11-07): a `timings` job made the run's completion wait for a free runner, and everything
 * waiting on that completion waited too (landing batch #20 sat 27+ min behind a queued `timings / report`).
 */
class RunTimingsWiringSpec extends AnyFlatSpec with Matchers {
  private val Report = Seq("report-timings.yml", ".github/actions/report-timings", "ci_timings.py --run-id")

  "no workflow or action" should "carry a timings job or a step reporting a run's timings" in {
    RepoFile.workflows() should not be empty
    val problems = RepoFile.workflows().map(_.getPath).flatMap { path =>
      val yml = RepoFile.read(path)
      Option.when(RepoFile.jobs(yml).contains("timings"))(s"$path: a `timings` job (the poller reports every run)") ++
        Report.filter(RepoFile.withoutComments(yml).contains).map(call => s"$path: reports timings itself ($call)")
    } ++ RepoFile.compositeActions().flatMap { path =>
      Report.filter(RepoFile.withoutComments(RepoFile.read(path)).contains).map(call => s"$path: reports timings itself ($call)")
    }
    problems shouldBe empty
  }

  "Report run timings" should "be gone, workflow and action" in {
    RepoFile.exists(".github/workflows/report-timings.yml") shouldBe false
    RepoFile.exists(".github/actions/report-timings") shouldBe false
  }

  "the CI timings poller" should "run on monitoring-1, pushing into its Prometheus" in {
    val host = RepoFile.read("infra/nix/hosts/monitoring-1/default.nix")
    host should include("../../modules/roles/ci-timings-poller.nix")
    host should include("fleet.ciTimingsPoller.enable = true;")
    val module = RepoFile.read("infra/nix/modules/roles/ci-timings-poller.nix")
    module should include("/api/v1/otlp/v1/metrics")
    module should include("infra/nix/files/ci_timings_poller_host.py")
    module should include("OnUnitInactiveSec")
    RepoFile.read("scripts/ci/timings_poller.py") should include("ci_timings.handle(")
  }
}
