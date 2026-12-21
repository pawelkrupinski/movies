#!/usr/bin/env python3
"""job_metrics.py: GC log parsing, JVM command lines, JUnit totals and slowest tests, `finish` writing every line and
the artifact name, and both commands never failing.
Run: python3 scripts/ci/job_metrics_test.py"""
import io
import itertools
import json
import os
import sys
import tempfile
import unittest
import unittest.mock
from contextlib import redirect_stdout

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import darwin_sampler as ds  # noqa: E402
import job_metrics as jm  # noqa: E402

GC_LOG = """[0.010s][info][gc] Using G1
[1.500s][info][gc] GC(0) Pause Young (Normal) (G1 Evacuation Pause) 24M->4M(256M) 3.000ms
[5.000s][info][gc] GC(1) Pause Young (Concurrent Start) (G1 Humongous Allocation) 300M->120M(512M) 7.500ms
[6.000s][info][gc] GC(2) Concurrent Mark Cycle 40.000ms
[9.000s][info][gc] GC(3) Pause Full (G1 Compaction Pause) 500M->200M(512M) 90.000ms
[10.000s][info][gc] GC(4) Pause Remark 210M->210M(512M) 1.500ms
"""

JUNIT = """<?xml version="1.0"?>
<testsuites><testsuite name="a.FastSpec" tests="2" time="1.5">
  <testcase name="one" time="1.0"/><testcase name="two" time="0.5"><skipped/></testcase></testsuite>
<testsuite name="b.SlowSpec" tests="2" time="30">
  <testcase name="slow" time="25"/><testcase name="broken" time="5"><failure message="x"/></testcase></testsuite>
</testsuites>"""


class Parsers(unittest.TestCase):
    def test_gc_log(self):
        with tempfile.NamedTemporaryFile("w", suffix=".log", delete=False) as handle:
            handle.write(GC_LOG)
        figures = jm.gc_of(handle.name)
        os.unlink(handle.name)
        self.assertEqual(4, figures["gc_count"])  # the concurrent cycle is not a pause
        self.assertEqual(1, figures["gc_full"])
        self.assertEqual(102.0, figures["gc_pause_ms"])
        self.assertEqual(90.0, figures["gc_max_pause_ms"])
        self.assertEqual(210, figures["heap_after_max_mb"])
        self.assertEqual(10.0, figures["uptime_s"])
        self.assertAlmostEqual(0.0102, figures["gc_overhead"], places=4)

    def test_a_series_whose_first_row_lacks_a_psi_reading_summarises_without_it(self):
        series = {"kind": "series", "columns": ["t", "cpu_total", "cpu_busy", "psi_mem_some_us"],
                  "rows": [[100, 0, 0, None], [105, 2000, 1000, 50000]]}
        text = jm.summary([series])
        self.assertIn("CPU 50%", text)
        self.assertNotIn("PSI", text)

    def test_jvm_command_lines(self):
        command = "/opt/java/bin/java -Xmx4g -XX:+UseG1GC -Xlog:gc:file=x -cp a.jar:b.jar xsbt.boot.Boot testUnit"
        self.assertEqual("xsbt.boot.Boot", jm.main_class(command))
        self.assertEqual("-Xmx4g -XX:+UseG1GC", jm.jvm_flags(command))
        self.assertEqual("sbt-launch.jar", jm.main_class("java -Xms1g -jar /x/sbt-launch.jar"))
        self.assertEqual("sbt forked test JVM", jm.main_class("java -Xmx3g /tmp/sbt_1/sbt-args1234.tmp"))

    def test_junit(self):
        with tempfile.TemporaryDirectory() as root:
            os.makedirs(os.path.join(root, "target/test-reports/unit"))
            with open(os.path.join(root, "target/test-reports/unit/TEST.xml"), "w") as handle:
                handle.write(JUNIT)
            # sbt's second copy of the same reports, under the module
            os.makedirs(os.path.join(root, "worker/target/test-reports"))
            with open(os.path.join(root, "worker/target/test-reports/TEST.xml"), "w") as handle:
                handle.write(JUNIT)
            lines = jm.junit(root)
        totals = lines[0]
        self.assertEqual({"kind": "tests", "suites": 2, "files": 2, "tests": 4, "failed": 1, "skipped": 1,
                          "time_s": 31.5}, totals)
        self.assertEqual("b.SlowSpec", lines[1]["suite"])
        slow = [l for l in lines if l["kind"] == "test"]
        self.assertEqual("slow", slow[0]["test"])
        self.assertIn("failed", [l["status"] for l in slow])

    def test_no_reports_no_lines(self):
        with tempfile.TemporaryDirectory() as root:
            self.assertEqual([], jm.junit(root))


class PureDecisions(unittest.TestCase):
    def test_gc_figures_read_the_lines_alone(self):
        figures = jm.gc_figures(GC_LOG.splitlines())
        self.assertEqual((4, 1, 210), (figures["gc_count"], figures["gc_full"], figures["heap_after_max_mb"]))
        self.assertIsNone(jm.gc_figures([])["gc_overhead"])

    def test_a_table_parses_from_text_and_drops_ragged_rows(self):
        self.assertEqual((["a", "b"], [[1, 2.5], [None, "x"]]), jm.parse_table("a\tb\n1\t2.5\n\tx\n1\n\n"))
        self.assertEqual((None, []), jm.parse_table("\n"))

    def test_jvm_commands_by_pid(self):
        self.assertEqual({"1": "java -x", "2": ""}, jm.parse_commands("1\tjava -x\n2\n"))

    def test_a_silent_jvm_has_no_line_and_a_busy_one_has_its_command(self):
        quiet = jm.gc_figures(["[0.500s][info][gc] Using G1"])
        busy = jm.gc_figures(GC_LOG.splitlines())
        self.assertIsNone(jm.jvm_line("/t/gc-7.log", quiet, {}))
        line = jm.jvm_line("/t/gc-7.log", busy, {"7": "java -Xmx1g a.Main"})
        self.assertEqual(("7", "a.Main", "-Xmx1g"), (line["pid"], line["main"], line["flags"]))
        self.assertEqual([line], jm.jvm_lines([("/t/gc-7.log", busy), ("/t/gc-8.log", None), ("/t/gc-9.log", quiet)],
                                             {"7": "java -Xmx1g a.Main"}))

    def test_the_gc_flag_is_added_once(self):
        added = jm.jdk_options_with_gc_log("-Xmx1g", "/d")
        self.assertEqual("-Xmx1g -Xlog:gc:file=/d/gc-%p.log:uptime,level,tags", added)
        self.assertIsNone(jm.jdk_options_with_gc_log(added, "/d"))

    def test_the_start_line_carries_the_remaining_calls_only_when_known(self):
        who = {"github_job": "t"}
        self.assertEqual({"kind": "job_start", "t": 1.0, "github_job": "t"}, jm.job_start_line(1.0, who, None))
        self.assertEqual(7, jm.job_start_line(1.0, who, {"remaining": 7})["rate_remaining"])

    def test_the_rate_limit_request_needs_a_token_and_core_is_picked(self):
        self.assertIsNone(jm.rate_limit_request(None))
        self.assertEqual("Bearer t", jm.rate_limit_request("t").get_header("Authorization"))
        self.assertEqual({"remaining": 1, "limit": 2, "used": None}, jm.core_limits({"remaining": 1, "limit": 2}))

    def test_the_artifact_slug_names_job_runner_and_finish_second(self):
        self.assertEqual("ci-metrics-job-42-5", jm.artifact_slug(None, None, 42, 5.9))
        self.assertEqual("ci-metrics-t-A-b-5", jm.artifact_slug("t", "A b", 42, 5.9))

    def test_the_metric_lines_skip_what_was_not_measured_and_end_with_job_end(self):
        end = {"kind": "job_end"}
        self.assertEqual([end], jm.metric_lines((None, []), (None, []), [], [], None, end))
        kinds = [l["kind"] for l in jm.metric_lines((["t"], [[1]]), (["c"], []), [{"kind": "jvm"}], [{"kind": "tests"}],
                                                    {"remaining": 3}, end)]
        self.assertEqual(["series", "procs", "jvm", "tests", "rate_limit", "job_end"], kinds)

    def test_gc_logs_are_kept_for_a_failed_job_or_on_request(self):
        self.assertTrue(jm.keeps_gc_logs({"CI_JOB_STATUS": "failure"}))
        self.assertTrue(jm.keeps_gc_logs({"CI_KEEP_GC_LOGS": "true"}))
        self.assertFalse(jm.keeps_gc_logs({"CI_JOB_STATUS": "success"}))


class Finish(unittest.TestCase):
    def test_finish_writes_every_kind_and_the_artifact_name(self):
        with tempfile.TemporaryDirectory() as temp:
            env = {"RUNNER_TEMP": temp, "GITHUB_JOB": "test", "RUNNER_NAME": "GitHub Actions 12",
                   "GITHUB_OUTPUT": os.path.join(temp, "out"), "CI_JOB_STATUS": "success"}
            with unittest.mock.patch.dict(os.environ, env, clear=False):
                os.environ.pop("CI_METRICS_FILE", None)
                os.environ.pop("CGROUP_SAMPLER_OUT", None)
                sampler = jm.sampler_out()
                with open(sampler + ".series", "w") as handle:
                    handle.write("t\tcpu_total\tcpu_busy\tpsi_mem_some_us\n100\t0\t0\t0\n105\t2000\t1000\t50000\n")
                with open(sampler + ".jvms", "w") as handle:
                    handle.write("4242\tjava -Xmx2g xsbt.boot.Boot\n")
                os.makedirs(jm.gc_dir())
                with open(os.path.join(jm.gc_dir(), "gc-4242.log"), "w") as handle:
                    handle.write(GC_LOG)
                out = io.StringIO()
                with redirect_stdout(out):
                    jm.finish(env=os.environ, root=temp)
                with open(jm.metrics_file()) as handle:
                    lines = [json.loads(line) for line in handle]
                with open(env["GITHUB_OUTPUT"]) as handle:
                    output = handle.read()
        kinds = [line["kind"] for line in lines]
        self.assertEqual(["series", "jvm", "job_end"], kinds)
        jvm = lines[1]
        self.assertEqual(("4242", "xsbt.boot.Boot", "-Xmx2g"), (jvm["pid"], jvm["main"], jvm["flags"]))
        self.assertEqual("GitHub Actions 12", lines[-1]["runner_name"])
        self.assertIn("name=ci-metrics-test-GitHub-Actions-12", output)
        self.assertIn("CPU 50% (10 CPU-s)", out.getvalue())
        self.assertIn("PSI mem some 1.0%", out.getvalue())

    def test_never_fails(self):
        out = io.StringIO()
        with unittest.mock.patch.object(jm, "finish", side_effect=RuntimeError("boom")), redirect_stdout(out):
            self.assertEqual(0, jm.main(["finish"]))
        self.assertIn("::warning::job metrics (finish) incomplete: boom", out.getvalue())

    def test_rate_limit_failure_is_none(self):
        def opener(*_, **__):
            raise OSError("offline")
        self.assertIsNone(jm.rate_limit("t", opener))
        self.assertIsNone(jm.rate_limit(""))


class FakeDarwinHost:
    """DarwinHost's readings, fixed: 3 s of user, 1 of nice, 2 of system, 4 idle; 1 GB of RAM, 256 MB free pages."""
    def cpu_ticks(self):
        return (300, 200, 400, 100)

    def available_pages(self):
        return 256 * 1024 * 1024 // ds.resource.getpagesize()

    def memsize(self):
        return 1 << 30

    def swap(self):
        return (2 << 20, 1 << 20)

    def pressure_level(self):
        return 2


class Darwin(unittest.TestCase):
    """macOS has no /proc: the series comes from Mach's ticks, in the Linux sampler's columns, so ci_trends and
    ci_timings read both alike."""

    def test_a_row_counts_busy_as_user_nice_and_system_over_all_ticks(self):
        row = dict(zip(ds.DARWIN_SERIES, ds.darwin_row(FakeDarwinHost(), 100, 0.5)))
        self.assertEqual((100, 1000, 600, 400, 200), (row["t"], row["cpu_total"], row["cpu_busy"], row["cpu_user"], row["cpu_sys"]))
        self.assertEqual((1 << 20, 256 * 1024, 2048, 1024, 2),
                         (row["mem_total_kb"], row["mem_avail_kb"], row["swap_total_kb"], row["swap_free_kb"], row["mem_pressure_level"]))

    def test_a_row_takes_the_clock_and_load_it_is_handed_and_blanks_what_cannot_be_read(self):
        class Silent(FakeDarwinHost):
            def memsize(self):
                return None

            def swap(self):
                return None

            def pressure_level(self):
                return 0
        row = dict(zip(ds.DARWIN_SERIES, ds.darwin_row(Silent(), 7.9, 1.256)))
        self.assertEqual((7, 1.26, "", "", "", ""), (row["t"], row["load1"], row["mem_total_kb"], row["swap_total_kb"],
                                                   row["swap_free_kb"], row["mem_pressure_level"]))
        self.assertEqual("1\t\t3\n", ds.row_line([1, "", 3]))

    def test_the_rounds_are_counted_or_endless_and_only_the_first_goes_unpaced(self):
        self.assertEqual([0, 1, 2], list(ds.rounds_of(3)))
        self.assertEqual([0, 1], list(itertools.islice(ds.rounds_of(None), 2)))
        slept = []
        pace = ds.paced(5, slept.append)
        for number in ds.rounds_of(3):
            pace(number)
        self.assertEqual([5, 5], slept)

    def test_the_sampler_writes_a_series_the_finish_reads(self):
        with tempfile.TemporaryDirectory() as temp, unittest.mock.patch.dict(os.environ, {"RUNNER_TEMP": temp}):
            os.environ.pop("CGROUP_SAMPLER_OUT", None)
            ds.darwin_sample(jm.sampler_out() + ".series", host=FakeDarwinHost(), rounds=3, sleep=lambda _: None)
            columns, rows = jm.table(jm.sampler_out() + ".series")
        self.assertEqual(list(ds.DARWIN_SERIES), columns)
        self.assertEqual(3, len(rows))

    def test_start_runs_the_darwin_sampler_on_macos_not_the_proc_one(self):
        ran, spawned = [], []
        with tempfile.TemporaryDirectory() as temp, unittest.mock.patch.dict(os.environ, {"RUNNER_TEMP": temp}), \
                redirect_stdout(io.StringIO()):
            os.environ.pop("CI_METRICS_FILE", None)
            env = dict(os.environ, GITHUB_ENV=os.path.join(temp, "env"))
            jm.start(env=env, run=lambda argv, **_: ran.append(argv), platform="darwin",
                     spawn=lambda argv, **_: spawned.append(argv))
        self.assertEqual([["darwin_sampler.py", "5"]], [[os.path.basename(argv[1]), argv[3]] for argv in spawned])
        self.assertFalse(any("cgroup-sampler.sh" in " ".join(argv) for argv in ran))

    @unittest.skipUnless(sys.platform == "darwin", "Mach's host_statistics: macOS only")
    def test_the_real_host_reads_sensible_figures(self):
        row = dict(zip(ds.DARWIN_SERIES, ds.darwin_row(ds.DarwinHost(), 100, 0.5)))
        self.assertGreater(row["cpu_total"], row["cpu_busy"])
        self.assertGreater(row["cpu_busy"], 0)
        self.assertGreater(row["mem_total_kb"], row["mem_avail_kb"])
        self.assertIn(row["mem_pressure_level"], (1, 2, 4))


class ReportPathsTest(unittest.TestCase):
    def test_the_paths_of_every_glob_are_sorted_and_unique(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            for name in ("b.xml", "a.xml"):
                with open(os.path.join(root, name), "w", encoding="utf-8") as out:
                    out.write("<testsuite/>")
            with unittest.mock.patch.object(jm, "_glob", side_effect=lambda r, p: [os.path.join(r, "b.xml"), os.path.join(r, "a.xml")]):
                self.assertEqual([os.path.join(root, "a.xml"), os.path.join(root, "b.xml")], jm._report_paths(root))


if __name__ == "__main__":
    unittest.main()
