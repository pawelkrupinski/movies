#!/usr/bin/env python3
"""scripts/ci/pull-pinned-image.sh, black-box, against a stub `docker` whose registries serve, refuse, stall or hand
over the wrong bytes on cue. Ported from pull-pinned-image-test.sh; the same cases hold the shell tool and its Python
rewrite (cli_harness.tool_path)."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from typing import Callable, List, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pull_pinned_image as puller  # noqa: E402

TOOL = cli_harness.tool_path("scripts/ci/pull_pinned_image.py", "scripts/ci/pull-pinned-image.sh")
DIGEST = "sha256:" + "a" * 64
GHCR = f"ghcr.io/owner/mongo@{DIGEST}"
GCR = f"mirror.gcr.io/library/mongo@{DIGEST}"
HUB = f"docker.io/library/mongo@{DIGEST}"

# STUB_GHCR / STUB_GCR / STUB_HUB: `up` serves the pull, `down` refuses it, `stalls` never ends it, `slow` serves it
# after STUB_SLOW_SECONDS (3), `wrong` serves an image whose RepoDigests name another digest; STUB_GHCR=private refuses a logged-in pull and serves an anonymous one.
# STUB_DAEMON_MIRROR is the daemon's own Docker Hub mirror. A `login` records what it read on stdin in $STUB_LOGIN.
DOCKER = r"""#!/usr/bin/env bash
printf '%s\n' "$*" >> "$STUB_LOG"
ref="${*: -1}"
state() { case "$1" in ghcr.io/*) echo "${STUB_GHCR:-up}" ;; mirror.gcr.io/*) echo "${STUB_GCR:-up}" ;; *) echo "${STUB_HUB:-up}" ;; esac; }
case "$1" in
  pull)
    case "$(state "$ref")" in
      down) exit 1 ;;
      stalls) exec sleep 600 ;;
      slow) sleep "${STUB_SLOW_SECONDS:-3}" ;;
      private) [ -e "$STUB_LOG.loggedin" ] && exit 1 ;;
    esac
    echo "$ref" >> "$STUB_LOG.pulled"; exit 0 ;;
  image)
    grep -qxF -- "$ref" "$STUB_LOG.pulled" 2>/dev/null || exit 1
    [ "$(state "$ref")" = wrong ] && { echo "${ref%@*}@sha256:$(printf 'b%.0s' $(seq 64))"; exit 0; }
    echo "$ref"; exit 0 ;;
  info) [ -n "${STUB_DAEMON_MIRROR:-}" ] && echo "$STUB_DAEMON_MIRROR"; exit 0 ;;
  login) cat >> "$STUB_LOGIN"; [ "$2" = ghcr.io ] && : > "$STUB_LOG.loggedin"; exit 0 ;;
  logout) rm -f "$STUB_LOG.loggedin"; exit 0 ;;
esac
exit 0
"""


class PullPinnedImageTest(cli_harness.ToolCase):
    TOOL = TOOL

    def setUp(self) -> None:
        super().setUp()
        docker = self.write(".fakes/bin/docker", DOCKER)
        os.chmod(docker, 0o755)
        pins = self.write("pins.tsv", f"# a comment\nmongo\tdocker.io/library/mongo:8.3.17@{DIGEST}\tghcr.io/owner/mongo\n")
        self.log = self.path("log")
        self.login = self.path("login")
        self.base = {"PINNED_IMAGES": pins, "STUB_LOG": self.log, "STUB_LOGIN": self.login,
                     "PINNED_IO_PRESSURE": self.path("no-pressure-file")}
        self.err = ""

    def pull(self, *args: str, quick: bool = True, **env: str) -> str:
        """The tool pulling `mongo`: "<exit status> <stdout>"; its stderr in self.err, docker's calls in self.log."""
        self.write("log", "")
        self.write("login", "")
        for leftover in (self.log + ".pulled", self.log + ".loggedin"):
            if os.path.exists(leftover):
                os.remove(leftover)
        bounds = {"PINNED_PULL_SECONDS": "1", "PINNED_GHCR_PULL_SECONDS": "1"} if quick else {}
        done = self.run_tool("mongo", *args, env={**self.base, **bounds, **env})
        self.err = done.stderr
        return f"{done.code} {done.stdout.strip()}".strip()

    def logged(self) -> List[str]:
        return self.read("log").splitlines()

    def pulls(self) -> str:
        return " ".join(line[len("pull -q "):] for line in self.logged() if line.startswith("pull"))

    def count(self, prefix: str, lines: Optional[List[str]] = None) -> int:
        return sum(1 for line in (self.logged() if lines is None else lines) if line.startswith(prefix))

    def errors(self, prefix: str) -> int:
        return self.count(prefix, self.err.splitlines())

    def mentions(self, text: str) -> int:
        return sum(1 for line in self.logged() if text in line)

    # the pin

    def test_the_pins_fields_read_without_pulling(self) -> None:
        fields = [self.run_tool("--pin", "mongo", f, env=self.base).stdout.strip()
                  for f in ("repository", "tag", "digest", "mirror", "image")]
        self.assertEqual(["docker.io/library/mongo", "8.3.17", DIGEST, "ghcr.io/owner/mongo",
                          f"docker.io/library/mongo:8.3.17@{DIGEST}"], fields)

    def test_an_unknown_pin_name_is_refused(self) -> None:
        done = self.run_tool("--pin", "redis", "tag", env=self.base)
        self.assertEqual(1, done.code, done.output)
        self.assertIn("pins no image named redis", done.stderr)

    def test_an_unknown_field_and_a_short_pin_line_are_usage_errors(self) -> None:
        self.assertEqual(64, self.run_tool("--pin", "mongo", "colour", env=self.base).code)
        self.assertEqual(64, self.run_tool("--pin", "mongo", env=self.base).code)

    def test_no_name_or_a_command_without_its_separator_is_a_usage_error(self) -> None:
        self.assertEqual(64, self.run_tool(env=self.base).code)
        self.assertEqual(64, self.run_tool("mongo", "echo", env=self.base).code)
        self.assertEqual(64, self.run_tool("mongo", "--", env=self.base).code)

    def test_a_pin_naming_no_sha256_digest_is_refused(self) -> None:
        self.base["PINNED_IMAGES"] = self.write("bad.tsv", "mongo\tdocker.io/library/mongo:8.3.17@md5:abc\tghcr.io/o/m\n")
        self.assertEqual("1", self.pull())
        self.assertIn("::error::mongo's pin names no sha256 digest (md5:abc)", self.err)

    # GHCR first

    def test_the_ghcr_mirror_serves_the_pinned_digest_first_pulling_nothing_else(self) -> None:
        self.assertEqual(f"0 {GHCR}", self.pull())
        self.assertEqual(GHCR, self.pulls())
        self.assertIn(f"mongo: {GHCR}", self.err)

    def test_logged_in_to_ghcr_with_the_jobs_token_as_the_actor_on_stdin_only(self) -> None:
        self.assertEqual(f"0 {GHCR}", self.pull(GHCR_TOKEN="tok", GITHUB_ACTOR="me"))
        self.assertEqual("tok", self.read("login"))
        self.assertEqual(1, self.count("login ghcr.io -u me --password-stdin"))
        self.assertEqual(0, self.mentions("tok"))

    def test_without_a_token_ghcr_is_pulled_anonymously(self) -> None:
        self.pull()
        self.assertEqual(0, self.count("login"))

    def test_a_token_ghcr_refuses_leaves_the_last_try_anonymous_after_a_logout(self) -> None:
        self.assertEqual(f"0 {GHCR}", self.pull(STUB_GHCR="private", GHCR_TOKEN="tok"))
        self.assertEqual(1, self.count("logout ghcr.io"))

    # the fallbacks

    def test_a_ghcr_that_refuses_falls_back_to_mirror_gcr_io_after_its_tries_saying_so(self) -> None:
        self.assertEqual(f"0 {GCR}", self.pull(STUB_GHCR="down"))
        self.assertEqual(f"{GHCR} {GHCR} {GCR}", self.pulls())
        self.assertEqual(1, self.errors("::warning::mongo: the GHCR mirror (ghcr.io/owner/mongo) did not serve"))

    def test_a_ghcr_pull_that_stalls_is_bounded_and_falls_back_too(self) -> None:
        self.assertEqual(f"0 {GCR}", self.pull(STUB_GHCR="stalls"))
        self.assertEqual(2, sum(1 for line in self.err.splitlines() if "stalled past 1s" in line), self.err)

    def test_ghcr_and_mirror_gcr_io_both_failing_falls_back_to_docker_hub(self) -> None:
        # run 44526198751
        self.assertEqual(f"0 {HUB}", self.pull(STUB_GHCR="down", STUB_GCR="stalls"))

    def test_docker_hub_logged_in_as_the_ci_account_its_token_on_stdin_only(self) -> None:
        self.assertEqual(f"0 {HUB}", self.pull(STUB_GHCR="down", STUB_GCR="down", DOCKERHUB_USERNAME="ci-user",
                                               DOCKERHUB_TOKEN="s3cret"))
        self.assertEqual("s3cret", self.read("login"))
        self.assertEqual(1, self.count("login docker.io -u ci-user --password-stdin"))
        self.assertEqual(0, self.mentions("s3cret"))

    def test_docker_hub_without_its_token_is_pulled_anonymously(self) -> None:
        self.pull(STUB_GHCR="down", STUB_GCR="down")
        self.assertEqual(0, self.count("login"))

    def test_no_source_serving_it_fails_naming_the_pin_as_an_error(self) -> None:
        self.assertEqual("1", self.pull(STUB_GHCR="down", STUB_GCR="down", STUB_HUB="down"))
        self.assertEqual(1, self.errors(f"::error::no source served mongo (docker.io/library/mongo@{DIGEST})"))

    # Identity takes #952 (run 49081922632, takes-drift (spain)): every source stalled to its bound because the runner's
    # own disk was starved (I/O pressure full ~86% over 5 min, ~4 MB/s written; a healthy job's 5-min peak was <= 9.3%)
    def test_no_source_serving_it_on_a_starved_disk_names_the_runner_not_the_registries(self) -> None:
        pressure = self.write("pressure", "some avg10=99.00 avg60=97.10 avg300=90.33 total=1\n"
                                          "full avg10=96.50 avg60=91.20 avg300=85.80 total=1\n")
        stalled = {"STUB_GHCR": "down", "STUB_GCR": "down", "STUB_HUB": "down"}
        self.assertEqual("1", self.pull(PINNED_IO_PRESSURE=pressure, **stalled))
        self.assertEqual(1, self.errors("::error::UNKNOWN: the runner's disk was starved while mongo was pulled "
                                        "(I/O pressure full avg300 85.8%"), self.err)
        self.assertEqual(1, self.errors(f"::error::no source served mongo (docker.io/library/mongo@{DIGEST})"))

    def test_no_source_serving_it_on_a_healthy_disk_blames_no_disk_but_says_its_pressure(self) -> None:
        pressure = self.write("pressure", "some avg10=1.00 avg60=4.00 avg300=7.00 total=1\n"
                                          "full avg10=0.50 avg60=3.00 avg300=6.40 total=1\n")
        self.assertEqual("1", self.pull(PINNED_IO_PRESSURE=pressure, STUB_GHCR="down", STUB_GCR="down", STUB_HUB="down"))
        self.assertEqual(0, self.errors("::error::UNKNOWN:"), self.err)
        self.assertIn("I/O pressure full avg300 6.4%", self.err)

    # Identity model convergence #1972 (run 49088212485, order-independence-p01-pass1 (united-kingdom)): a runner whose
    # disk wrote ~10-30 MB/s at I/O pressure full 80-100% from its first sample (a healthy one: ~200 MB/s, under 50%).
    # Every source's pull was killed at its bound and the next started over, so 6 min of pulling landed nothing.
    def test_a_pull_on_a_starved_disk_is_not_killed_at_its_bound_but_waits_for_the_disk(self) -> None:
        pressure = self.write("pressure", "some avg10=99.00 avg60=97.10 avg300=90.33 total=1\n"
                                          "full avg10=96.50 avg60=91.20 avg300=63.40 total=1\n")
        slow = {"STUB_GHCR": "slow", "STUB_GCR": "slow", "STUB_HUB": "slow", "STUB_SLOW_SECONDS": "3"}
        self.assertEqual(f"0 {GHCR}", self.pull(PINNED_IO_PRESSURE=pressure, PINNED_STARVED_PULL_SECONDS="30", **slow),
                         self.err)
        self.assertEqual(GHCR, self.pulls())
        self.assertEqual(0, sum(1 for line in self.err.splitlines() if "stalled past" in line), self.err)
        self.assertIn("the runner's disk is starved (I/O pressure full avg60 91.2%): the pull keeps going", self.err)

    def test_a_pull_on_a_starved_disk_still_ends_at_the_starved_bound(self) -> None:
        pressure = self.write("pressure", "full avg10=96.50 avg60=91.20 avg300=63.40 total=1\n")
        self.assertEqual("1", self.pull(PINNED_IO_PRESSURE=pressure, PINNED_STARVED_PULL_SECONDS="2",
                                        PINNED_GHCR_ATTEMPTS="1", STUB_GHCR="stalls", STUB_GCR="down", STUB_HUB="down"))
        self.assertEqual(1, sum(1 for line in self.err.splitlines() if "stalled past 2s" in line), self.err)

    def test_a_slow_pull_on_a_healthy_disk_is_killed_at_its_bound_as_a_stalled_registry(self) -> None:
        pressure = self.write("pressure", "full avg10=0.50 avg60=3.00 avg300=6.40 total=1\n")
        self.assertEqual(f"0 {GCR}", self.pull(PINNED_IO_PRESSURE=pressure, STUB_GHCR="slow", STUB_GCR="up"))
        self.assertEqual(2, sum(1 for line in self.err.splitlines() if "stalled past 1s" in line), self.err)

    def test_an_image_whose_digest_is_not_the_pin_is_refused_and_the_next_source_tried(self) -> None:
        self.assertEqual(f"0 {GCR}", self.pull(STUB_GHCR="wrong", PINNED_GHCR_ATTEMPTS="1"))
        self.assertEqual(1, self.errors(f"::error::{GHCR} was pulled but does not carry {DIGEST}"))

    # already here, the daemon's mirror

    def test_an_image_already_here_is_used_as_it_is_nothing_pulled(self) -> None:
        self.write("log", "")
        self.write("log.pulled", GCR + "\n")
        done = self.run_tool("mongo", env=self.base)
        self.assertEqual((0, GCR), (done.code, done.stdout.strip()), done.output)
        self.assertEqual(0, self.count("pull"))

    def test_a_daemon_with_a_docker_hub_mirror_pulls_docker_hubs_name_first_through_it(self) -> None:
        self.assertEqual(f"0 {HUB}", self.pull(STUB_DAEMON_MIRROR="http://mirror.internal:3012/"))
        self.assertEqual(HUB, self.pulls())

    # -- command

    def test_a_command_runs_after_the_pull_with_the_ref_in_pinned_image(self) -> None:
        self.assertEqual(f"0 ran {GHCR}", self.pull("--", "bash", "-c", 'echo ran "$PINNED_IMAGE"'))

    def test_a_command_does_not_run_when_the_pull_failed(self) -> None:
        self.assertEqual("1", self.pull("--", "echo", "ran", STUB_GHCR="down", STUB_GCR="down", STUB_HUB="down"))

    def test_the_commands_exit_status_is_the_tools(self) -> None:
        self.assertEqual("3", self.pull("--", "sh", "-c", "exit 3"))


class PinInTest(unittest.TestCase):
    def test_the_named_rows_image_and_mirror_cells_are_its_pin(self) -> None:
        pin = puller.pin_in("a\tx:1@sha256:d\tghcr.io/o/x\nb\ty:2\n", "b", "pins.tsv")
        self.assertEqual(("y:2", ""), (pin.image, pin.mirror))

    def test_a_name_no_row_carries_is_refused_naming_the_file(self) -> None:
        with self.assertRaisesRegex(puller.Refused, "pins.tsv pins no image named z"):
            puller.pin_in("a\tx\n", "z", "pins.tsv")


class AnsweringDocker(puller.Docker):
    """A daemon that pulls and says the image carries the pin's digest."""

    def __init__(self) -> None:
        super().__init__({})

    def call(self, argv: Sequence[str], seconds: Optional[float] = None, stdin: Optional[str] = None) -> int:
        return 0

    def pull(self, ref: str, seconds: float, keep_going: Callable[[float], bool]) -> int:
        return 0

    def output(self, argv: Sequence[str]) -> str:
        return f"docker.io/library/mongo@{DIGEST}\n"


class StarvedDiskTest(unittest.TestCase):
    STARVED = "some avg10=99.00 avg60=97.10 avg300=90.33 total=1\nfull avg10=96.50 avg60=91.20 avg300=63.40 total=1\n"

    def test_a_starved_disk_within_the_bound_keeps_the_pull(self) -> None:
        self.assertTrue(puller.keep_pulling(self.STARVED, waited=60, bound=360))

    def test_past_the_bound_the_pull_ends_however_starved(self) -> None:
        self.assertFalse(puller.keep_pulling(self.STARVED, waited=360, bound=360))

    def test_a_healthy_disk_or_no_pressure_file_ends_the_pull(self) -> None:
        self.assertFalse(puller.keep_pulling("full avg10=0.50 avg60=49.90 avg300=6.40 total=1\n", waited=60, bound=360))
        self.assertFalse(puller.keep_pulling("", waited=60, bound=360))


class PullClockTest(unittest.TestCase):
    def test_the_pull_reports_the_seconds_the_injected_clock_counted(self) -> None:
        ticks = iter([100.0, 107.9])
        pin = puller.Pin("library/mongo:8@" + DIGEST, "ghcr.io/owner/mongo")
        said = io.StringIO()
        with contextlib.redirect_stderr(said):
            pulled = puller.Puller("mongo", pin, {}, AnsweringDocker(), lambda: next(ticks)).pull(GHCR, 60)
        self.assertTrue(pulled)
        self.assertIn(f"the pull of {GHCR} ended (status 0) after 7s", said.getvalue())


class DockerCodesTest(unittest.TestCase):
    def test_a_timeout_is_124_a_missing_binary_127_and_no_input_reads_dev_null(self) -> None:
        import subprocess
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        import pull_pinned_image as pull
        self.assertEqual(124, pull.failure_code(subprocess.TimeoutExpired("docker", 1)))
        self.assertEqual(127, pull.failure_code(FileNotFoundError("docker")))
        self.assertIsNone(pull.stdin_of("text"))
        self.assertEqual(subprocess.DEVNULL, pull.stdin_of(None))


if __name__ == "__main__":
    unittest.main()
