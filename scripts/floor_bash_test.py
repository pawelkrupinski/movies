#!/usr/bin/env python3
"""scripts/floor-bash, black-box: which bash is the floor -- a system bash 3 (macOS's /bin/bash), else the kept 3.2.57
build -- and a host with neither (Linux: ci-runner's landing checks) answering exit 1 with the fix, never another bash.
The system bash and the build are stubs reporting the version given; --install's build runs over stubs too (a tarball
whose configure records how it was called, a `make` that installs a bash reporting 3.2.57 where its prefix says), never
the real ~1 min build. Passed unchanged on the bash tool and on its Python rewrite.
Run: python3 scripts/floor_bash_test.py"""
from __future__ import annotations

import hashlib
import importlib.machinery
import importlib.util
import os
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
import threading
import unittest
from typing import List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.realpath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402
from harness.cli_harness import Done, ToolCase  # noqa: E402

ROOT = cli_harness.ROOT
HEADER = "Purpose: The floor bash: the oldest bash every script tool promises to run under -- macOS's /bin/bash, gnu bash 3.2.57 -- found or built, its path printed"
STUB_MAKE = """#!/bin/sh
echo "make $*" >> "$MAKE_CALLS"
case " $* " in
  *" install "*) for a in "$@"; do case "$a" in prefix=*) p="${a#prefix=}" ;; esac; done
                 mkdir -p "$p/bin"; printf '#!/bin/sh\\necho 3.2.57\\n' > "$p/bin/bash"; chmod +x "$p/bin/bash" ;;
  *) sleep 1; [ -z "${FLOOR_MAKE_FAIL:-}" ] || { echo "mv: cannot stat 'newversion.h': No such file or directory"; exit 2; } ;;
esac
"""
STUB_CONFIGURE = """#!/bin/sh
{ echo "args: $*"; echo "CC=$CC"; echo "CC_FOR_BUILD=$CC_FOR_BUILD"; echo "CFLAGS=$CFLAGS"; echo "cwd=$(basename "$PWD")"
  echo "sub2006=$([ -f support/config.sub.2006 ] && echo yes || echo no) sub=$([ -x support/config.sub ] && echo exec || echo no)"
  echo "sub says: $(support/config.sub x86_64-unknown-linux-gnu)"; } > "$CONFIGURE_LOG"
"""


def write_executable(path: str, text: str) -> None:
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w") as f:
        f.write(text)
    os.chmod(path, 0o755)


class FloorBashCase(ToolCase):
    TOOL = cli_harness.tool_path("scripts/floor-bash")

    def setUp(self) -> None:
        super().setUp()
        self.system = self.path("system-bash")
        self.build = self.path("build")
        self.fake_bash(self.system, "3.2.57")

    def fake_bash(self, path: str, version: str) -> None:
        write_executable(path, f"#!/bin/sh\necho {version}\n")

    def floor(self, *args: str, **extra: Optional[str]) -> Done:
        return self.run_tool(*args, env={"FLOOR_BASH_SYSTEM": self.system, "FLOOR_BASH_DIR": self.build, **extra})


class FindingTest(FloorBashCase):
    def test_a_system_bash_3_is_the_floor(self):
        done = self.floor()
        self.assertEqual((0, f"{self.system}\n", ""), (done.code, done.stdout, done.stderr))

    def test_a_bash_5_is_never_the_floor_the_fix_is_named(self):
        self.fake_bash(self.system, "5.2.21")
        done = self.floor()
        self.assertEqual((1, ""), (done.code, done.stdout))
        self.assertEqual(f"floor-bash: no bash 3.2.57 here ({self.system} is bash 5.2.21, none built in {self.build}) "
                         "-- build it once: scripts/floor-bash --install (~1 min; cc, make, bison, curl)\n", done.stderr)

    def test_a_missing_system_bash_is_a_question_mark(self):
        os.remove(self.system)
        self.assertIn(f"({self.system} is bash ?, none built", self.floor().stderr)

    def test_the_kept_3_2_57_build_is_the_floor_when_the_system_has_none(self):
        self.fake_bash(self.system, "5.2.21")
        self.fake_bash(f"{self.build}/bin/bash", "3.2.57")
        done = self.floor()
        self.assertEqual((0, f"{self.build}/bin/bash\n", ""), (done.code, done.stdout, done.stderr))

    def test_a_build_of_another_3_2_is_not(self):
        self.fake_bash(self.system, "5.2.21")
        self.fake_bash(f"{self.build}/bin/bash", "3.2.48")
        self.assertEqual(1, self.floor().code)

    def test_install_does_not_build_when_a_floor_is_found(self):
        done = self.floor("--install")
        self.assertEqual((0, f"{self.system}\n", ""), (done.code, done.stdout, done.stderr))

    def test_help_is_the_header(self):
        for flag in ("-h", "--help"):
            done = self.floor(flag)
            self.assertEqual((0, ""), (done.code, done.stderr))
            self.assertTrue(done.stdout.startswith(HEADER + "\n"), done.stdout)
            self.assertIn("  scripts/floor-bash --install    # the same, building it first where there is none (~1 min once; cc, make, bison, curl)\n", done.stdout)
            self.assertTrue(done.stdout.endswith("-- on GitHub Actions also as an `::error title=floor bash` annotation.\n"), done.stdout[-200:])

    def test_an_unknown_argument_is_a_usage_error(self):
        done = self.floor("--nope")
        self.assertEqual((64, "", "floor-bash: unknown argument --nope\n"), (done.code, done.stdout, done.stderr))


class InstallTest(FloorBashCase):
    def setUp(self) -> None:
        super().setUp()
        self.fake_bash(self.system, "5.2.21")
        source = self.path("src", "bash-3.2.57")
        write_executable(f"{source}/configure", STUB_CONFIGURE)
        write_executable(f"{source}/support/config.sub", "#!/bin/sh\necho \"$1\"\n")
        self.tarball = self.path("bash.tar.gz")
        with tarfile.open(self.tarball, "w:gz") as tar:
            tar.add(source, arcname="bash-3.2.57")
        with open(self.tarball, "rb") as f:
            self.sha = hashlib.sha256(f.read()).hexdigest()
        tools = self.path("tools")
        write_executable(f"{tools}/cc", "#!/bin/sh\necho x86_64-linux-gnu\n")
        write_executable(f"{tools}/bison", "#!/bin/sh\nexit 0\n")
        write_executable(f"{tools}/make", STUB_MAKE)
        self.cache = self.path("cache", "bash-3.2.57")
        self.make_calls = self.path("make-calls")
        self.configure_log = self.path("configure.log")
        self.write("make-calls", "")

    def install(self, **extra: Optional[str]) -> Done:
        env = {"PATH": f"{self.path('tools')}{os.pathsep}{self.env()['PATH']}", "MAKE_CALLS": self.make_calls,
               "CONFIGURE_LOG": self.configure_log, "FLOOR_BASH_DIR": self.cache,
               "FLOOR_BASH_TARBALL_URL": f"file://{self.tarball}", "FLOOR_BASH_TARBALL_SHA256": self.sha,
               "FETCH_RETRY": "1", "FETCH_RETRY_MAX_TIME": "5", **extra}
        return self.floor("--install", **env)

    def builds_left(self) -> List[str]:
        return [n for n in os.listdir(os.path.dirname(self.cache)) if ".build." in n]

    def make_lines(self) -> List[str]:
        return self.read("make-calls").splitlines()

    def test_the_build_is_serial_and_lands_whole(self):
        done = self.install()
        self.assertEqual((0, f"{self.cache}/bin/bash\n"), (done.code, done.stdout), done.output)
        self.assertEqual(["make -s -j1"], [c for c in self.make_lines() if "install" not in c])
        self.assertEqual(1, len([c for c in self.make_lines() if c.startswith(f"make -s install prefix={self.cache}.build.")]))
        self.assertEqual([], self.builds_left())
        self.assertEqual(f"{self.cache}/bin/bash\n", self.floor(FLOOR_BASH_DIR=self.cache).stdout)

    def test_the_old_source_is_configured_as_the_c_it_was_written_in(self):
        self.assertEqual(0, self.install().code)
        log = self.read("configure.log").splitlines()
        self.assertEqual([f"args: --quiet --prefix={self.cache} --build=x86_64-unknown-linux-gnu --without-bash-malloc --disable-nls",
                          "CC=cc -std=gnu89 -w", "CC_FOR_BUILD=cc -std=gnu89 -w", "CFLAGS=-O2", "cwd=bash-3.2.57",
                          "sub2006=yes sub=exec", "sub says: x86_64-unknown-linux-gnu"], log)

    def test_a_kept_build_is_not_built_again(self):
        self.assertEqual(0, self.install().code)
        before = self.make_lines()
        self.assertEqual(0, self.install().code)
        self.assertEqual(before, self.make_lines())

    def test_two_builders_at_once_one_builds_and_the_other_finds_its_build(self):
        results: List[Done] = []
        threads = [threading.Thread(target=lambda: results.append(self.install())) for _ in range(2)]
        for t in threads:
            t.start()
        for t in threads:
            t.join()
        self.assertEqual([0, 0], [r.code for r in results])
        self.assertEqual([f"{self.cache}/bin/bash\n"] * 2, [r.stdout for r in results])
        self.assertEqual(1, len([c for c in self.make_lines() if "install" not in c]), "one build")

    def test_a_failing_build_names_its_step_exit_and_last_line_and_leaves_nothing(self):
        done = self.install(FLOOR_MAKE_FAIL="1")
        self.assertEqual((1, ""), (done.code, done.stdout))
        self.assertIn("floor-bash: building bash 3.2.57 failed at make (exit 2): mv: cannot stat 'newversion.h': No such file or directory\n", done.stderr)
        self.assertIn("mv: cannot stat 'newversion.h'", done.stderr.split("floor-bash: building")[0], "the log's tail comes first")
        self.assertFalse(os.path.exists(self.cache))
        self.assertEqual([], self.builds_left())
        self.assertNotIn("::error", done.stderr)

    def test_on_github_actions_a_failure_is_also_an_annotation(self):
        done = self.install(FLOOR_MAKE_FAIL="1", GITHUB_ACTIONS="true")
        self.assertIn("::error title=floor bash::building bash 3.2.57 failed at make (exit 2): mv: cannot stat 'newversion.h': No such file or directory\n", done.stderr)

    def test_a_tarball_failing_its_checksum_fails_at_fetch(self):
        done = self.install(FLOOR_BASH_TARBALL_SHA256="0" * 64)
        self.assertEqual((1, ""), (done.code, done.stdout))
        self.assertIn("floor-bash: building bash 3.2.57 failed at fetch (exit 1)\n", done.stderr)
        self.assertEqual([], self.builds_left())
        self.assertEqual([], self.make_lines())

    def test_a_build_reporting_another_version_is_no_floor(self):
        write_executable(self.path("tools", "make"), STUB_MAKE.replace("echo 3.2.57", "echo 3.2.48"))
        done = self.install()
        self.assertEqual(1, done.code)
        self.assertIn("floor-bash: the build reports bash 3.2.48, not 3.2.57\n", done.stderr)
        self.assertIn("floor-bash: building bash 3.2.57 failed at version (exit 1)\n", done.stderr)
        self.assertFalse(os.path.exists(self.cache))

    def test_a_missing_tool_is_named_before_anything_is_built(self):
        bare = self.path("bare")
        os.makedirs(bare)
        for tool in ("make", "curl", "bison", "mktemp", "tar", "sha256sum", "dirname", "getconf", "rm", "python3", "bash"):
            found = shutil.which(tool, path=self.env()["PATH"] + os.pathsep + self.path("tools"))
            if found:
                os.symlink(found, os.path.join(bare, tool))
        done = self.floor("--install", PATH=bare)
        self.assertEqual((1, ""), (done.code, done.stdout))
        self.assertEqual("floor-bash: --install needs cc\n", done.stderr)


def floor_module():
    loader = importlib.machinery.SourceFileLoader("floor_bash_under_test", os.path.join(ROOT, "scripts", "floor-bash"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


class MissingToolTest(unittest.TestCase):
    def test_the_first_tool_not_available_is_named_in_the_order_given(self):
        floor = floor_module()
        self.assertEqual(["make", None], [floor.first_absent({"cc": True, "make": False, "bison": False}),
                                          floor.first_absent({"cc": True, "make": True})])

    def test_a_tool_is_missing_when_the_path_does_not_give_it(self):
        floor = floor_module()
        with tempfile.TemporaryDirectory() as bare:
            self.assertEqual("cc", floor.missing_tool(bare))


class OneFloorEverywhereTest(unittest.TestCase):
    def read(self, relative: str) -> str:
        with open(os.path.join(ROOT, relative)) as f:
            return f.read()

    def test_the_landing_checks_step_says_which_hook_check_it_failed(self):
        self.assertIn("pre-push floor FAILED", self.read(".github/actions/install-floor-bash/action.yml"))

    def test_the_macos_step_runs_the_self_tests_under_the_floors_bash(self):
        self.assertIn('scripts/run-script-tests --bash "$(scripts/floor-bash)"', self.read(".github/workflows/tool-self-tests.yml"))

    def test_the_landing_checks_tools_build_it(self):
        self.assertIn("uses: ./.github/actions/install-floor-bash", self.read(".github/actions/hook-tools/action.yml"))


if __name__ == "__main__":
    unittest.main()
