"""scripts/sbt-warm, black-box (ported from sbt-warm-test.sh; sbt is a stub, sbt_warm_fixture.py):
a fresh checkout is seeded from the newest local build of a
main commit (never a branch's, never its own), and the commands reach this checkout's server.
Run: python3 scripts/sbt_warm_test.py
"""
from __future__ import annotations

import glob
import importlib.machinery
import importlib.util
import os
import subprocess
import unittest
from typing import Any

from sbt_warm_fixture import ROOT, SbtWarmCase, checkout_key


class SeedAndCommandsTest(SbtWarmCase):
    def test_a_fresh_checkout_is_seeded_and_its_commands_reach_its_own_server(self) -> None:
        fresh = self.worktree("fresh")
        done = self.warm(fresh, "worker/testOnly X", "web/compile")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("newest", self.text(fresh + "/worker/target/scala-3.x/zinc/from"), done.output)
        self.assertTrue(os.path.isdir(fresh + "/project/target"))
        self.assertEqual(f"{fresh}|--client worker/testOnly X; web/compile", self.calls()[-1])
        self.assertEqual(fresh, self.text(glob.glob(self.state + "/*.root")[0]))
        # 2026-10-14: the seed copied active.json, so sbt --client ran in the seed source's live server
        self.put(fresh + "/worker/src/s", "edited\n")
        self.warm(fresh, "worker/test")
        self.assertEqual(f"{fresh}|edited", self.text(self.path("sbt-sources")).splitlines()[-1])
        done = self.warm(fresh, "worker/test")
        self.assertIn(f"checkout {fresh}, server ", done.stderr)

    def test_an_it_run_without_mongodb_is_refused_naming_it_local(self) -> None:
        fresh = self.worktree("fresh")
        self.warm(fresh, "compile")
        before = len(self.calls())
        done = self.warm(fresh, "itAll")
        self.assertEqual(2, done.code, done.output)
        self.assertIn("scripts/it-local.sh 'itAll'", done.stderr)
        self.assertEqual(before, len(self.calls()))
        self.assertEqual(2, self.warm(fresh, "worker/IntegrationTest/testOnly X").code)
        self.warm(fresh, "IntegrationTest/compile")
        self.assertEqual("--client IntegrationTest/compile", self.last_call())
        self.warm(fresh, "itAll", env={"MONGODB_URI": "mongodb://x"})
        self.assertEqual("--client itAll", self.last_call())

    def test_a_test_command_fetches_missing_gitops_manifests_once(self) -> None:
        fresh = self.worktree("fresh")
        fetch = self.write("fresh/infra/bin/fetch-gitops",
                           '#!/bin/sh\necho fetched >> "%s/gitops-calls"; mkdir -p "$KINOWO_GITOPS_DEST"\n' % self.work)
        os.chmod(fetch, 0o755)
        self.warm(fresh, "compile")
        self.assertEqual("", self.text(self.path("gitops-calls")))
        self.warm(fresh, "testUnit")
        self.warm(fresh, "worker/testOnly deploy.X")
        self.assertEqual(["fetched"], self.text(self.path("gitops-calls")).splitlines())
        self.assertTrue(os.path.isdir(fresh + "/infra/kubernetes"))
        self.assertEqual("--client worker/testOnly deploy.X", self.last_call())

    def test_a_built_checkout_is_never_seeded_over(self) -> None:
        fresh = self.worktree("fresh")
        self.warm(fresh, "compile")
        self.put(fresh + "/worker/target/scala-3.x/zinc/from", "stale\n")
        self.warm(fresh, "compile")
        self.assertEqual("stale", self.text(fresh + "/worker/target/scala-3.x/zinc/from"))
        # 2026-10-19: e2e has test sources only, its Zinc state test-zinc alone: counted unbuilt, it was re-seeded
        os.makedirs(fresh + "/e2e/src")
        self.put(fresh + "/e2e/target/scala-3.x/test-zinc/from", "mine\n")
        os.makedirs(self.newest + "/e2e/target/scala-3.x/test-zinc")
        self.warm(fresh, "compile")
        self.assertEqual("mine", self.text(fresh + "/e2e/target/scala-3.x/test-zinc/from"))

class SeedSourcesTest(SbtWarmCase):
    def test_the_seed_is_the_nearest_build_head_contains_or_the_one_named(self) -> None:
        other = self.worktree("other")
        self.warm(other, "--seed", env={"KINOWO_SBT_WARM_SEED": self.path("old")})
        self.assertEqual("old", self.text(other + "/worker/target/scala-3.x/zinc/from"))
        # 2026-10-18: local main ran ahead of origin/main; the branch's own build is the nearest its HEAD contains
        past = self.worktree("past", "ahead")
        self.write("past/a", "a\nb\nc\nd\n")
        self.git(past, "commit", "-qam", "four")
        done = self.warm(past, "--seed")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("branch", self.text(past + "/worker/target/scala-3.x/zinc/from"))
        # a module new since the checkout was seeded is seeded on its own; the modules built stay
        self.put(self.newest + "/identity/target/scala-3.x/zinc/from", "newest\n")
        os.makedirs(other + "/identity/src")
        self.warm(other, "compile")
        self.assertEqual("newest old", self.text(other + "/identity/target/scala-3.x/zinc/from") + " " +
                         self.text(other + "/worker/target/scala-3.x/zinc/from"))

    def test_a_seed_drops_class_files_its_sources_analysis_never_produced(self) -> None:
        polluted = self.path("polluted")
        subprocess.run(["bash", "-c", '. "$1"; scratch_zinc_build "$2" worker tools/Kept.class', "_",
                        os.path.join(ROOT, "scripts/scratch-zinc.sh"), polluted], check=True)
        classes = polluted + "/worker/target/scala-3.x/classes/"
        for name, text in (("tools/Orphan.class", "orphan"), ("tools/Orphan.tasty", "orphan"), ("logback.xml", "r")):
            self.put(classes + name, text + "\n")
        clean = self.worktree("clean")
        self.warm(clean, "--seed", env={"KINOWO_SBT_WARM_SEED": polluted})
        seeded = clean + "/worker/target/scala-3.x/classes/"
        self.assertEqual(["Kept.class", "Kept.tasty"], sorted(os.listdir(seeded + "tools")))
        self.assertTrue(os.path.exists(seeded + "logback.xml"))

    def test_a_worktree_built_before_its_head_moved_is_no_seed_source(self) -> None:
        # 2026-12-12: the root checkout, fast-forwarded to main's newest commit and compiled six days before, won the
        # seed over the cache, and the lane compiled every module cold
        old = self.path("old")
        built = old + "/worker/target/scala-3.x/zinc/from"
        os.utime(built, (os.path.getmtime(built) - 3600,) * 2)
        self.git(old, "checkout", "-q", "--detach", self.head)
        stale = self.worktree("stale")
        self.warm(stale, "--seed")
        self.assertEqual("newest", self.text(stale + "/worker/target/scala-3.x/zinc/from"))
        # compiled once its HEAD moved, it is a build of that HEAD again (the seeded checkout gone: a plain `cp -R`, on
        # Linux, gave its copy a fresh mtime, and its name sorts after old's)
        self.git(self.main, "worktree", "remove", "--force", stale)
        self.put(built, "old\n")
        fresh = self.worktree("fresh")
        self.warm(fresh, "--seed")
        self.assertEqual("old", self.text(fresh + "/worker/target/scala-3.x/zinc/from"))

    def test_a_seed_leaves_no_active_json_naming_the_sources_server(self) -> None:
        idle = self.worktree("idle")
        self.warm(idle, "--seed")
        self.assertFalse(os.path.exists(idle + "/project/target/active.json"))

class UsageTest(SbtWarmCase):
    def test_help_no_command_and_bad_flags(self) -> None:
        done = self.warm(self.main, "--help")
        self.assertEqual(0, done.code)
        self.assertTrue(done.stdout.startswith("Purpose: sbt for agents, warm"), done.stdout[:200])
        self.assertIn("scripts/sbt-warm --stop ", done.stdout)
        self.assertEqual(done.stdout, self.warm(self.main).stdout)
        for n, (args, said) in enumerate(((["--local"], "no command to run"), (["--serve"], "--serve needs the command it serves"),
                           (["--exclusive", "me"], "--exclusive needs who runs it and the command"),
                           (["--ci", "--serve", "x"], "--ci cannot serve"))):
            done = self.warm(self.worktree(f"usage{n}"), *args)
            self.assertEqual(2, done.code, done.output)
            self.assertIn(f"[sbt-warm] {said}", done.stderr)
        self.assertEqual(checkout_key(self.main), checkout_key(os.path.realpath(self.main)))


def sbt_warm_module() -> Any:
    loader = importlib.machinery.SourceFileLoader("sbt_warm_under_test", os.path.join(ROOT, "scripts", "sbt-warm"))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


class DecisionsOverValuesTest(unittest.TestCase):
    def setUp(self) -> None:
        self.warm = sbt_warm_module()

    def test_what_git_printed_counts_only_when_it_succeeded(self) -> None:
        self.assertEqual(["/repo", ""], [self.warm.git_answer(0, "/repo\n"), self.warm.git_answer(128, "fatal\n")])

    def test_the_state_and_sbt_cache_are_the_environments_or_under_the_home(self) -> None:
        self.assertEqual(("/state", "/cache"), self.warm.directories({"KINOWO_SBT_WARM_STATE": "/state", "KINOWO_SBT_CACHE": "/cache"}, "/h"))
        self.assertEqual(("/h/.cache/kinowo-sbt-warm", "/h/.cache/sbt-movies-cache"), self.warm.directories({}, "/h"))

    def test_temporary_files_go_to_the_directory_given_for_the_shell_and_the_jvm(self) -> None:
        self.assertEqual({"TMPDIR": "/v/tmp", "SBT_OPTS": "-Xss4m -Djava.io.tmpdir=/v/tmp"},
                         self.warm.temporary_directory({"SBT_OPTS": "-Xss4m", "TMPDIR": "/var/x"}, "/v/tmp"))
        self.assertEqual({"TMPDIR": "/v/tmp", "SBT_OPTS": "-Djava.io.tmpdir=/v/tmp"}, self.warm.temporary_directory({}, "/v/tmp"))

    def test_ci_sbt_is_the_one_beside_it_unless_the_environment_names_another(self) -> None:
        self.assertEqual(["/x/ci-sbt", os.path.join(ROOT, "scripts", "ci-sbt")],
                         [self.warm.ci_sbt_path({"KINOWO_CI_SBT": "/x/ci-sbt"}), self.warm.ci_sbt_path({})])


if __name__ == "__main__":
    unittest.main()
