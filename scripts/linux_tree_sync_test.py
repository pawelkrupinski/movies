#!/usr/bin/env python3
"""linux-tree-sync.py: a checkout's files copied into one stable tree, the copy kept in step with it.

    python3 scripts/linux_tree_sync_test.py
"""
import importlib.util
import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, str(pathlib.Path(__file__).with_name("lib")))
from harness.cli_harness import scratch_git, scratch_repo  # noqa: E402
from seams.tool_files import Files  # noqa: E402

SCRIPT = pathlib.Path(__file__).with_name("linux-tree-sync.py")
# under the pre-push hook a GIT_DIR would point the tool at the shared repository, not the scratch one
CLEAN_ENV = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}


def tool():
    spec = importlib.util.spec_from_file_location("linux_tree_sync_tool", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def git(repo, *args):
    """cli_harness' scratch_git, never a raw git (SharedMachineStateLintSpec)."""
    scratch_git(str(repo), *args)


def sync(root, dest, env=CLEAN_ENV):
    return subprocess.run([sys.executable, str(SCRIPT), str(root), str(dest)], capture_output=True, text=True, timeout=60,
                          env=env)


def files(tree):
    return sorted(str(p.relative_to(tree)) for p in tree.rglob("*") if p.is_file() or p.is_symlink())


class LinuxTreeSyncTest(unittest.TestCase):
    def setUp(self):
        self.tmp = pathlib.Path(tempfile.mkdtemp())
        self.repo, self.dest = self.tmp / "repo", self.tmp / "slot"
        scratch_repo(str(self.repo))
        (self.repo / "scripts").mkdir()
        (self.repo / "scripts/a.sh").write_text("echo a\n")
        (self.repo / "scripts/a.sh").chmod(0o755)
        (self.repo / "test/resources/fixtures").mkdir(parents=True)
        (self.repo / "test/resources/fixtures/f.json").write_text("{}\n")
        (self.repo / "gone.txt").write_text("gone\n")
        os.symlink("scripts/a.sh", self.repo / "link")
        (self.repo / ".gitignore").write_text("target/\n")
        git(self.repo, "add", "-A"), git(self.repo, "commit", "-qm", "base")

    def tearDown(self):
        subprocess.run(["rm", "-rf", str(self.tmp)], check=True)

    def test_copies_tracked_and_untracked_files_but_not_ignored_ones_or_the_git_dir(self):
        (self.repo / "new.txt").write_text("untracked\n")
        (self.repo / "target").mkdir()
        (self.repo / "target/big.class").write_text("ignored\n")
        result = sync(self.repo, self.dest)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual([".gitignore", "gone.txt", "link", "new.txt", "scripts/a.sh", "test/resources/fixtures/f.json"],
                         files(self.dest))
        self.assertTrue((self.dest / ".git").is_dir(), "the git dir's mount point")
        self.assertEqual([], list((self.dest / ".git").iterdir()), "nothing of the git dir itself")
        self.assertEqual("scripts/a.sh", os.readlink(self.dest / "link"))
        self.assertTrue(os.access(self.dest / "scripts/a.sh", os.X_OK), "the mode kept")

    def test_a_second_sync_keeps_unchanged_files_and_follows_edits_and_deletions(self):
        sync(self.repo, self.dest)
        (self.repo / "scripts/a.sh").write_text("echo changed, longer\n")
        (self.repo / "gone.txt").unlink()                       # deleted in the working tree, still tracked
        git(self.repo, "rm", "-q", "-r", "test/resources/fixtures/f.json")
        (self.repo / "test/resources").mkdir(parents=True, exist_ok=True)   # git rm took the emptied directories
        (self.repo / "test/resources/other.json").write_text("[]\n")
        result = sync(self.repo, self.dest)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual([".gitignore", "link", "scripts/a.sh", "test/resources/other.json"], files(self.dest))
        self.assertEqual("echo changed, longer\n", (self.dest / "scripts/a.sh").read_text())
        self.assertFalse((self.dest / "test/resources/fixtures").exists(), "an emptied directory removed")
        git(self.repo, "checkout", "-q", "HEAD", "--", "test/resources/fixtures/f.json")
        os.utime(self.repo / "test/resources/fixtures/f.json", ns=(1, 1))
        sync(self.repo, self.dest)
        again = (self.dest / "test/resources/fixtures/f.json").stat()
        self.assertEqual(1, again.st_mtime_ns, "the source's mtime kept")
        sync(self.repo, self.dest)
        self.assertEqual(again.st_ino, (self.dest / "test/resources/fixtures/f.json").stat().st_ino,
                         "an unchanged file is not written again")

    def test_a_worktree_brings_its_git_file(self):
        wt = self.tmp / "wt"
        git(self.repo, "worktree", "add", "-q", "-b", "wt", str(wt))
        result = sync(wt, self.dest)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue((self.dest / ".git").is_file())
        self.assertEqual((wt / ".git").read_text(), (self.dest / ".git").read_text())
        sync(self.repo, self.dest)                              # the main checkout after it: a directory again
        self.assertTrue((self.dest / ".git").is_dir())

    def test_a_path_that_turned_from_a_file_into_a_directory(self):
        (self.dest / "scripts").mkdir(parents=True)
        (self.dest / "gone.txt").mkdir()
        (self.dest / "gone.txt/stale").write_text("x")
        (self.dest / "scripts/a.sh").mkdir()
        result = sync(self.repo, self.dest)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual("gone\n", (self.dest / "gone.txt").read_text())
        self.assertEqual("echo a\n", (self.dest / "scripts/a.sh").read_text())

    def test_a_hook_s_exported_git_variables_do_not_redirect_the_listing(self):
        # a pre-push hook exports GIT_INDEX_FILE (and more) for ITS repository: this tool lists the checkout it is given
        (self.repo / "target").mkdir()
        (self.repo / "target/big.class").write_text("ignored here, tracked in the hook's index\n")
        git(self.repo, "add", "-f", "target/big.class")
        foreign = self.tmp / "other-index"
        shutil.copy(self.repo / ".git/index", foreign)
        git(self.repo, "rm", "-q", "--cached", "target/big.class")
        result = sync(self.repo, self.dest, {**CLEAN_ENV, "GIT_INDEX_FILE": str(foreign)})
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertNotIn("target/big.class", files(self.dest))

    def test_not_a_checkout_fails(self):
        result = sync(self.tmp, self.dest)
        self.assertNotEqual(0, result.returncode)
        self.assertIn("not a git checkout", result.stderr)


class NonUtf8NameTest(unittest.TestCase):
    def test_a_name_that_is_not_utf8_fails_loudly_not_silently_skipped(self):
        # APFS refuses such a name on disk, so git's answer is faked: bytes the runner's replacing decode would swallow
        from tool_git import Git
        from tool_process import Captured, RecordingRunner
        runner = RecordingRunner()
        runner.captured = lambda command: Captured(0, "ok.txt\0caf\ufffd.txt\0", "", b"ok.txt\0caf\xe9.txt\0")
        files = Files.in_memory("/")
        files.write_text("/r/ok.txt", "x")
        with self.assertRaises(UnicodeDecodeError):
            tool().checkout_paths(files, Git(runner, {}, "/r"))


class InMemorySyncTest(unittest.TestCase):
    """The copy and prune decisions over the in-memory Files: no disk, no git."""

    def setUp(self):
        self.tool, self.files = tool(), Files.in_memory("/")
        self.files.write_text("/src/a.sh", "echo a\n")
        self.files.symlink("a.sh", "/src/link")
        self.files.make_directories("/dest")

    def test_a_file_and_a_link_are_copied_then_left_alone_while_they_match(self):
        copied = [self.tool.copy_one(self.files, "/src", "/dest", name) for name in ("a.sh", "link")]
        self.assertEqual([True, True], copied)
        self.assertEqual(("echo a\n", "a.sh"), (self.files.read_text("/dest/a.sh"), self.files.read_link("/dest/link")))
        self.files.disk.stamps["/src/a.sh"] = 7.0
        self.assertEqual([True, False], [self.tool.copy_one(self.files, "/src", "/dest", n) for n in ("a.sh", "link")])
        self.assertEqual(False, self.files.exists("/dest/.a.sh.linux-tree-sync"))

    def test_a_file_standing_where_a_directory_belongs_is_replaced_and_a_directory_where_a_file_belongs_is_removed(self):
        self.files.write_text("/src/d/x.txt", "x")
        self.files.write_text("/dest/d", "in the way")
        self.files.write_text("/dest/a.sh/stale", "s")
        self.tool.copy_one(self.files, "/src", "/dest", "d/x.txt")
        self.tool.copy_one(self.files, "/src", "/dest", "a.sh")
        self.assertEqual(("x", "echo a\n"), (self.files.read_text("/dest/d/x.txt"), self.files.read_text("/dest/a.sh")))

    def test_prune_removes_what_the_checkout_lacks_and_the_directories_left_empty_but_keeps_the_git_dir(self):
        self.files.write_text("/dest/keep.txt", "k")
        self.files.write_text("/dest/old/deep/gone.txt", "g")
        self.files.symlink("keep.txt", "/dest/old/link")
        self.files.make_directories("/dest/.git")
        self.assertEqual(2, self.tool.prune(self.files, "/dest", {"keep.txt"}))
        self.assertEqual([".git", "keep.txt"], self.files.list("/dest"))


if __name__ == "__main__":
    unittest.main()
