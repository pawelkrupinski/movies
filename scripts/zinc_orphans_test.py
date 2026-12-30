#!/usr/bin/env python3
"""zinc_orphans.py: which class files a checkout's Zinc analysis vouches for, and when it deletes nothing.

    python3 scripts/zinc_orphans_test.py
"""
import pathlib
import subprocess
import sys
import tempfile
import unittest
import zipfile

SCRIPT = pathlib.Path(__file__).with_name("zinc_orphans.py")
TARGET = "worker/target/scala-3.x"


def string(s: str) -> bytes:
    b, n, varint = s.encode(), len(s.encode()), bytearray()
    while True:
        varint.append((n & 0x7F) | (0x80 if n > 0x7F else 0))
        n >>= 7
        if not n:
            # a printable field tag ('"', field 4) right after a string: a scan to the next control byte would run on
            return b"\x0a" + bytes(varint) + b + b'"'


class ZincOrphansTest(unittest.TestCase):
    def build(self, tmp, products, files, analysis=None):
        checkout = pathlib.Path(tmp)
        (checkout / TARGET / "zinc").mkdir(parents=True)
        for f in files:
            (checkout / TARGET / "classes" / f).parent.mkdir(parents=True, exist_ok=True)
            (checkout / TARGET / "classes" / f).write_text("x")
        zip_path = checkout / TARGET / "zinc" / "inc_compile_3.zip"
        if analysis is not None:
            zip_path.write_bytes(analysis)
        else:
            with zipfile.ZipFile(zip_path, "w") as z:
                z.writestr("inc_compile.bin", b"".join(string(f"${{BASE}}/{TARGET}/classes/{p}") for p in products))
        return checkout

    def remaining(self, checkout):
        root = checkout / TARGET / "classes"
        return sorted(str(p.relative_to(root)) for p in root.rglob("*") if p.is_file())

    def run_on(self, checkout):
        return subprocess.run([sys.executable, str(SCRIPT), str(checkout)], capture_output=True, text=True, timeout=20)

    def test_keeps_the_listed_products_their_tasty_and_resources_and_drops_the_rest(self):
        long_name = "tools/" + "A" * 140 + "$.class"   # a path over 127 bytes: a two-byte length
        with tempfile.TemporaryDirectory() as tmp:
            checkout = self.build(tmp, ["tools/Kept.class", long_name],
                                  ["tools/Kept.class", "tools/Kept.tasty", long_name, "tools/Orphan.class",
                                   "tools/Orphan.tasty", "scripts/Gone$.class", "logback.xml"])
            result = self.run_on(checkout)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(self.remaining(checkout), sorted(["logback.xml", long_name, "tools/Kept.class", "tools/Kept.tasty"]))
            self.assertIn("removed 3 class file(s)", result.stderr)

    def test_a_package_directory_left_without_files_goes_and_one_with_a_file_stays(self):
        # 2026-12-30: http's classes/clients/tools, emptied by the prune, was still the package clients.tools to scalac,
        # so `import tools.Spaces` inside `package clients` found that one and no fresh worktree's worker compiled.
        with tempfile.TemporaryDirectory() as tmp:
            checkout = self.build(tmp, ["clients/Kept.class"],
                                  ["clients/Kept.class", "clients/tools/Orphan.class", "clients/tools/deep/Orphan.class",
                                   "views/logback.xml", "views/Orphan.class"])
            classes = checkout / TARGET / "classes"
            (classes / "emptied" / "before").mkdir(parents=True)   # by an earlier prune, in a seed's cache
            self.assertEqual(self.run_on(checkout).returncode, 0)
            self.assertEqual(sorted(str(p.relative_to(classes)) for p in classes.rglob("*") if p.is_dir()), ["clients", "views"])

    def test_an_unreadable_analysis_deletes_nothing(self):
        with tempfile.TemporaryDirectory() as tmp:
            checkout = self.build(tmp, [], ["tools/A.class"], analysis=b"not a zip")
            result = self.run_on(checkout)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(self.remaining(checkout), ["tools/A.class"])
            self.assertIn("unreadable", result.stderr)

    def test_an_analysis_listing_nothing_in_the_directory_deletes_nothing(self):
        with tempfile.TemporaryDirectory() as tmp:
            checkout = self.build(tmp, [], ["tools/A.class"])
            self.assertEqual(self.run_on(checkout).returncode, 0)
            self.assertEqual(self.remaining(checkout), ["tools/A.class"])

    def test_a_classes_directory_no_analysis_owns_is_emptied_of_classes(self):
        # 2026-11-21 18:45 IntelliJ's JPS wrote repochecks' fixtures (its "main" module, output sbt's classes/) into
        # repochecks/target/scala-*/classes, a directory sbt never compiles into (no src/main: no zinc/ analysis). It
        # comes before fixtures-classes on Test's classpath, so the old deploy.RepoFile ran in every seeded checkout.
        with tempfile.TemporaryDirectory() as tmp:
            checkout = self.build(tmp, ["deploy/Spec.class"], ["deploy/Spec.class"])
            module = checkout / "repochecks/target/scala-3.x"
            unowned = module / "classes" / "deploy"
            unowned.mkdir(parents=True)
            for f in ("RepoFile.class", "RepoFile.tasty", "RepoFile$.class", "logback.xml"):
                (unowned / f).write_text("x")
            (module / "fixtures-zinc").mkdir()   # another configuration's analysis directory: not this one's
            result = self.run_on(checkout)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(sorted(p.name for p in unowned.iterdir()), ["logback.xml"])
            self.assertEqual(self.remaining(checkout), ["deploy/Spec.class"])
            self.assertIn("removed 3 class file(s) no build of repochecks/target/scala-3.x/classes produced", result.stderr)


class PrunePlanTest(unittest.TestCase):
    """The decision of prune, over directories already read: what to remove and what to say."""

    def plan(self, dry_run: bool):
        sys.path.insert(0, str(SCRIPT.parent))
        import zinc_orphans
        doomed = [(pathlib.Path("/c/a/classes"), ["x.class", "y.class"]), (pathlib.Path("/c/b/classes"), [])]
        return zinc_orphans.prune_plan(doomed, pathlib.Path("/c"), dry_run)

    def test_a_real_run_removes_the_strays_and_names_each_directory_that_had_any(self):
        removals, notes = self.plan(False)
        self.assertEqual(removals, [["x.class", "y.class"]])
        self.assertEqual(notes, ["zinc-orphans: removed 2 class file(s) no build of a/classes produced"])

    def test_a_dry_run_removes_nothing_and_says_would(self):
        removals, notes = self.plan(True)
        self.assertEqual(removals, [])
        self.assertEqual(notes, ["zinc-orphans: would remove 2 class file(s) no build of a/classes produced"])


class StraysTest(unittest.TestCase):
    """What is a stray and what removal does, over an in-memory checkout."""

    def setUp(self) -> None:
        sys.path.insert(0, str(SCRIPT.parent))
        sys.path.insert(0, str(SCRIPT.parent / "lib"))
        from seams.tool_files import Files
        self.files = Files.in_memory("/")
        for name in ("a/Kept.class", "a/Kept.tasty", "a/Orphan.class", "a/Orphan.tasty", "a/app.conf"):
            self.files.write_text(f"/c/classes/{name}", "x")

    def test_a_tasty_file_follows_its_class_and_other_files_are_never_strays(self) -> None:
        import zinc_orphans
        found = zinc_orphans.strays(self.files, pathlib.Path("/c/classes"), {"/c/classes/a/Kept.class"})
        self.assertEqual(["/c/classes/a/Orphan.class", "/c/classes/a/Orphan.tasty"], found)

    def test_a_missing_classes_directory_has_none_and_removal_takes_the_files_listed(self) -> None:
        import zinc_orphans
        self.assertEqual([], zinc_orphans.strays(self.files, pathlib.Path("/none"), set()))
        zinc_orphans.remove_files(self.files, ["/c/classes/a/Orphan.class"])
        self.assertEqual(["Kept.class", "Kept.tasty", "Orphan.tasty", "app.conf"], self.files.list("/c/classes/a"))


if __name__ == "__main__":
    unittest.main()
