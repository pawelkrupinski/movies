#!/usr/bin/env python3
"""aot-class-list.py against heap dumps cut short, as a dump interrupted mid-write is.

    python3 scripts/aot_class_list_test.py
"""
import importlib.util
from importlib.machinery import SourceFileLoader
import pathlib
import subprocess
import sys
import tempfile
import unittest

SCRIPT = pathlib.Path(__file__).with_name("aot-class-list.py")
sys.path.insert(0, str(SCRIPT.parent / "lib"))
from seams.tool_files import Files  # noqa: E402


def run(dump: pathlib.Path):
    return subprocess.run([sys.executable, str(SCRIPT), str(dump)], capture_output=True, text=True, timeout=10)


class TruncatedDumpTest(unittest.TestCase):
    def test_an_empty_or_header_cut_dump_fails_instead_of_spinning(self):
        with tempfile.TemporaryDirectory() as tmp:
            for name, content in (("empty.hprof", b""), ("cut.hprof", b"JAVA PROFILE 1.0")):
                dump = pathlib.Path(tmp, name)
                dump.write_bytes(content)
                result = run(dump)   # used to loop on read(1) == b'' forever: TimeoutExpired
                self.assertNotEqual(result.returncode, 0, name)
                self.assertIn("truncated", result.stderr, name)


class KeptNamesTest(unittest.TestCase):
    def test_a_keep_file_is_read_through_files(self):
        loader = SourceFileLoader("aot_class_list", str(SCRIPT))
        spec = importlib.util.spec_from_loader(loader.name, loader)
        assert spec is not None
        module = importlib.util.module_from_spec(spec)
        loader.exec_module(module)
        files = Files.in_memory()
        files.write_text("keep.txt", "# c\n\na.b.C\n")
        self.assertEqual(module.kept_names(files, "keep.txt"), {"a/b/C"})


if __name__ == "__main__":
    unittest.main()
