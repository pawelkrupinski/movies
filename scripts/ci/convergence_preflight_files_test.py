#!/usr/bin/env python3
"""The convergence preflight's pin read over in-memory files (convergence_preflight_test.py runs the real tool over real
directories with a fake gh)."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import convergence_preflight as preflight  # noqa: E402
from seams.tool_files import Files  # noqa: E402

WORK = "/work"


def pinned_output(pin: "str | None") -> str:
    """What `pinned("pl")` prints when the downloaded pin file holds `pin` (None: the download left no file)."""
    files = Files.in_memory()
    if pin is not None:
        files.write_text(os.path.join(WORK, "pins", "hermetic-pl.txt"), pin)
    check = preflight.Preflight(None, {}, WORK, files)  # type: ignore[arg-type]  # a malformed pin never reaches gh
    check.assets = ["hermetic-pl.txt"]
    out = io.StringIO()
    with contextlib.redirect_stdout(out):
        check.pinned("pl")
    return out.getvalue()


class PinRead(unittest.TestCase):
    def test_the_first_line_of_the_pin_file_is_judged(self) -> None:
        self.assertEqual(pinned_output("garbage\nsecond line\n"), "::error::hermetic-pl.txt is malformed: 'garbage'\n")

    def test_a_crlf_pin_loses_its_carriage_return_as_open_did(self) -> None:
        self.assertEqual(pinned_output("garbage\r\nsecond\r\n"), "::error::hermetic-pl.txt is malformed: 'garbage'\n")

    def test_a_missing_pin_file_is_a_malformed_empty_line(self) -> None:
        self.assertEqual(pinned_output(None), "::error::hermetic-pl.txt is malformed: ''\n")


if __name__ == "__main__":
    unittest.main()
