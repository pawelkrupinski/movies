#!/usr/bin/env python3
"""mirror_pinned_images.pin_rows: the pins file's text read into (name, image, mirror) rows."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import mirror_pinned_images  # noqa: E402


class PinRowsTest(unittest.TestCase):
    def test_comments_and_nameless_rows_are_left_out_and_short_rows_pad_with_empty_cells(self) -> None:
        text = "# name\timage\tmirror\nmongo\tmongo@sha\tghcr/mongo\n\n\tx\ty\nredis\tredis@sha\n"
        self.assertEqual([("mongo", "mongo@sha", "ghcr/mongo"), ("redis", "redis@sha", "")],
                         mirror_pinned_images.pin_rows(text))


if __name__ == "__main__":
    unittest.main()
