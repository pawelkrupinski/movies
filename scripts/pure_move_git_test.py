#!/usr/bin/env python3
"""Blobs (pure_move_git.py): each `rev:path` read from its source once, text decoded as UTF-8 or none."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pure_move_blobs  # noqa: E402
from pure_move_git import Blobs  # noqa: E402


class CountingBlobs(pure_move_blobs.InMemoryBlobs):
    def __init__(self) -> None:
        super().__init__({"r:a.txt": "héllo".encode(), "r:b.bin": b"\xff\xfe"})
        self.asked: List[str] = []

    def get(self, rev: str, path: str) -> Optional[bytes]:
        self.asked.append(f"{rev}:{path}")
        return super().get(rev, path)


class BlobsTest(unittest.TestCase):
    def test_text_bytes_and_missing(self) -> None:
        blobs = Blobs(CountingBlobs())
        self.assertEqual("héllo", blobs.text("r", "a.txt"))
        self.assertEqual(b"\xff\xfe", blobs.get("r", "b.bin"))
        self.assertIsNone(blobs.text("r", "b.bin"))
        self.assertIsNone(blobs.text("r", "absent"))

    def test_each_blob_is_asked_once_even_when_missing(self) -> None:
        source = CountingBlobs()
        blobs = Blobs(source)
        for _ in range(3):
            blobs.get("r", "a.txt")
            blobs.get("r", "absent")
        self.assertEqual(["r:a.txt", "r:absent"], source.asked)


if __name__ == "__main__":
    unittest.main()
