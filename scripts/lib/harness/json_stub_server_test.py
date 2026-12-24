#!/usr/bin/env python3
"""json_stub_server.py: a GET and a POST are answered by one function, as JSON with its status."""
from __future__ import annotations

import json
import os
import sys
import unittest
import urllib.error
import urllib.request

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from harness import json_stub_server  # noqa: E402


class JsonStubServerTest(unittest.TestCase):
    def setUp(self) -> None:
        self.server, self.url = json_stub_server.serve_json(lambda path, body: (404 if path == "/gone" else 200, {"path": path, "body": body.decode()}))
        self.addCleanup(self.server.server_close)
        self.addCleanup(self.server.shutdown)

    def test_a_get_is_answered_with_its_path_and_an_empty_body(self) -> None:
        with urllib.request.urlopen(self.url + "/a?b=1") as reply:
            self.assertEqual((200, "application/json", {"path": "/a?b=1", "body": ""}),
                             (reply.status, reply.headers["Content-Type"], json.load(reply)))

    def test_a_post_is_answered_with_its_body(self) -> None:
        with urllib.request.urlopen(urllib.request.Request(self.url + "/p", data=b'{"x": 1}', method="POST")) as reply:
            self.assertEqual({"path": "/p", "body": '{"x": 1}'}, json.load(reply))

    def test_the_answer_chooses_the_status(self) -> None:
        with self.assertRaises(urllib.error.HTTPError) as caught:
            urllib.request.urlopen(self.url + "/gone")
        self.assertEqual(404, caught.exception.code)


if __name__ == "__main__":
    unittest.main()
