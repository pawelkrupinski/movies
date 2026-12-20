#!/usr/bin/env python3
"""dispatch_github.py over its transport (dispatch_transport.py): GitHub's HTTP API answered by a loopback server and the
App's key signed by the real openssl -- the leaves the decision tests replace."""
import base64
import http.server
import json
import os
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "scheduled_dispatch_parts"))
import dispatch_github as gh  # noqa: E402
import dispatch_transport as transport  # noqa: E402


class Server:
    """Answers each request with the next of `answers` (status, headers, body) and keeps what it was asked."""

    def __init__(self, answers):
        self.answers, self.seen = list(answers), []
        owner = self

        class Handler(http.server.BaseHTTPRequestHandler):
            def handle_any(self):
                length = int(self.headers.get("Content-Length") or 0)
                owner.seen.append((self.command, self.path, self.headers.get("Authorization"),
                                   self.rfile.read(length).decode()))
                status, headers, body = owner.answers.pop(0)
                self.send_response(status)
                for key, value in headers.items():
                    self.send_header(key, value)
                self.end_headers()
                self.wfile.write(body.encode())

            do_GET = do_POST = handle_any

            def log_message(self, *_args):
                pass

        self.server = http.server.HTTPServer(("127.0.0.1", 0), Handler)
        threading.Thread(target=self.server.serve_forever, daemon=True).start()
        self.url = f"http://127.0.0.1:{self.server.server_port}"

    def close(self):
        self.server.shutdown()
        self.server.server_close()


class CallTest(unittest.TestCase):
    def test_a_call_sends_the_bearer_and_json_body_and_returns_the_answer(self):
        server = Server([(200, {}, '{"id": 7}')])
        self.addCleanup(server.close)
        self.assertEqual(b'{"id": 7}', transport.call(f"{server.url}/x", "POST", "tok", {"a": 1}))
        self.assertEqual([("POST", "/x", "Bearer tok", '{"a": 1}')], server.seen)

    def test_an_empty_answer_is_null(self):
        server = Server([(204, {}, "")])
        self.addCleanup(server.close)
        self.assertEqual(b"null", transport.call(f"{server.url}/x", "GET", "tok", None))


class GitHubTest(unittest.TestCase):
    def test_a_rate_limited_call_is_an_api_error_saying_when_to_retry(self):
        server = Server([(403, {"retry-after": "90"}, "secondary rate limit")])
        self.addCleanup(server.close)
        with self.assertRaises(gh.ApiError) as raised:
            gh.GitHub("o/r", "1", "/nonexistent", api=server.url)._http("GET", "p", "tok")
        self.assertIsNotNone(raised.exception.retry_at)
        self.assertIn("HTTP 403", str(raised.exception))

    def test_an_unreachable_api_is_an_api_error(self):
        with self.assertRaises(gh.ApiError):
            gh.GitHub("o/r", "1", "/nonexistent", api="http://127.0.0.1:9")._http("GET", "p", "tok")


@unittest.skipUnless(shutil.which("openssl"), "no openssl")
class SigningTest(unittest.TestCase):
    def test_the_app_jwt_is_signed_with_the_key_and_a_missing_key_is_an_api_error(self):
        with tempfile.TemporaryDirectory() as directory:
            key = os.path.join(directory, "app.pem")
            subprocess.run(["openssl", "genrsa", "-out", key, "2048"], check=True, capture_output=True)
            head, body, signature = gh.app_jwt("42", key, 1_000_000.0).split(".")
            self.assertEqual("42", json.loads(gh_unb64(body))["iss"])
            self.assertTrue(signature)
            with self.assertRaises(gh.ApiError):
                gh.app_jwt("42", os.path.join(directory, "absent.pem"), 1_000_000.0)


def gh_unb64(part):
    return base64.urlsafe_b64decode(part + "=" * (-len(part) % 4))


if __name__ == "__main__":
    unittest.main()
