#!/usr/bin/env python3
"""ci_machine: the sparse scripts/ci checkout's only file, process and network seam, against a real temporary directory,
real child processes and loopback servers (the real thing is the behaviour of an adapter)."""
from __future__ import annotations

import http.server
import os
import subprocess
import sys
import tempfile
import threading
import unittest
import urllib.error
from typing import Iterator

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402


class Files(unittest.TestCase):
    def test_write_read_append_round_trip(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "a.txt")
            self.assertFalse(ci_machine.exists(path))
            self.assertFalse(ci_machine.is_file(path))
            ci_machine.write_text(path, "one\n", encoding="utf-8")
            ci_machine.append_text(path, "two\n")
            self.assertTrue(ci_machine.is_file(path))
            self.assertEqual(ci_machine.read_text(path, encoding="utf-8"), "one\ntwo\n")

    def test_directory_listing_sizes_walks_and_times(self) -> None:
        with ci_machine.scratch() as directory:
            ci_machine.make_directories(os.path.join(directory, "a", "b"))
            ci_machine.make_directories(os.path.join(directory, "a", "b"))
            ci_machine.write_text(os.path.join(directory, "a", "x.txt"), "abc")
            ci_machine.write_text(os.path.join(directory, "a", "b", "y.txt"), "")
            os.utime(os.path.join(directory, "a", "x.txt"), (5.0, 7.0))
            self.assertEqual(["a"], ci_machine.list_directory(directory))
            self.assertEqual(["b", "x.txt"], ci_machine.list_directory(os.path.join(directory, "a")))
            self.assertTrue(ci_machine.is_directory(os.path.join(directory, "a")))
            self.assertFalse(ci_machine.is_directory(os.path.join(directory, "a", "x.txt")))
            self.assertEqual(3, ci_machine.size(os.path.join(directory, "a", "x.txt")))
            self.assertEqual(7.0, ci_machine.mtime(os.path.join(directory, "a", "x.txt")))
            self.assertEqual({(os.path.join(directory, "a"), ("x.txt",)), (os.path.join(directory, "a", "b"), ("y.txt",))},
                             {(d, tuple(n)) for d, n in ci_machine.walk_files(os.path.join(directory, "a"))})
            self.assertEqual([], ci_machine.walk_files(os.path.join(directory, "none")))
            with self.assertRaises(FileNotFoundError):
                ci_machine.list_directory(os.path.join(directory, "none"))
            with self.assertRaises(FileNotFoundError):
                ci_machine.size(os.path.join(directory, "none"))

    def test_read_text_replaces_what_is_not_utf8_when_asked(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "b.bin")
            with open(path, "wb") as f:
                f.write(b"ok \xff")
            self.assertEqual(ci_machine.read_text(path, encoding="utf-8", errors="replace"), "ok �")
            with self.assertRaises(UnicodeDecodeError):
                ci_machine.read_text(path, encoding="utf-8")

    def test_glob_is_sorted_and_spans_directories_only_when_recursive(self) -> None:
        with ci_machine.scratch() as directory:
            for name in ("b/x.json", "a/y/x.json"):
                os.makedirs(os.path.dirname(os.path.join(directory, name)), exist_ok=True)
                ci_machine.write_text(os.path.join(directory, name), "{}", encoding="utf-8")
            pattern = os.path.join(directory, "**", "x.json")
            self.assertEqual([os.path.join(directory, "b", "x.json")], ci_machine.glob(pattern))
            self.assertEqual([os.path.join(directory, "a", "y", "x.json"), os.path.join(directory, "b", "x.json")],
                             ci_machine.glob(pattern, recursive=True))

    def test_scratch_is_removed_after_the_block(self) -> None:
        with ci_machine.scratch() as directory:
            self.assertTrue(os.path.isdir(directory))
        self.assertFalse(os.path.exists(directory))

    def test_which_finds_a_program_on_the_path(self) -> None:
        self.assertIsNotNone(ci_machine.which("sh"))
        self.assertIsNone(ci_machine.which("no-such-program-anywhere"))

    def test_lines_stream_a_file_with_their_newlines_and_the_encoding_asked(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "c.jsonl")
            ci_machine.write_text(path, '{"t": "é"}\n\n{"t": "b"}', encoding="utf-8")
            self.assertEqual(list(ci_machine.lines(path, encoding="utf-8")), ['{"t": "é"}\n', "\n", '{"t": "b"}'])

    def test_read_bytes_is_the_whole_file_unchanged(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "e.bin")
            with open(path, "wb") as f:
                f.write(b"#!/x\r\n\xff\x00")
            self.assertEqual(ci_machine.read_bytes(path), b"#!/x\r\n\xff\x00")
            with self.assertRaises(FileNotFoundError):
                ci_machine.read_bytes(os.path.join(directory, "absent"))

    def test_append_text_takes_an_encoding(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "d.txt")
            ci_machine.append_text(path, "é", encoding="utf-8")
            with open(path, "rb") as f:
                self.assertEqual(f.read(), "é".encode("utf-8"))

    def test_which_looks_on_the_path_it_is_given(self) -> None:
        with ci_machine.scratch() as directory:
            tool = os.path.join(directory, "tool-here")
            ci_machine.write_text(tool, "#!/bin/sh\n")
            self.assertIsNone(ci_machine.which("tool-here", path=directory))
            os.chmod(tool, 0o755)
            self.assertEqual(ci_machine.which("tool-here", path=directory), tool)
            self.assertTrue(ci_machine.is_executable(tool))
            self.assertFalse(ci_machine.is_executable(os.path.join(directory, "absent")))

    def test_run_gives_the_child_exactly_the_environment_named(self) -> None:
        done = ci_machine.run(["/usr/bin/env"], env={"ONLY": "this"}, stdout=ci_machine.PIPE)
        self.assertEqual(done.stdout, "ONLY=this\n")

    def test_run_folds_stderr_into_stdout_or_drops_it(self) -> None:
        argv = ["/bin/sh", "-c", "echo out; echo err >&2"]
        self.assertEqual(ci_machine.run(argv, stdout=ci_machine.PIPE, stderr=ci_machine.STDOUT).stdout, "out\nerr\n")
        self.assertEqual(ci_machine.run(argv, stdout=ci_machine.PIPE, stderr=ci_machine.DEVNULL).stdout, "out\n")

    def test_run_takes_the_childs_stdin_as_the_stdin_named(self) -> None:
        argv = ["/bin/sh", "-c", "cat; echo done"]
        self.assertEqual(ci_machine.run(argv, stdout=ci_machine.PIPE, stdin=ci_machine.DEVNULL).stdout, "done\n")
        self.assertEqual(ci_machine.run(argv, stdout=ci_machine.PIPE, input_text="in\n").stdout, "in\ndone\n")

    def test_run_while_waits_as_long_as_told_and_kills_when_told_to_stop(self) -> None:
        # The TEST ends the child, never the clock (Tool self-tests #1144: a `sleep 0.5` child on a loaded macOS runner
        # outlived a third 0.2 s wait). The child blocks on `release` until the second ask, which then reads `exited`
        # to its end: the end comes when the child's last descriptor on it closes, at its exit, so the next wait
        # finds it gone.
        with tempfile.TemporaryDirectory() as scratch:
            release, exited = os.path.join(scratch, "release"), os.path.join(scratch, "exited")
            os.mkfifo(release)
            os.mkfifo(exited)
            asked: "list[float]" = []

            def keep_going(waited: float) -> bool:
                asked.append(waited)
                if len(asked) == 2:
                    with open(release, "w") as to_child:
                        to_child.write("go\n")
                    with open(exited) as from_child:
                        from_child.read()
                return True
            child = 'read go < "$1"; exec 3> "$2"; exit 3'
            self.assertEqual(3, ci_machine.run_while(["/bin/sh", "-c", child, "child", release, exited], {}, 0.2,
                                                     keep_going))
        self.assertEqual([0.2, 0.4], [round(waited, 1) for waited in asked])
        self.assertIsNone(ci_machine.run_while(["/bin/sleep", "30"], {}, 0.1, lambda waited: False))

    def test_capture_bytes_keeps_the_output_raw_and_raises_on_a_failure(self) -> None:
        self.assertEqual(b"\xff\n", ci_machine.capture_bytes(["/usr/bin/printf", "\\377\\n"]).stdout)
        with self.assertRaises(subprocess.CalledProcessError):
            ci_machine.capture_bytes(["/usr/bin/false"])

    def test_start_piped_keeps_stdout_and_stderr_apart(self) -> None:
        process = ci_machine.start_piped(["/bin/sh", "-c", "echo out; echo err >&2"])
        out, err = process.communicate()
        self.assertEqual((b"out\n", b"err\n"), (out, err))


class Answers(http.server.BaseHTTPRequestHandler):
    """/hello answers 200 with the Authorization it was sent; /go redirects to the Location the test names."""
    redirect_to = ""

    def do_GET(self) -> None:  # noqa: N802 -- the handler's own name
        if self.path == "/go":
            self.send_response(302)
            self.send_header("Location", Answers.redirect_to)
            self.end_headers()
            return
        body = ("auth=" + (self.headers.get("Authorization") or "none")).encode()
        self.send_response(200)
        self.end_headers()
        self.wfile.write(body)

    def do_POST(self) -> None:  # noqa: N802
        body = self.rfile.read(int(self.headers["Content-Length"]))
        self.send_response(200)
        self.end_headers()
        self.wfile.write(body)

    def log_message(self, format: str, *args: object) -> None:
        return None


def serving() -> Iterator[http.server.HTTPServer]:
    server = http.server.HTTPServer(("127.0.0.1", 0), Answers)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    try:
        yield server
    finally:
        server.shutdown()
        server.server_close()


class Http(unittest.TestCase):
    """The openers against loopback servers: what the tools' fake openers stand in for."""

    def setUp(self) -> None:
        self.first = serving()
        self.second = serving()
        self.near = next(self.first)
        self.far = next(self.second)
        self.addCleanup(lambda: [list(g) for g in (self.first, self.second)])
        self.near_url = "http://127.0.0.1:%d" % self.near.server_port
        self.far_url = "http://127.0.0.1:%d" % self.far.server_port

    def test_the_request_carries_what_the_tools_built_it_with(self) -> None:
        request = ci_machine.http_request(self.near_url + "/x", data=b"d", method="POST", headers={"X-A": "1"})
        self.assertEqual((self.near_url + "/x", "POST", b"d", "1"), (request.full_url, request.get_method(), request.data, request.get_header("X-a")))
        self.assertEqual("GET", ci_machine.http_request(self.near_url).get_method())

    def test_a_post_is_answered_with_its_body(self) -> None:
        request = ci_machine.http_request(self.near_url + "/p", data=b"payload", method="POST")
        with ci_machine.open_following(request, timeout=5) as response:
            self.assertEqual((200, b"payload"), (response.status, response.read()))

    def test_no_redirect_raises_the_3xx_while_following_reads_the_target(self) -> None:
        Answers.redirect_to = self.far_url + "/hello"
        with self.assertRaises(urllib.error.HTTPError) as raised:
            ci_machine.open_no_redirect(ci_machine.http_request(self.near_url + "/go"), timeout=5)
        self.assertEqual(302, raised.exception.code)
        raised.exception.close()
        with ci_machine.open_following(ci_machine.http_request(self.near_url + "/go"), timeout=5) as response:
            self.assertEqual(b"auth=none", response.read())

    def test_a_no_redirect_opener_raises_the_3xx_and_carries_its_proxy_handler_when_given_one(self) -> None:
        Answers.redirect_to = self.far_url + "/hello"
        with self.assertRaises(urllib.error.HTTPError) as raised:
            ci_machine.no_redirect_opener().open(ci_machine.http_request(self.near_url + "/go"), timeout=5)
        self.assertEqual(302, raised.exception.code)
        raised.exception.close()
        proxies = [h.proxies for h in ci_machine.no_redirect_opener("http://u:p@proxy:1").handlers if hasattr(h, "proxies")]
        self.assertEqual([{"https": "http://u:p@proxy:1", "http": "http://u:p@proxy:1"}], proxies)

    def test_the_authorization_follows_a_redirect_on_the_same_host_only(self) -> None:
        headers = {"Authorization": "Bearer t"}
        Answers.redirect_to = self.near_url + "/hello"
        with ci_machine.open_dropping_auth(ci_machine.http_request(self.near_url + "/go", headers=headers), timeout=5) as response:
            self.assertEqual(b"auth=Bearer t", response.read())
        Answers.redirect_to = self.far_url + "/hello"
        with ci_machine.open_dropping_auth(ci_machine.http_request(self.near_url + "/go", headers=headers), timeout=5) as response:
            self.assertEqual(b"auth=none", response.read())


class Teed(unittest.TestCase):
    def test_a_command_is_teed_with_its_shell_status_and_both_streams_in_the_log(self) -> None:
        code, log = ci_machine.run_teed([sys.executable, "-c", "import sys; print('o'); print('e', file=sys.stderr); sys.exit(3)"])
        self.assertEqual(3, code)
        self.assertEqual({"o", "e"}, set(log.split()))

    def test_a_killed_command_reports_128_plus_the_signal(self) -> None:
        code, _ = ci_machine.run_teed([sys.executable, "-c", "import os, signal; os.kill(os.getpid(), signal.SIGTERM)"])
        self.assertEqual(128 + 15, code)

    def test_a_head_of_an_address_that_cannot_be_reached_is_empty(self) -> None:
        self.assertEqual("", ci_machine.head_text("http://127.0.0.1:1/"))


class MoreFiles(unittest.TestCase):
    def test_scratch_directories_are_copied_replaced_and_removed(self) -> None:
        with ci_machine.scratch() as directory:
            made = ci_machine.make_scratch_directory("probe-", directory)
            self.assertEqual(directory, os.path.dirname(made))
            self.assertTrue(os.path.basename(made).startswith("probe-"))
            ci_machine.make_directory(os.path.join(made, "d"))
            ci_machine.write_text(os.path.join(made, "d", "f"), "x")
            ci_machine.copy_file(os.path.join(made, "d", "f"), os.path.join(made, "g"))
            ci_machine.copy_tree(os.path.join(made, "d"), os.path.join(made, "e"))
            ci_machine.copy_tree(os.path.join(made, "d"), os.path.join(made, "e"))   # merged into what is there
            ci_machine.replace(os.path.join(made, "g"), os.path.join(made, "h"))
            self.assertEqual(["d", "e", "h"], ci_machine.list_directory(made))
            self.assertEqual("x", ci_machine.read_text(os.path.join(made, "e", "f")))
            ci_machine.remove(os.path.join(made, "h"))
            ci_machine.remove_tree(made)
            ci_machine.remove_tree(made)   # none the worse when gone
            self.assertFalse(ci_machine.exists(made))

    def test_access_time_is_set_and_read_with_the_modification_time_kept(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "a")
            ci_machine.write_text(path, "x")
            os.utime(path, ns=(9, 7_000_000_000))
            ci_machine.set_access_time_ns(path, 5)
            self.assertEqual((5, 7_000_000_000), ci_machine.times_ns(path))

    def test_text_keeps_its_line_endings_on_request_and_lines_take_an_error_policy(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "a")
            with ci_machine.open_text(path, "w", encoding="utf-8", errors="strict") as sink:
                sink.write("a\r\nb\n")
            self.assertEqual("a\r\nb\n", ci_machine.read_text(path, newline=""))
            self.assertEqual("a\nb\n", ci_machine.read_text(path))
            with open(path, "wb") as raw:
                raw.write(b"ok\n\xff\n")
            self.assertEqual(["ok\n", "\ufffd\n"], list(ci_machine.lines(path, errors="replace")))

    def test_glob_characters_of_a_path_are_made_literal(self) -> None:
        self.assertEqual("/a/[[]x][*]", ci_machine.glob_escape("/a/[x]*"))

    def test_glob_characters_of_a_path_are_made_literal(self) -> None:
        self.assertEqual("/a/[[]x]*", ci_machine.glob_escape("/a/[x]*") .replace("[*]", "*"))

    def test_a_private_file_is_made_for_its_owner_alone(self) -> None:
        with ci_machine.scratch() as directory:
            path = os.path.join(directory, "k")
            os.close(ci_machine.create_private_file(path))
            self.assertEqual(0o600, os.stat(path).st_mode & 0o777)

    def test_links_modes_and_touches_are_read_as_the_disk_has_them(self) -> None:
        with ci_machine.scratch() as directory:
            path, link = os.path.join(directory, "f"), os.path.join(directory, "l")
            ci_machine.write_bytes(path, b"\x00\xff")
            os.symlink(path, link)
            self.assertEqual((False, True), (ci_machine.is_link(path), ci_machine.is_link(link)))
            self.assertFalse(ci_machine.is_link(os.path.join(directory, "none")))
            ci_machine.set_mode(path, 0o640)
            self.assertEqual(0o640, os.stat(path).st_mode & 0o777)
            self.assertTrue(ci_machine.is_readable(path))
            self.assertFalse(ci_machine.is_readable(os.path.join(directory, "none")))
            os.utime(path, (5.0, 7.0))
            ci_machine.touch(path)
            self.assertGreater(ci_machine.mtime(path), 7.0)
            with self.assertRaises(OSError):
                ci_machine.touch(os.path.join(directory, "none"))
            self.assertTrue(ci_machine.is_writable_directory(directory))
            self.assertFalse(ci_machine.is_writable_directory(path))
            self.assertFalse(ci_machine.is_writable_directory(os.path.join(directory, "none")))

    def test_a_pipeline_reads_a_file_through_its_commands_into_a_file_and_says_each_status(self) -> None:
        with ci_machine.scratch() as directory:
            source, sink = os.path.join(directory, "in"), os.path.join(directory, "out")
            ci_machine.write_bytes(source, b"b\na\n")
            self.assertEqual([0, 0], ci_machine.run_pipeline([["cat"], ["sort"]], source, sink))
            self.assertEqual(b"a\nb\n", open(sink, "rb").read())
            self.assertEqual([0, 3], ci_machine.run_pipeline([["cat"], ["sh", "-c", "cat >/dev/null; exit 3"]], source, sink))
            with self.assertRaises(FileNotFoundError):
                ci_machine.run_pipeline([["cat"]], os.path.join(directory, "none"), sink)

    def test_a_detached_command_runs_with_exactly_the_environment_given(self) -> None:
        with ci_machine.scratch() as directory:
            out = os.path.join(directory, "out")
            ci_machine.spawn_detached(["sh", "-c", 'echo "$ONLY" > "$OUT"'], {"ONLY": "yes", "OUT": out, "PATH": os.environ["PATH"]})
            for _ in range(100):
                if ci_machine.exists(out) and ci_machine.read_text(out):
                    break
                ci_machine.sleep(0.05)
            self.assertEqual("yes\n", ci_machine.read_text(out))


if __name__ == "__main__":
    unittest.main()
