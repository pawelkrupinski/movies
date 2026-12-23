"""infra/bin/backtest_local_binary.py's release download, over the in-memory disk and an in-memory web: no file, no network."""
import hashlib
import io
import os
import sys
import tarfile
import unittest
from typing import Dict, List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
import backtest_local_binary as binary  # noqa: E402
from backtest_local_binary_values import release_name  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_http import Http, Request, Response  # noqa: E402

VERSION = "2.99.0"
NAME = release_name(binary.platform.system(), binary.platform.machine(), VERSION)
CACHE = "/cache"


def archive(top: str = NAME) -> bytes:
    out = io.BytesIO()
    with tarfile.open(fileobj=out, mode="w:gz") as tar:
        for member, mode, body in ((top + "/prometheus", 0o755, b"#!bin"), (top + "/consoles/index.html", 0o644, b"<p>")):
            info = tarfile.TarInfo(member)
            info.size, info.mode = len(body), mode
            tar.addfile(info, io.BytesIO(body))
    return out.getvalue()


class ReleaseTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        self.asked: List[str] = []
        self.served: Dict[str, Response] = {}
        self.http = Http.in_memory(self.answer)
        self.tarball = archive()
        base = "https://github.com/prometheus/prometheus/releases/download/v%s/" % VERSION
        self.serve(base, self.tarball, hashlib.sha256(self.tarball).hexdigest())

    def serve(self, base: str, tarball: bytes, digest: str) -> None:
        self.served = {base + NAME + ".tar.gz": Response(200, tarball),
                       base + "sha256sums.txt": Response(200, ("%s  %s.tar.gz\n" % (digest, NAME)).encode())}

    def answer(self, request: Request) -> Response:
        self.asked.append(request.url)
        return self.served.get(request.url, Response(404))

    def test_a_verified_release_is_unpacked_into_the_cache_with_its_modes_and_no_scratch_left(self) -> None:
        target = binary.release_prometheus(VERSION, CACHE, self.files, self.http)
        self.assertEqual(os.path.join(CACHE, "prometheus", NAME, "prometheus"), target)
        self.assertEqual((b"#!bin", 0o755), (self.files.read_bytes(target), self.files.mode(target)))
        self.assertTrue(self.files.is_file(os.path.join(CACHE, "prometheus", NAME, "consoles", "index.html")))
        self.assertEqual(["prometheus"], self.files.list(CACHE))

    def test_a_cached_executable_is_used_without_asking_the_web(self) -> None:
        binary.release_prometheus(VERSION, CACHE, self.files, self.http)
        self.asked.clear()
        binary.release_prometheus(VERSION, CACHE, self.files, self.http)
        self.assertEqual([], self.asked)

    def test_an_archive_that_does_not_match_its_listed_checksum_is_refused_and_nothing_is_kept(self) -> None:
        self.serve("https://github.com/prometheus/prometheus/releases/download/v%s/" % VERSION, self.tarball, "0" * 64)
        with self.assertRaises(binary.SyncError):
            binary.release_prometheus(VERSION, CACHE, self.files, self.http)
        self.assertEqual([], self.files.list(CACHE))

    def test_a_missing_release_is_a_sync_error_naming_the_status(self) -> None:
        self.served = {}
        with self.assertRaisesRegex(binary.SyncError, "HTTP 404"):
            binary.release_prometheus(VERSION, CACHE, self.files, self.http)

    def test_an_archive_without_the_release_directory_is_a_sync_error_not_a_path_to_nothing(self) -> None:
        # the rename into the cache failing must not hand back a binary path that does not exist
        tarball = archive(top="elsewhere")
        self.serve("https://github.com/prometheus/prometheus/releases/download/v%s/" % VERSION, tarball,
                   hashlib.sha256(tarball).hexdigest())
        with self.assertRaisesRegex(binary.SyncError, "not installed"):
            binary.release_prometheus(VERSION, CACHE, self.files, self.http)


if __name__ == "__main__":
    unittest.main()
