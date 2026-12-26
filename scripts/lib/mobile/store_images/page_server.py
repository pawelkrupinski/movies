"""The store-image picker's PAGE SERVER (scripts/store_images.py): localhost only, one page, the boards as JSON, the
images the boards name and nothing else, and one POST that ends it. It decides nothing: `apply` is handed the parsed
request and answers with what the page shows."""
from __future__ import annotations

import json
import threading
from dataclasses import dataclass
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from typing import Callable, Mapping, Optional, Tuple

# (HTTP status, what the page shows); a 200 ends the server
Apply = Callable[[object], Tuple[int, object]]


@dataclass(frozen=True)
class Site:
    page: bytes
    boards: bytes
    images: Mapping[str, str]
    apply: Apply

    def found(self, path: str) -> Optional[Tuple[str, bytes]]:
        """(content type, body) of a GET, None when there is no such address."""
        if path == "/":
            return "text/html; charset=utf-8", self.page
        if path == "/boards.json":
            return "application/json", self.boards
        if path in self.images:
            with open(self.images[path], "rb") as image:
                return "image/png", image.read()
        return None


class PageRequest(BaseHTTPRequestHandler):
    """One request over the `site` of its server (a subclass per server carries it, as http.server builds handlers)."""
    site: Site

    def answer(self, status: int, kind: str, body: bytes) -> None:
        self.send_response(status)
        self.send_header("Content-Type", kind)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self) -> None:  # noqa: N802 -- http.server's name
        found = self.site.found(self.path)
        self.answer(200, *found) if found else self.answer(404, "text/plain", b"not found")

    def do_POST(self) -> None:  # noqa: N802 -- http.server's name
        # a JSON body cannot be sent from another site's page without a preflight, which nothing here answers
        if self.path != "/apply" or self.headers.get("Content-Type") != "application/json":
            self.answer(404, "text/plain", b"not found")
            return
        status, shown = self.site.apply(json.loads(self.rfile.read(int(self.headers.get("Content-Length") or 0))))
        self.answer(status, "application/json", json.dumps(shown).encode())
        if status == 200:
            threading.Thread(target=self.server.shutdown, daemon=True).start()

    def log_message(self, format: str, *args: object) -> None:  # noqa: A002 -- the base class's name
        pass


def server_for(site: Site, port: int = 0) -> ThreadingHTTPServer:
    return ThreadingHTTPServer(("127.0.0.1", port), type("SitePageRequest", (PageRequest,), {"site": site}))


def serve(site: Site, port: int, ready: Callable[[str], None], hours: float) -> None:
    """The page served until a pick is applied, or `hours` have passed; `ready` is told its address."""
    server = server_for(site, port)
    limit = threading.Timer(hours * 3600, server.shutdown)
    limit.daemon = True
    limit.start()
    try:
        ready(f"http://127.0.0.1:{server.server_address[1]}/")
        server.serve_forever()
    finally:
        limit.cancel()
        server.server_close()
