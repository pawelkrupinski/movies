"""A STUB JSON SERVER on a free local port, the boilerplate the end-to-end gh stub and the store-screenshot backend share:
`serve_json(answer)` runs a server whose every GET or POST is `answer(path, body)` -> (status, JSON value), written as
`application/json` with its length, silent on stderr. A stub supplies only how it reads the request (the path of a GET, the
JSON body of a POST) and what it answers; the server ends with `server.shutdown()`."""
from __future__ import annotations

import json
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from typing import Callable, Tuple

Answer = Callable[[str, bytes], Tuple[int, object]]  # (request path, request body) -> (status, JSON value)


def serve_json(answer: Answer) -> Tuple[ThreadingHTTPServer, str]:
    """(the server, its URL): answering on a daemon thread."""

    class Handler(BaseHTTPRequestHandler):
        def respond(self) -> None:
            body = self.rfile.read(int(self.headers.get("Content-Length") or 0))
            status, value = answer(self.path, body)
            data = json.dumps(value).encode()
            self.send_response(status)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        do_GET = respond  # noqa: N815 -- http.server's name
        do_POST = respond  # noqa: N815 -- http.server's name

        def log_message(self, format: str, *args: object) -> None:  # noqa: A002 -- the base class's name
            pass

    server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    return server, f"http://127.0.0.1:{server.server_address[1]}"
