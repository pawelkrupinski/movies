#!/usr/bin/env python3
"""Is the Decodo residential proxy pool up? One line per port, exit 0 if at least one port reached the origin.

A port PASSES when https://kinowo.net/ answered THROUGH the tunnel with an HTTP status below 500 (2xx-4xx; a 3xx is
not followed, it is the origin answering). It FAILS on a proxy-side error: CONNECT `Tunnel connection failed: 503`,
407, a timeout, a refusal, a reset. Exit 0: at least one port passed; 1: none did (Decodo is down); 2: no credentials
(a config error, not a proxy outage). Both failure verdicts are `::error::` annotations, which `agentctl ci-why` ranks
first.
"""
import collections
import os
import sys
import urllib.error
import urllib.parse
from typing import Any, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import ci_machine  # noqa: E402
import script_module  # noqa: E402
sys.path.insert(0, os.path.join(HERE, "..", "lib"))

headers = script_module.load(os.path.join(HERE, "check-security-headers.py"))
proxy_pool = headers.proxy_pool
URL = "https://kinowo.net/"
TIMEOUT = 20


def status_of(opener: Any, request: Any, timeout: float) -> int:
    """The HTTP status of the request through the proxy (an error status is an answer too)."""
    try:
        with opener.open(request, timeout=timeout) as response:
            return int(response.status)
    except urllib.error.HTTPError as error:
        return int(error.code)


def failure_text(error: Exception) -> str:
    """A failure to reach the origin through the proxy, its credentials redacted."""
    return "FAIL " + headers.redact("%s" % (getattr(error, "reason", None) or error))


def answer(status: int) -> Tuple[bool, str]:
    """(passed, text) of an origin's status: below 500 passes."""
    return (True, "ok %s" % status) if status < 500 else (False, "FAIL origin answered %s" % status)


def probe(host: str, port: int, user: str, password: str, url: str = URL, timeout: float = TIMEOUT) -> Tuple[bool, str]:
    """(passed, text) for one port."""
    proxy = "http://%s:%s@%s:%s" % (urllib.parse.quote(user, safe=""), urllib.parse.quote(password, safe=""), host, port)
    opener = ci_machine.no_redirect_opener(proxy)
    request = ci_machine.http_request(url, method="HEAD", headers={"User-Agent": "kinowo-decodo-probe"})
    try:
        status = status_of(opener, request, timeout)
    except Exception as error:  # noqa: BLE001 -- any failure is a proxy-side failure, never a traceback
        return False, failure_text(error)
    return answer(status)


def main():
    user, password = headers._proxy_credentials()
    if not user or not password:
        print("::error::DECODO_PROXY_USER / DECODO_PROXY_PASS are not set: config error, not a proxy outage")
        return 2
    host, ports = proxy_pool()
    passed = 0
    failures = collections.Counter()
    for port in ports:
        ok, text = probe(host, port, user, password)
        passed += ok
        if not ok:
            failures[text] += 1
        print("port %s: %s" % (port, text), flush=True)
    if passed:
        print("DECODO UP: %d/%d ports" % (passed, len(ports)))
        return 0
    causes = ", ".join("%dx %s" % (count, text) for text, count in failures.most_common())
    print("::error::DECODO DOWN: 0/%d ports reached %s through %s (%s)" % (len(ports), URL, host, causes))
    return 1


if __name__ == "__main__":
    sys.exit(main())
