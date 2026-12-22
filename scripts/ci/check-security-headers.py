#!/usr/bin/env python3
"""Assert the live sites' security headers, and exit non-zero naming every one that is wrong.

WHY IT EXISTS. Two regressions reached production with nothing watching the RESPONSES:
`/api/me` granted `Access-Control-Allow-Credentials: true` to any Origin, so any page on the web
could read a signed-in visitor's state with their cookie; and HSTS was one week, not a year. Both
were header values -- no test layer renders a response through Caddy and Cloudflare, and no alert
reads a header -- so the only place they can be checked is against the real hosts.

What it asserts, per host (kinowo.net, showtimes.cc):
  1. /api/me, GET and a PUT preflight, with a FOREIGN Origin: no `Access-Control-Allow-Credentials:
     true`. A wildcard `Access-Control-Allow-Origin: *` without credentials is fine -- that is the
     public API -- and browsers refuse to combine `*` with credentials anyway.
  2. `Strict-Transport-Security` with `max-age` of at least one year, on every response checked.
  3. The session cookie (`PLAY_SESSION`, set by /auth/google/start) carries `Secure` -- ENFORCED
     when REQUIRE_SECURE_SESSION_COOKIE=true, which the workflow sets now that
     `KINOWO_SESSION_SECURE` is live on both hosts; without it a missing `Secure` is only a
     GitHub warning (for a run against a host that has not turned it on).

AN UNREACHABLE ORIGIN IS A FAILURE, NOT A PASS. Datacenter IPs (GitHub's runners)
are Cloudflare Bot-Fight-Mode material on both zones (2026-09-15), and a challenge page carries
none of the headers checked here -- so "no ACAC header" would pass against a page that is not
ours. Every request therefore has an EXPECTED status (401 anonymous /api/me, 2xx preflight, 303
OAuth start), and anything else fails with the status and `cf-mitigated` named.

DIRECT FIRST, WITH THE EDGE KEY. Runs #2239 on (2026-10-27): the check went
through the Decodo residential proxy only, and Decodo's account went dark (CONNECT 503 on every
port), so a header check of our own sites failed for a third party's reason. Bot Fight Mode has no
custom-rule skip on the Free plan; its one exception is an IP Access Rule, matched first. So both
zones Allow the former CI host's address (162.55.0.154), and a custom rule BLOCKS that address on
kinowo.net / showtimes.cc unless the request carries `X-Kinowo-Edge-Check: <EDGE_CHECK_KEY>` --
the bypass is the address AND the secret, nothing else (infra/bin/cloudflare-ci-edge-allow sets
both up). Every request goes direct with that header; only a direct answer that is not the
origin's (a 403, or no connection) is retried through the proxy, when DECODO_PROXY_USER /
DECODO_PROXY_PASS are set. The proxy is the fallback, never the verdict's excuse: a challenge
through either path is still a failure.

THE PROXY IS A POOL, AND A DEAD PORT IS NAMED AS THE PROXY'S. Decodo's ports are one static IP
each; the pool is the worker's, read from its committed residential-proxy.properties. Runs #2173
and #2188 (2026-10-27): the one port this check used to pin, 10001, answered `503` on the tunnel
for every request while both origins were healthy (retrying that same port three times changed
nothing). A proxy-side error (the CONNECT tunnel refused, or a timeout / refused / reset connection
while reaching the proxy) now moves the request to the next port, and the dead port is skipped for
the rest of the run; only when every port has failed does the check report `proxy unavailable
(Decodo ...)` with each port's error -- still a failure, since nothing about the origin was checked.

A THIRD PARTY'S FAILURE IS AN ALERT, NOT A RED RUN (ci-failures-2026-10-30, recommendation 2). A request the origin
never answered -- no connection, the proxy pool dark, a Cloudflare challenge (`cf-mitigated`) -- says nothing about our
headers, so it is no regression of ours: when every failure is of that kind the check exits 3 (UNREACHED), which the
workflow turns into an alert (one tracked issue, refreshed while it lasts, closed by the next clean run) and a green
run. Any header the origin DID answer wrongly exits 1 as before: that is our code.

Usage: check-security-headers.py [host ...]     (default: kinowo.net showtimes.cc)
Exit: 0 every check passed; 1 a header regression (ours); 3 only unreached origins (a third party's: an alert).
The pure `evaluate_*` functions are unit-tested offline by check_security_headers_test.py.
"""
from __future__ import annotations

import os
import re
import sys
import urllib.error
import urllib.parse
import urllib.request
from itertools import chain
from typing import Any, Callable, Collection, Dict, Iterable, List, NamedTuple, Protocol, Sequence, Tuple, Union

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import ci_machine  # noqa: E402
import proxy_properties  # noqa: E402
from seams import tool_files  # noqa: E402


Headers = List[Tuple[str, str]]
Status = Union[int, str]  # an HTTP status, or the words for a request the origin never answered


class Opener(Protocol):
    """What a request is sent through: urllib's opener, the direct-then-proxy pair, or a pool of proxy ports."""

    def open(self, request: urllib.request.Request, timeout: float) -> Any: ...


def proxy_pool() -> Tuple[str, List[str]]:
    """The residential pool's host and ports, the committed properties file read through Files."""
    return proxy_properties.pool(tool_files.Files.here().read_text(proxy_properties.DEFAULT))


HOSTS = ("kinowo.net", "showtimes.cc")
ONE_YEAR = 365 * 24 * 3600
FOREIGN_ORIGIN = "https://security-check.invalid"
SESSION_COOKIE = "PLAY_SESSION"
PROXY_UNAVAILABLE = "proxy unavailable (Decodo"
EDGE_CHECK_HEADER = "X-Kinowo-Edge-Check"


def header(headers: Iterable[Tuple[str, str]], name: str) -> List[str]:
    """Every value of `name` (case-insensitive) in a list of (name, value) pairs."""
    return [v for k, v in headers if k.lower() == name.lower()]


def reachability_failures(what: str, status: Status, expected: Collection[int], headers: Headers) -> List[str]:
    """A response that is not the origin answering the way it always does is not evidence."""
    if status in expected:  # an int the origin answered with (a words-status is never in `expected`)
        return []
    if str(status).startswith(PROXY_UNAVAILABLE):
        return ["%s: %s -- the origin was not reached, so nothing about it could be checked" % (what, status)]
    mitigated = header(headers, "cf-mitigated")
    return ["%s: got HTTP %s, expected %s%s -- not the origin's answer, so nothing else about it "
            "can be checked" % (what, status, "/".join(map(str, sorted(expected))),
                                " (cf-mitigated: %s)" % mitigated[0] if mitigated else "")]


def unreached(status: Status, headers: Headers) -> bool:
    """Whether the origin never answered: no connection, the proxy pool dark, or a Cloudflare challenge in its place."""
    return not isinstance(status, int) or bool(header(headers, "cf-mitigated"))


UNREACHED = 3


def hsts_failures(what: str, headers: Headers) -> List[str]:
    values = header(headers, "strict-transport-security")
    if not values:
        return ["%s: no Strict-Transport-Security header" % what]
    match = re.search(r"max-age\s*=\s*\"?(\d+)", values[0], re.IGNORECASE)
    if not match:
        return ["%s: Strict-Transport-Security has no max-age: %r" % (what, values[0])]
    if int(match.group(1)) < ONE_YEAR:
        return ["%s: HSTS max-age=%s is under a year (%d)" % (what, match.group(1), ONE_YEAR)]
    return []


def evaluate_cors(what: str, status: Status, expected: Collection[int], headers: Headers) -> List[str]:
    """No credentials for a foreign Origin, on an origin-answered response with a year of HSTS."""
    failures = reachability_failures(what, status, expected, headers)
    if failures:
        return failures
    if any(v.strip().lower() == "true" for v in header(headers, "access-control-allow-credentials")):
        failures.append("%s: Access-Control-Allow-Credentials: true for foreign Origin %s (Allow-Origin: %s) "
                        "-- any site can read a signed-in visitor's state"
                        % (what, FOREIGN_ORIGIN, ", ".join(header(headers, "access-control-allow-origin")) or "-"))
    return failures + hsts_failures(what, headers)


def evaluate_session_cookie(what: str, status: Status, headers: Headers, require_secure: bool) -> Tuple[List[str], List[str]]:
    """Returns (failures, warnings)."""
    failures = reachability_failures(what, status, {303}, headers)
    if failures:
        return failures, []
    failures = hsts_failures(what, headers)
    cookies = [c for c in header(headers, "set-cookie") if c.split("=", 1)[0].strip() == SESSION_COOKIE]
    if not cookies:
        return failures + ["%s: no %s Set-Cookie -- the check cannot see the session cookie any more"
                           % (what, SESSION_COOKIE)], []
    attributes = {a.split("=", 1)[0].strip().lower() for a in cookies[0].split(";")[1:]}
    if "secure" in attributes:
        return failures, []
    message = "%s: the %s cookie is not Secure" % (what, SESSION_COOKIE)
    return (failures + [message], []) if require_secure else (failures, [message])


def _proxy_credentials() -> Tuple[str, str]:
    return ci_machine.environment().get("DECODO_PROXY_USER", "").strip(), ci_machine.environment().get("DECODO_PROXY_PASS", "").strip()


def _edge_check_key() -> str:
    return ci_machine.environment().get("EDGE_CHECK_KEY", "").strip()


def redact(text: str) -> str:
    """`text` with any URL userinfo, the proxy credentials and the edge key (raw or URL-quoted)
    masked. A failed fetch's text goes into an `::error::` line of a public run log, and the proxy
    URL carries the Decodo user and password."""
    return masked(text, _proxy_credentials() + (_edge_check_key(),))


def masked(text: str, secrets: Iterable[str]) -> str:
    """`text` with URL userinfo and each non-empty secret (raw or URL-quoted, longest first) replaced by ***."""
    text = re.sub(r"(\w+://)[^/@\s]+@", r"\1***@", text)
    forms = {form for secret in secrets if secret for form in (secret, urllib.parse.quote(secret, safe=""))}
    for form in sorted(forms, key=len, reverse=True):  # longest first: a secret inside another must not leave its tail
        text = text.replace(form, "***")
    return text


class ProxyPoolUnavailable(Exception):
    pass


class ProxyPool:
    """An opener over every port of the pool: a request goes through the port the last one
    succeeded on; a proxy-side error retires that port for the run and moves on to the next."""

    def __init__(self, host: str, ports: Iterable[str], open_via: Callable[[str, urllib.request.Request, float], Any]) -> None:
        self.host, self.ports, self.open_via = host, list(ports), open_via
        self.dead: Dict[str, str] = {}

    def open(self, request: urllib.request.Request, timeout: float) -> Any:
        for port in [port for port in self.ports if port not in self.dead]:
            try:
                return self.open_via(port, request, timeout)
            except Exception as error:  # noqa: BLE001 -- sorted below: only a proxy-side error moves on
                if not is_proxy_side(error):
                    raise
                self.dead[port] = _describe(error)
                print("Decodo %s:%s retired for this run (%s %s): %s"
                      % (self.host, port, request.get_method(), request.full_url, self.dead[port]))
        raise ProxyPoolUnavailable("every port of %s failed: %s" % (self.host, "; ".join(
            "%s: %s" % (port, self.dead[port]) for port in self.ports)))


def fallback_note(request: urllib.request.Request, error: urllib.error.URLError) -> str:
    """What to say of a direct answer that is retried through the proxy (a 403 or no connection); any other HTTP status is raised."""
    if isinstance(error, urllib.error.HTTPError):
        return challenge_note(request, error)
    return "direct %s %s: %s -- retrying through the proxy" % (request.get_method(), request.full_url, _describe(error))


def challenge_note(request: urllib.request.Request, error: urllib.error.HTTPError) -> str:
    """The note for a direct 403 (with Cloudflare's mitigation, when named); any other status is raised."""
    if error.code != 403:
        raise error
    mitigated = "".join(" (cf-mitigated: %s)" % v for v in header(list(error.headers.items()), "cf-mitigated"))
    return "direct %s %s: HTTP 403%s -- retrying through the proxy" % (request.get_method(), request.full_url, mitigated)


class DirectThenProxy:
    """Direct first; a direct answer that is not the origin's -- a 403 (Cloudflare's challenge or
    the edge-key rule's block) or no connection at all -- is tried once more through the proxy.
    Whatever the proxy answers is the verdict, so a challenge there still fails the check."""

    def __init__(self, direct: Opener, proxy: Opener) -> None:
        self.direct, self.proxy = direct, proxy

    def open(self, request: urllib.request.Request, timeout: float) -> Any:
        try:
            return self.direct.open(request, timeout=timeout)
        except urllib.error.URLError as error:  # an HTTPError is one: a 403 or no connection is retried, any other raised
            print(fallback_note(request, error))
        return self.proxy.open(request, timeout)


def _opener() -> Opener:
    direct = ci_machine.no_redirect_opener()
    user, password = _proxy_credentials()
    return DirectThenProxy(direct, proxy_pool_of(user, password)) if has_credentials(user, password) else direct


def has_credentials(user: str, password: str) -> bool:
    return bool(user and password)


def proxy_url(user: str, password: str, host: str, port: str) -> str:
    return "http://%s:%s@%s:%s" % (urllib.parse.quote(user, safe=""), urllib.parse.quote(password, safe=""), host, port)


class ProxyOpeners:
    """One opener a proxy port, made on first use."""

    def __init__(self, user: str, password: str, host: str) -> None:
        self.user, self.password, self.host = user, password, host
        self.openers: Dict[str, Any] = {}

    def open_via(self, port: str, request: urllib.request.Request, timeout: float) -> Any:
        if port not in self.openers:
            self.openers[port] = ci_machine.no_redirect_opener(proxy_url(self.user, self.password, self.host, port))
        return self.openers[port].open(request, timeout=timeout)


def proxy_pool_of(user: str, password: str) -> ProxyPool:
    host, ports = proxy_pool()
    return ProxyPool(host, ports, ProxyOpeners(user, password, host).open_via)


def is_proxy_side(error: BaseException) -> bool:
    """urllib wraps what fails while connecting -- reaching the proxy, its CONNECT tunnel -- in a
    URLError; a tunnel the proxy refused reads `Tunnel connection failed: <status>`. A TLS error
    is the origin's certificate, through a tunnel that worked."""
    if not isinstance(error, urllib.error.URLError) or isinstance(error, urllib.error.HTTPError):
        return False
    reason = error.reason
    if isinstance(reason, (TimeoutError, ConnectionError)):
        return True
    return isinstance(reason, OSError) and str(reason).startswith("Tunnel connection failed")


def _describe(error: BaseException) -> str:
    return redact("%s: %s" % (type(error).__name__, error))


def request_headers(key: str, headers: Dict[str, str]) -> Dict[str, str]:
    """The check's request headers: its user agent, the edge key when there is one, then the probe's own."""
    return {"User-Agent": "kinowo-security-headers-check", **({EDGE_CHECK_HEADER: key} if key else {}), **headers}


def failed_answer(error: Exception) -> Tuple[Status, Headers]:
    """A failed request as an answer: an HTTP status is the origin's, a dead proxy pool and any other failure are unreached."""
    if isinstance(error, urllib.error.HTTPError):
        return error.code, list(error.headers.items())
    if isinstance(error, ProxyPoolUnavailable):
        return "%s): %s" % (PROXY_UNAVAILABLE, redact(str(error))), []
    return "unreachable (%s)" % _describe(error), []


def fetch(opener: Opener, method: str, url: str, headers: Dict[str, str]) -> Tuple[Status, Headers]:
    request = ci_machine.http_request(url, method=method, headers=request_headers(_edge_check_key(), headers))
    try:
        with opener.open(request, timeout=30) as response:
            return response.status, list(response.headers.items())
    except Exception as error:  # noqa: BLE001 -- any failure is "unreachable", never a traceback
        return failed_answer(error)


class Probe(NamedTuple):
    """One request of a host's check, and how its answer is judged: `expected` statuses, a CORS read or the session cookie's."""
    what: str
    method: str
    url: str
    headers: Dict[str, str]
    expected: Collection[int]
    session: bool


def host_probes(host: str) -> List[Probe]:
    """The three requests a host is checked by: a CORS read, a CORS preflight and the sign-in redirect's session cookie."""
    origin = {"Origin": FOREIGN_ORIGIN}
    return [
        Probe("%s GET /api/me" % host, "GET", "https://%s/api/me" % host, origin, {401}, False),
        Probe("%s OPTIONS /api/me/… (preflight)" % host, "OPTIONS", "https://%s/api/me/pl/hidden-films/x" % host,
              dict(origin, **{"Access-Control-Request-Method": "PUT"}), {200, 204}, False),
        Probe("%s GET /auth/google/start" % host, "GET", "https://%s/auth/google/start" % host, {}, {303}, True)]


def judge_answer(probe: Probe, answer: Tuple[Status, Headers], require_secure: bool) -> Tuple[List[str], List[str], List[str]]:
    """(failures, warnings, unreached) of one answer: unreached when the origin never answered, else its CORS or cookie findings."""
    status, headers = answer
    if status not in probe.expected and unreached(status, headers):
        return [], [], reachability_failures(probe.what, status, probe.expected, headers)
    if probe.session:
        failures, warnings = evaluate_session_cookie(probe.what, status, headers, require_secure)
        return failures, warnings, []
    return evaluate_cors(probe.what, status, probe.expected, headers), [], []


def check_host(opener: Opener, host: str, require_secure: bool) -> Tuple[List[str], List[str], List[str]]:
    """(failures, warnings, unreached): a request the origin never answered goes to `unreached`, judged no further."""
    probes = host_probes(host)
    answers = [fetch(opener, p.method, p.url, p.headers) for p in probes]
    return judge_all(probes, answers, require_secure)


def judge_all(probes: Sequence[Probe], answers: Sequence[Tuple[Status, Headers]],
              require_secure: bool) -> Tuple[List[str], List[str], List[str]]:
    """Every probe's findings, joined in probe order: (failures, warnings, unreached)."""
    judged = [judge_answer(p, a, require_secure) for p, a in zip(probes, answers)]
    return (list(chain.from_iterable(j[0] for j in judged)), list(chain.from_iterable(j[1] for j in judged)),
            list(chain.from_iterable(j[2] for j in judged)))


def main(argv: Sequence[str]) -> int:
    hosts: Sequence[str] = argv[1:] or HOSTS
    require_secure = ci_machine.environment().get("REQUIRE_SECURE_SESSION_COOKIE", "").strip().lower() == "true"
    opener = _opener()
    failures: List[str] = []
    warnings: List[str] = []
    missed: List[str] = []
    for host in hosts:
        host_failures, host_warnings, host_missed = check_host(opener, host, require_secure)
        failures += host_failures
        warnings += host_warnings
        missed += host_missed
    for warning in warnings:
        print("::warning::%s (REQUIRE_SECURE_SESSION_COOKIE is not set, so this is not enforced)" % warning)
    for failure in failures:
        print("::error::%s" % failure)
    for miss in missed:
        print("::warning::UNREACHED %s" % miss)
    if failures:
        return 1
    if missed:
        print("ALERT: %d request(s) never reached the origin (a third party's failure, not a header regression)" % len(missed))
        return UNREACHED
    print("ok  %s: no credentialed CORS for a foreign origin, HSTS >= 1 year%s"
          % (", ".join(hosts), ", Secure session cookie" if require_secure else ""))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
