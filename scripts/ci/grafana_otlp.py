"""METRICS TO GRAFANA OVER OTLP, the one way the CI reporters push them (scripts/ci; the sparse checkouts that run them
check out this directory): a JSON OTLP payload POSTed to <GRAFANA_URL>/ci/otlp/v1/metrics with the bearer token,
bounded, never following a redirect, never raising.

  post(payload, url, token)  None when pushed, else why not ("HTTP 302", the error)
  post_receiver(payload, endpoint)  the same, straight to a Prometheus OTLP receiver on the private network (no token)
  NoRedirect / OPEN          the handler and the opener it builds
  point / gauge / document   the payload's shape: a gauge's data point at a stamp, a gauge of them, the document of
                             gauges one service (Prometheus's `job` label) pushes -- the one copy every reporter builds on"""
from __future__ import annotations

import json
from typing import Any, Callable, Dict, List, Mapping, Optional

import ci_machine  # noqa: E402

Json = Dict[str, Any]


# A redirect here is the Google sign-in answering instead of the token gate; following it would read the login page's
# 200 as a successful push: the opener that does not follow one (built per call: no network at import).
NoRedirect = ci_machine.NoRedirect
OPEN = ci_machine.open_no_redirect


def post(payload: object, url: str, token: str, opener: Callable[..., Any] = OPEN) -> Optional[str]:
    """Through Grafana's token gate in front of Prometheus's OTLP receiver."""
    return sent(url.rstrip("/") + "/ci/otlp/v1/metrics", payload, {"Authorization": "Bearer " + token}, opener)


def post_receiver(payload: object, endpoint: str, opener: Callable[..., Any] = OPEN) -> Optional[str]:
    """Straight to a Prometheus OTLP receiver's `endpoint` (`http://<host>:9090/api/v1/otlp/v1/metrics`), no token:
    the CI timings poller, on the private network beside it (infra/nix/modules/roles/ci-timings-poller.nix)."""
    return sent(endpoint, payload, {}, opener)


def refusal(status: int) -> Optional[str]:
    """None when the push was answered 200, else why not."""
    return None if status == 200 else "HTTP %s" % status


def sent(url: str, payload: object, headers: Mapping[str, str], opener: Callable[..., Any]) -> Optional[str]:
    """POST the payload as JSON, bounded: None when answered 200, else why not."""
    request = ci_machine.http_request(url, data=json.dumps(payload).encode(), method="POST",
                                      headers={"Content-Type": "application/json", **headers})
    try:
        with opener(request, timeout=20) as response:
            status = response.status
    except Exception as error:  # noqa: BLE001 -- a push never fails its job: the caller says why
        return str(error)
    return refusal(status)


def point(stamp: str, value: float, labels: Mapping[str, object]) -> Json:
    """One data point at `stamp` (Unix nanoseconds, a string), its labels sorted."""
    return {"asDouble": float(value), "timeUnixNano": stamp,
            "attributes": [{"key": key, "value": {"stringValue": str(text)}} for key, text in sorted(labels.items())]}


def gauge(name: str, points: List[Json]) -> Json:
    return {"name": name, "gauge": {"dataPoints": points}}


def document(service: str, metrics: List[Json]) -> Json:
    """The OTLP/JSON payload of `metrics`, pushed as `service` (Prometheus's `job` label)."""
    return {"resourceMetrics": [{
        "resource": {"attributes": [{"key": "service.name", "value": {"stringValue": service}}]},
        "scopeMetrics": [{"metrics": metrics}],
    }]}
