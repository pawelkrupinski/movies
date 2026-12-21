"""GitHub as the trend tools read it (scripts/ci/ci_trends.py): the API through urllib with GH_TOKEN/GITHUB_TOKEN when set
(the collector), else the `gh` CLI (a laptop), with a disk cache for what cannot change any more -- a completed run's
jobs and metrics artifacts -- and a run's record built from them.

    from trend_github import GitHub, record_of, latest_attempts
"""
from __future__ import annotations

import io
import json
import os
import re
import subprocess
import urllib.parse
import sys
import zipfile
from functools import partial
from typing import Any, Callable, Dict, Iterable, List, Mapping, Optional, Tuple, TypeGuard

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import atomic  # noqa: E402
import ci_machine  # noqa: E402

from trend_records import Record, job_record, run_record

METRICS_ARTIFACT_PREFIX = "ci-metrics-"
# Where completed runs' jobs and metrics are kept: CI_TIMINGS_CACHE, else systemd's STATE_DIRECTORY (the collector),
# else the user's cache. A cache that cannot be written is skipped, never an error.
def cache_dir_in(env: Mapping[str, str]) -> str:
    return env.get("CI_TIMINGS_CACHE") or (
        os.path.join(env["STATE_DIRECTORY"].split(":")[0], "cache") if env.get("STATE_DIRECTORY")
        else os.path.join(env.get("XDG_CACHE_HOME") or os.path.expanduser("~/.cache"), "ci-timings"))


DEFAULT_REPOSITORY = "pawelkrupinski/movies"


Machine = ci_machine.Machine


def system() -> Machine:
    """The machine these tools run on: its environment, its clock, its processes."""
    return ci_machine


def origin_repository(machine: Machine) -> str:
    """OWNER/REPO of the checkout's `origin`; this project's when there is none to read."""
    try:
        done = machine.run(["git", "remote", "get-url", "origin"], capture_output=True, timeout=10)
    except OSError:
        return DEFAULT_REPOSITORY
    match = re.search(r"github\.com[:/](.+?)(\.git)?$", done.stdout.strip()) if done.returncode == 0 else None
    return match.group(1) if match else DEFAULT_REPOSITORY


GH_TIMEOUT_SECONDS = 120
_NEXT_PAGE = re.compile(r'<([^>]+)>;\s*rel="next"')
Page = Tuple[Any, Optional[str]]


# An artifact download redirects to a signed blob-storage URL, which refuses a request that also carries the API's
# bearer token: the token stays on api.github.com.
DropAuthOnRedirect = ci_machine.DropAuthOnRedirect


def parse_metrics(text: str) -> List[Record]:
    lines: List[Record] = []
    for raw in text.splitlines():
        raw = raw.strip()
        if raw.startswith("{"):
            try:
                lines.append(json.loads(raw))
            except ValueError:
                continue
    return lines


def _gh_cli(url: str) -> Tuple[bytes, str]:
    """One GET through `gh api -i`: the body and the `Link` header."""
    args = ["gh", "api", "-i", url.replace("https://api.github.com/", "")]
    done = ci_machine.capture_bytes(args, timeout=GH_TIMEOUT_SECONDS)
    return split_response(done.stdout)


def split_response(raw: bytes) -> Tuple[bytes, str]:
    """`gh api -i`'s output as its body and its `Link` header (the last one, "" when none)."""
    head, _, body = raw.partition(b"\r\n\r\n")
    if not body and b"\n\n" in raw:
        head, _, body = raw.partition(b"\n\n")
    link = ""
    for line in head.decode(errors="replace").splitlines():
        if line.lower().startswith("link:"):
            link = line.split(":", 1)[1]
    return body, link


def _api_request(url: str, token: str) -> Tuple[bytes, str]:
    """One GET with the bearer token: the body and the `Link` header."""
    request = ci_machine.http_request(url, headers={"Authorization": "Bearer " + token,
                                                    "Accept": "application/vnd.github+json",
                                                    "X-GitHub-Api-Version": "2022-11-28"})
    with ci_machine.open_dropping_auth(request, timeout=GH_TIMEOUT_SECONDS) as response:
        return response.read(), response.headers.get("Link") or ""


def token_in(env: Mapping[str, str], given: Optional[str]) -> Optional[str]:
    """The token handed in (even an empty one: no API token), else GH_TOKEN, else GITHUB_TOKEN; None (the `gh` CLI
    answers) when none is set."""
    return given if given is not None else env.get("GH_TOKEN") or env.get("GITHUB_TOKEN")


def runs_path(workflow: Optional[str], branch: Optional[str], created: Optional[str], status: str) -> str:
    """The API path listing a workflow's (or the repository's) runs, filtered; 100 a page."""
    query = {"per_page": "100", "status": status, **({"branch": branch} if branch else {}),
             **({"created": created} if created else {})}
    base = ("actions/workflows/%s/runs" % workflow) if workflow else "actions/runs"
    return base + "?" + urllib.parse.urlencode(query)


def runs_in(pages: List[Any], limit: Optional[int]) -> List[Record]:
    """The runs of the fetched pages, cut to `limit` when one is given."""
    found = [run for page in pages for run in page["workflow_runs"]]
    return found[:limit] if limit else found


def page_of(body: bytes, link: str, raw: bool) -> Page:
    """A response as a page: its body (decoded unless `raw`) and the `rel=next` link's URL, if any."""
    following = _NEXT_PAGE.search(link)
    return body if raw else json.loads(body.decode() or "null"), (following.group(1) if following else None)


def first(page: Page) -> Any:
    """A page's document."""
    return page[0]


def single_document(raw: bool, pages: int) -> bool:
    """Whether a request is one GET: a raw download, or one page asked."""
    return raw or pages == 1


def more_pages(following: Optional[str], documents: List[Any], pages: int) -> TypeGuard[str]:
    """Whether to follow the next link: there is one, and fewer than `pages` documents are held."""
    return bool(following) and len(documents) < pages


def attempt_of(run: Record) -> Any:
    """The run's attempt number (the first when it names none)."""
    return run.get("run_attempt") or 1


def is_completed(run: Record) -> bool:
    return run.get("status") == "completed"


def jobs_cache_name(run: Record) -> str:
    """The cache file of a completed run's jobs."""
    return "jobs-%s-%s.json" % (run["id"], attempt_of(run))


def job_items(pages: Iterable[Record]) -> List[Record]:
    """The jobs of every page."""
    return [job for page in pages for job in page["jobs"]]


def named_runner(lines: List[Record]) -> Optional[List[Record]]:
    """The metrics lines when one names a runner, else None."""
    return lines if any(line.get("runner_name") for line in lines) else None


def with_lines(named: Iterable[Tuple[str, Optional[List[Record]]]]) -> Dict[str, List[Record]]:
    """The artifacts that gave metrics lines, by name."""
    return {name: lines for name, lines in named if lines}


class GitHub:
    """The API, with a disk cache for what cannot change any more: a completed run's jobs and metrics artifacts."""

    def __init__(self, repo: str, env: Mapping[str, str], cache_dir: Optional[str] = None, token: Optional[str] = None) -> None:
        self.repo = repo
        self.cache_dir = os.path.join(cache_dir or cache_dir_in(env), repo.replace("/", "_"))
        self.token = token_in(env, token)
        self.calls = 0

    def _url(self, path: str) -> str:
        path = path if path.startswith("repos/") else "repos/%s/%s" % (self.repo, path)
        return "https://api.github.com/" + path

    def _get(self, url: str, raw: bool = False, attempts: int = 3) -> Page:
        """One GET, retried twice on a transient failure (a 5xx, a reset, a timeout) after 2 s and 6 s."""
        for attempt in range(attempts - 1):
            try:
                return self._get_once(url, raw)
            except (subprocess.CalledProcessError, subprocess.TimeoutExpired, OSError) as error:
                status = getattr(error, "code", None)
                if status is not None and 400 <= status < 500 and status != 429:
                    raise
                ci_machine.sleep(2 * 3 ** attempt)
        return self._get_once(url, raw)

    def _get_once(self, url: str, raw: bool = False) -> Page:
        self.calls += 1
        body, link = _api_request(url, self.token) if self.token else _gh_cli(url)
        return page_of(body, link, raw)

    def api(self, path: str, raw: bool = False, pages: int = 1) -> Any:
        """One document; with pages > 1, a list of up to that many pages, following `Link: rel=next`."""
        url = self._url(path)
        single = single_document(raw, pages)
        if single:
            return first(self._get(url, raw))
        documents: List[Any] = []
        following: Optional[str] = url
        while more_pages(following, documents, pages):
            document, following = self._get(following)
            documents.append(document)
        return documents

    def cached(self, name: str, compute: Callable[[], Any]) -> Any:
        path = os.path.join(self.cache_dir, name)
        if ci_machine.exists(path):
            return json.loads(ci_machine.read_text(path, encoding="utf-8"))
        value = compute()
        keep_quietly(path, value)
        return value

    def runs(self, workflow: Optional[str] = None, branch: Optional[str] = None, created: Optional[str] = None,
             limit: Optional[int] = None, status: str = "completed") -> List[Record]:
        """Runs newest first; `created` is GitHub's search syntax (`>=2026-11-01`, `a..b`)."""
        pages = self.api(runs_path(workflow, branch, created, status), pages=10)
        return runs_in(pages, limit)

    def run(self, run_id: Any) -> Record:
        return self.api("actions/runs/%s" % run_id)

    def jobs(self, run: Record) -> List[Record]:
        fetch = partial(self._fetch_jobs, run)
        done = is_completed(run)
        if done:
            return self.cached(jobs_cache_name(run), fetch)
        return fetch()

    def _fetch_jobs(self, run: Record) -> List[Record]:
        pages = self.api("actions/runs/%s/attempts/%s/jobs?per_page=100" % (run["id"], attempt_of(run)), pages=5)
        return job_items(pages)

    def _artifact_lines(self, artifact: Record) -> Optional[List[Record]]:
        """The metrics lines of one `ci-metrics-*` artifact; None when it is unreadable or names no runner."""
        try:
            blob = self.api("actions/artifacts/%s/zip" % artifact["id"], raw=True)
            with zipfile.ZipFile(io.BytesIO(blob)) as archive:
                text = archive.read("metrics.jsonl").decode(errors="replace")
        except Exception:  # noqa: BLE001 -- one unreadable artifact never loses the run
            return None
        return named_runner(parse_metrics(text))

    def metrics(self, run: Record) -> Dict[str, List[Record]]:
        """Every job's metrics lines from the run's `ci-metrics-*` artifacts, by artifact name (one runner can upload
        several: metrics_for picks a job's by its runner and start)."""
        cache_name = metrics_cache_name(run)
        fetch = partial(self._fetch_metrics, run)
        return self.cached(cache_name, fetch) if cache_name else fetch()

    def _fetch_metrics(self, run: Record) -> Dict[str, List[Record]]:
        pages = self.api("actions/runs/%s/artifacts?per_page=100" % run["id"], pages=3)
        artifacts = metrics_artifacts(pages)
        return with_lines([(artifact["name"], self._artifact_lines(artifact)) for artifact in artifacts])


def metrics_artifacts(pages: Iterable[Record]) -> List[Record]:
    """The run's unexpired `ci-metrics-*` artifacts out of the API's pages of its artifacts."""
    return [a for page in pages for a in page.get("artifacts", [])
            if not a.get("expired") and a["name"].startswith(METRICS_ARTIFACT_PREFIX)]


def metrics_cache_name(run: Record) -> str:
    """The cache file of a completed run's metrics; "" for a run still going (its artifacts may yet grow)."""
    return "metrics2-%s-%s.json" % (run["id"], run.get("run_attempt") or 1) if run.get("status") == "completed" else ""


def keep_quietly(path: str, value: Any) -> None:
    """Write the cache file; one that cannot be written is skipped, never an error."""
    try:
        atomic.write_json(path, value)
    except OSError:
        pass


def record_of(github: GitHub, run: Record, with_metrics: bool = True) -> Record:
    """The run's record: the API's jobs for every timing, the jobs' metrics artifacts for the rest."""
    jobs = github.jobs(run)
    metrics: Dict[str, List[Record]] = {}
    if with_metrics:
        try:
            metrics = github.metrics(run)
        except Exception:  # noqa: BLE001 -- the timings stand without them
            metrics = {}
    return run_record(run, jobs, metrics)


def latest_attempts(records: Iterable[Record]) -> List[Record]:
    kept: Dict[Any, Record] = {}
    for record in records:
        key = record["id"]
        if key not in kept or (record.get("attempt") or 1) > (kept[key].get("attempt") or 1):
            kept[key] = record
    return list(kept.values())


def job_windows(github: GitHub, run: Record) -> List[Tuple[float, float]]:
    """The (start, end) of every job of `run` that ran a step: what a run's slot saturation is counted from."""
    records = [job_record(job) for job in github.jobs(run)]
    return [(record["s"], record["e"]) for record in records if record]
