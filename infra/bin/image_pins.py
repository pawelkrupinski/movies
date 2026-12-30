#!/usr/bin/env python3
"""Every container image pin no other bumper owns, checked against its registry each week.

WHY THIS EXISTS. infra/bin/nix-update moves the Nix side (flake inputs, mongod), scala-steward.yml the sbt side and
renovate.json only Gradle. Nothing looked at the container images: the Dockerfile's two bases, the buildx BuildKit
image, the Swift CI container, and the cluster's own components in movies-gitops (Flux, kube-state-metrics, Reloader,
Headlamp) -- which were found months behind on 2026-10-23 (docs/proposals/2026-10-23-dependency-and-flag-audit.md).

WHAT IT DOES. For each pin in PINS it reads the tag (and digest) from the file, lists the registry's tags over the
OCI distribution API (anonymous bearer token, paginated) and decides by the pin's policy:

  digest   the tag is a floating one (`27-jdk`): refresh the @sha256 to what the tag points at now.
  minor    take the newest tag within the current major.
  report   never rewrite; list what is newer (a new major, an OS release, a tag other files must move with).

A NEWER MAJOR of a `digest` or `minor` pin is proposed ON ITS OWN (the owner, 2026-12-30: "make these jobs propose major
bumps ... or make them create a separate PR"): its change is made from the files as they are on main, never written
to the tree, and `write_majors` puts it in <out>/major/<name>/ for infra/bin/propose-pr's `--branch-prefix`
(nix-update/major-<name> here, image-pins/major-<name> in movies-gitops). Never folded into the weekly /all PR, and
never merged by machine. A `report` pin's major stays listed: it moves with files no tag rewrite reaches.

A pin may RESTATE some of its image's own env (`restate`): each file's `ENV <name>=<value>` line is set to the value
the pinned digest's config carries (its linux/amd64 image), whenever the pin is written and whenever that line has
gone stale. The Dockerfile's runtime stage restates the jdk stage's JAVA_VERSION (ENV does not cross stages) and fails
its build unless it equals the one the jdk stage's image set (recorded beside the runtime it links): a digest moved
alone to Temurin 27.0.1 left jdk-27+35 and failed every image build (Main #2547).

TWO PULL REQUESTS, ONE PER REPOSITORY (both CLAUDE.md's sanctioned bot PRs). This checkout's pins are rewritten by
infra/bin/nix-update into its weekly PR (nix-update/all). The pins in the movies-gitops checkout (infra/kubernetes,
gitignored here, put there by infra/bin/fetch-gitops) are rewritten by `--gitops-out` into that repository's own PR
(branch GITOPS_BRANCH, opened by infra/bin/propose-pr): a merge there IS the deploy (Flux reconciles every add-on
directory), so the reviewer is the gate. Each body lists the other repository's pins too, saying where they move.
Only a plain image-tag bump is made by machine: the upstream release's RBAC, args or CRDs are NOT carried, so each
body says to read the release notes. Flux stays `report`: its pin is a generated manifest (`flux install --export`),
not a tag, and its controllers are applied by hand (movies-gitops' README).

  infra/bin/image_pins.py                    # the table, live; nothing written
  infra/bin/image_pins.py --gitops-out DIR   # rewrite movies-gitops' pins in place; DIR gets title, body.md, changes.patch
  infra/bin/image_pins_test.py               # offline: tag choice, rewrites, the registry protocol, every real pin's shape

Imported by infra/bin/nix-update (`update(write={"repo"})`). Python 3.9 (scripts/run-script-tests' floor).
"""

import argparse
import difflib
import pathlib
import re
import sys
import urllib.parse
from typing import Any, Collection, Dict, Iterable, List, Match, Optional, Pattern, Tuple

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "scripts" / "lib"))
from seams.tool_http import Http, Response  # noqa: E402

ROOT = pathlib.Path(__file__).resolve().parents[2]  # the git checkout
GITOPS = ROOT / "infra" / "kubernetes"  # infra/bin/fetch-gitops' checkout of movies-gitops
USER_AGENT = "kinowo-infra-image-pins"
GITOPS_BRANCH = "image-pins/all"  # the movies-gitops PR's branch, rebuilt from its main every week
K3S_RULES = "infra/nix/files/monitoring/rules/k3s.rules"  # the alert rules that read kube-state-metrics' series

DOCKER_HUB = "https://registry-1.docker.io"
GHCR = "https://ghcr.io"
K8S = "https://registry.k8s.io"

SEMVER = r"v?(\d+)\.(\d+)\.(\d+)"

Row = Dict[str, Any]  # one pin's check: name, files, own_files, current, latest, later, action, note, gitops


def image_ref(path: str) -> str:
    """`[registry/][namespace/]path:<tag>[@sha256:<digest>]`, bare or registry-qualified, as named groups."""
    return (r"(?<![\w.-])(?:[\w.-]+/)*" + re.escape(path)
            + r":(?P<tag>[\w][\w.-]*)(?:@(?P<digest>sha256:[0-9a-f]{64}))?(?![\w.-])")


class Pin:
    def __init__(self, name: str, files: List[str], registry: str, repository: str, policy: str, tag_key: str = SEMVER,
                 pattern: Optional[str] = None, root: str = "repo", note: str = "", restate: Iterable[str] = (),
                 releases: str = "") -> None:
        self.name, self.files, self.registry, self.repository = name, files, registry, repository
        self.policy, self.tag_key, self.root, self.note, self.restate = policy, tag_key, root, note, tuple(restate)
        self.releases = releases  # the release notes' URL, `{tag}` the release
        self.pattern = re.compile(pattern or image_ref(repository.split("/", 1)[1] if repository.startswith("library/")
                                                       else repository), re.M)

    def base(self, root: pathlib.Path, gitops: pathlib.Path) -> pathlib.Path:
        return root if self.root == "repo" else gitops


PINS: List[Pin] = [
    Pin("eclipse-temurin", ["Dockerfile"], DOCKER_HUB, "library/eclipse-temurin", "digest", tag_key=r"(\d+)-jdk",
        restate=("JAVA_VERSION",), releases="https://adoptium.net/temurin/release-notes/",
        note="JdkVersionParitySpec holds the major to CI's JDK: a new major is its own PR, which moves CI's JDK too"),
    # An even year's .04 is an LTS; Docker Hub tags a development release (27.04) months before it ships.
    Pin("ubuntu", ["Dockerfile", "scripts/run-script-tests"], DOCKER_HUB, "library/ubuntu", "digest",
        tag_key=r"(\d[02468])\.(04)", releases="https://documentation.ubuntu.com/release-notes/",
        note="LTS releases only; the runtime base, and CI's script-test container: the digest is refreshed, a new "
        "release is its own PR"),
    Pin("moby/buildkit", [".github/actions/setup-buildx/action.yml"], DOCKER_HUB, "moby/buildkit", "minor",
        releases="https://github.com/moby/buildkit/releases/tag/{tag}"),
    Pin("swift", [".github/workflows/ios.yml", "scripts/ios_compile_check.py"], DOCKER_HUB, "library/swift", "report",
        tag_key=r"(\d+)\.(\d+)(?:\.(\d+))?", note="moves with ci.yml's Xcode/Swift pins (ActionPinningSpec)"),
    Pin("flux", ["flux/gotk-components.yaml"], GHCR, "fluxcd/flux-cli", "report", root="gitops",
        pattern=r"^# Flux Version: (?P<tag>v[\d.]+)$",
        note="regenerate flux/gotk-components.yaml with `flux install --export` of the new CLI; every controller moves with it"),
    Pin("kube-state-metrics", ["kube-state-metrics/deployment.yaml"], K8S, "kube-state-metrics/kube-state-metrics",
        "minor", root="gitops", note="k3s.rules reads its metric names: read the release notes for renamed series",
        releases="https://github.com/kubernetes/kube-state-metrics/releases/tag/{tag}"),
    Pin("reloader", ["reloader/deployment.yaml"], GHCR, "stakater/reloader", "minor", root="gitops",
        note="only the image moves: compare the release's RBAC and flags with reloader/deployment.yaml",
        releases="https://github.com/stakater/Reloader/releases/tag/{tag}"),
    Pin("headlamp", ["headlamp/deployment.yaml"], GHCR, "headlamp-k8s/headlamp", "minor", root="gitops",
        note="only the image moves: compare the release's RBAC and args with headlamp/",
        releases="https://github.com/kubernetes-sigs/headlamp/releases/tag/{tag}"),
]


# ---- tags ----------------------------------------------------------------------------------------

def key(tag: str, tag_key: str) -> Optional[Tuple[int, ...]]:
    m = re.fullmatch(tag_key, tag)
    return tuple(int(g or 0) for g in m.groups()) if m else None


def choose(current: str, tags: Iterable[str], tag_key: str) -> Tuple[Optional[str], Optional[str]]:
    """(newest tag within current's major or None, newest tag of a later major or None)."""
    now = key(current, tag_key)
    if now is None:
        raise ValueError(f"the pinned tag {current!r} does not read as {tag_key}")
    keyed = sorted(((k, t) for t in set(tags) if (k := key(t, tag_key)) is not None), key=lambda kt: kt[0])
    same = [t for k, t in keyed if k[0] == now[0] and k > now]
    later = [t for k, t in keyed if k[0] > now[0]]
    return _last(same), _last(later)


def _last(tags: List[str]) -> Optional[str]:
    return tags[-1] if tags else None


# ---- the files -----------------------------------------------------------------------------------

def read_pin(text: str, pattern: Pattern[str]) -> Tuple[str, Optional[str]]:
    """(tag, digest or None) -- every occurrence in the file must agree. Refuses a file that names none."""
    found = {(m["tag"], m.groupdict().get("digest")) for m in pattern.finditer(text)}
    if not found:
        raise ValueError(f"names no {pattern.pattern}")
    if len(found) > 1:
        raise ValueError(f"names it more than one way: {sorted(found, key=str)}")
    return found.pop()


def rewrite(text: str, pattern: Pattern[str], tag: str, digest: Optional[str] = None) -> str:
    """Every occurrence's tag (and digest, when it has one) replaced."""
    def sub(m: Match[str]) -> str:  # a match ends at its tag, or at its digest when it has one
        out = m.group(0)[:m.start("tag") - m.start()] + tag
        return out + ("@" + (digest or m["digest"]) if m.groupdict().get("digest") else "")
    return pattern.sub(sub, text)


def restated(name: str) -> Pattern[str]:
    """A file's `ENV <name>=<value>` line, the value its group."""
    return re.compile(rf"(?m)^(ENV {re.escape(name)}=)(\S+)$")


def restate(text: str, names: Iterable[str], env: Dict[str, str]) -> str:
    """Every `ENV <name>=` line of `names` set to the image's own value. Refuses a file without one, or an image
    whose config does not set it: the weekly run would otherwise move the digest and leave the line stale."""
    for name in names:
        pattern = restated(name)
        if not pattern.search(text):
            raise ValueError(f"no `ENV {name}=` line to restate")
        if name not in env:
            raise ValueError(f"the pinned image sets no {name}")
        text = pattern.sub(lambda m, value=env[name]: m.group(1) + value, text)
    return text


# ---- the registry (OCI distribution API) ---------------------------------------------------------

AUTH_PARAM = re.compile(r'(\w+)="([^"]*)"')
NEXT = re.compile(r'<([^>]+)>\s*;\s*rel="?next"?')
MANIFEST_TYPES = ", ".join([
    "application/vnd.oci.image.index.v1+json", "application/vnd.docker.distribution.manifest.list.v2+json",
    "application/vnd.oci.image.manifest.v1+json", "application/vnd.docker.distribution.manifest.v2+json"])


def next_page(base: str, link_header: str) -> Optional[str]:
    """The URL of the page a registry's `Link: <...>; rel="next"` header names (relative to `base`), or None on the last."""
    link = NEXT.search(link_header)
    return urllib.parse.urljoin(base + "/", link.group(1)) if link else None


class Registry:
    """Anonymous pull access: a 401's `WWW-Authenticate: Bearer realm=..,service=..,scope=..` names the token."""

    def __init__(self, base: str, http: Http) -> None:
        self.base, self.http = base.rstrip("/"), http
        self.tokens: Dict[str, str] = {}

    def _open(self, url: str, repository: str, method: str = "GET", accept: Optional[str] = None) -> Response:
        for attempt in (0, 1):
            answer = self.http.send(method, url, 60, self._headers(repository, accept), None, follow_redirects=True)
            if answer.ok:
                return answer
            challenge = answer.header("www-authenticate") or ""
            if answer.status != 401 or attempt or not challenge.lower().startswith("bearer"):
                raise RuntimeError(f"{method} {url}: HTTP {answer.status}")
            self.tokens[repository] = self._fetch_token(challenge)
        raise AssertionError("the second attempt returns or raises")

    def _headers(self, repository: str, accept: Optional[str]) -> Dict[str, str]:
        headers = {"User-Agent": USER_AGENT}
        if accept:
            headers["Accept"] = accept
        if repository in self.tokens:
            headers["Authorization"] = f"Bearer {self.tokens[repository]}"
        return headers

    def _fetch_token(self, challenge: str) -> str:
        params = dict(AUTH_PARAM.findall(challenge))
        realm = params.pop("realm")
        answer = self.http.get(realm + "?" + urllib.parse.urlencode(params), 60, headers={"User-Agent": USER_AGENT})
        if not answer.ok:
            raise RuntimeError(f"GET {realm}: HTTP {answer.status}")
        body = answer.json()
        return body.get("token") or body["access_token"]

    def tags(self, repository: str) -> List[str]:
        url: Optional[str] = f"{self.base}/v2/{repository}/tags/list?n=1000"
        out: List[str] = []
        while url:
            answer = self._open(url, repository)
            out += answer.json().get("tags") or []
            url = next_page(self.base, answer.header("link") or "")
        return out

    def digest(self, repository: str, tag: str) -> str:
        got = self._open(f"{self.base}/v2/{repository}/manifests/{tag}", repository, "HEAD",
                         MANIFEST_TYPES).header("Docker-Content-Digest")
        if not got:
            raise ValueError(f"{repository}:{tag} answered without a Docker-Content-Digest")
        return got

    def _json(self, repository: str, path: str, accept: Optional[str] = None) -> Dict[str, Any]:
        return self._open(f"{self.base}/v2/{repository}/{path}", repository, accept=accept).json()

    def image_env(self, repository: str, digest: str) -> Dict[str, str]:
        """The env the image at `digest` was built with: a manifest list's linux/amd64 image, its config's Env."""
        manifest = self._json(repository, f"manifests/{digest}", MANIFEST_TYPES)
        if "manifests" in manifest:
            image = amd64_image(manifest, f"{repository}@{digest}")
            manifest = self._json(repository, f"manifests/{image['digest']}", MANIFEST_TYPES)
        return env_of(self._json(repository, f"blobs/{manifest['config']['digest']}"))


def amd64_image(manifest_list: Dict[str, Any], name: str) -> Dict[str, Any]:
    """The linux/amd64 entry of a manifest list."""
    image = next((m for m in manifest_list["manifests"] if m.get("platform", {}).get("architecture") == "amd64"
                  and m.get("platform", {}).get("os", "linux") == "linux"), None)
    if image is None:
        raise ValueError(f"{name} lists no linux/amd64 image")
    return image


def env_of(config: Dict[str, Any]) -> Dict[str, str]:
    """{name: value} of an image config's Env."""
    return dict(e.split("=", 1) for e in (config.get("config") or {}).get("Env") or [])


# ---- one pass ------------------------------------------------------------------------------------

def check(pin: Pin, http: Http, root: pathlib.Path = ROOT, gitops: pathlib.Path = GITOPS, write: Collection[str] = (),
          registry: Optional[Registry] = None) -> Row:
    """{name, files, own_files, current, latest, later, action, note, gitops}; action is current, bumped, behind or held.

    `bumped` is the pin's own repository's pull request moving it; the files are rewritten only when that repository
    ("repo" or "gitops") is in `write` -- nix-update writes this checkout, `--gitops-out` movies-gitops."""
    base = pin.base(root, gitops)
    texts, tag, digest = _read_files(pin, base)
    registry = registry or Registry(pin.registry, http)
    same, later = choose(tag, registry.tags(pin.repository), pin.tag_key)
    row = _row(pin, base, root, tag, digest, later)
    new_tag, new_digest, row["latest"] = _newest(pin, registry, tag, digest, same)
    texts_to_write = _restated(pin, registry, new_digest, texts, row) if pin.restate else texts
    row["action"] = _action(row["latest"], pin.policy, later)
    row["major"] = _major(pin, registry, later, digest, texts)
    if row["action"] == "bumped" and pin.root in write:
        for f, t in texts_to_write.items():
            (base / f).write_text(rewrite(t, pin.pattern, new_tag, new_digest))
    return row


def _major(pin: Pin, registry: Registry, later: Optional[str], digest: Optional[str],
           texts: Dict[str, str]) -> Optional[Dict[str, Any]]:
    """{tag, releases, before, after}: the pin moved to `later`, a newer major, from its files as read (main's), for its
    own pull request -- never written to the tree. None without a later major, and for a `report` pin."""
    if later is None or pin.policy == "report":
        return None
    new_digest = registry.digest(pin.repository, later) if digest else None
    moved = texts
    if pin.restate:
        if new_digest is None:
            raise ValueError(f"{pin.name} restates env but its pin carries no digest")
        env = registry.image_env(pin.repository, new_digest)
        moved = {f: restate(t, pin.restate, env) for f, t in texts.items()}
    return {"tag": later, "releases": pin.releases.format(tag=later), "before": texts,
            "after": {f: rewrite(t, pin.pattern, later, new_digest) for f, t in moved.items()}}


def _restated(pin: Pin, registry: Registry, digest: Optional[str], texts: Dict[str, str], row: Row) -> Dict[str, str]:
    """The pin's texts with each restated env line set to the image's own value; `row`'s label names any that had drifted."""
    if digest is None:
        raise ValueError(f"{pin.name} restates env but its pin carries no digest")
    env = registry.image_env(pin.repository, digest)
    drifted = _drifted(pin.restate, env, texts)
    if drifted:
        row["latest"] = (row["latest"] or row["current"]) + f" ({', '.join(drifted)})"
    return {f: restate(t, pin.restate, env) for f, t in texts.items()}


def _read_files(pin: Pin, base: pathlib.Path) -> Tuple[Dict[str, str], str, Optional[str]]:
    """({file: text}, tag, digest) of a pin's files, which must all say the same."""
    texts = {f: (base / f).read_text() for f in pin.files}
    pins = {f: read_pin(t, pin.pattern) for f, t in texts.items()}
    if len(set(pins.values())) > 1:
        raise ValueError(f"the files disagree: {pins}")
    tag, digest = next(iter(pins.values()))
    return texts, tag, digest


def _row(pin: Pin, base: pathlib.Path, root: pathlib.Path, tag: str, digest: Optional[str],
         later: Optional[str]) -> Dict[str, Any]:
    files = [f if base == root else str(base.relative_to(root) / f) for f in pin.files]
    return {"name": pin.name, "files": files, "current": tag + (f"@{digest[:19]}" if digest else ""), "latest": None,
            "later": later, "own_files": pin.files, "action": "current", "note": pin.note, "gitops": pin.root == "gitops"}


def _drifted(names: Iterable[str], env: Dict[str, str], texts: Dict[str, str]) -> List[str]:
    """`NAME=value` of each restated env a file still states otherwise than the image's config does."""
    return [f"{name}={env[name]}" for name in names
            if any(m.group(2) != env[name] for t in texts.values() for m in restated(name).finditer(t))]


def _action(latest: Optional[str], policy: str, later: Optional[str]) -> str:
    if latest:
        return "behind" if policy == "report" else "bumped"
    return "held" if later else "current"


def _newest(pin: Pin, registry: Registry, tag: str, digest: Optional[str],
            same: Optional[str]) -> Tuple[str, Optional[str], Optional[str]]:
    """(tag, digest, label) the pin moves to: a digest pin re-reads its tag's digest, others take the newest of their major."""
    if pin.policy == "digest":
        fresh = registry.digest(pin.repository, tag)
        return (tag, fresh, f"{tag}@{fresh[:19]}") if fresh != digest else (tag, digest, None)
    return (same, digest, same) if same else (tag, digest, None)


def update(http: Http, root: pathlib.Path = ROOT, gitops: pathlib.Path = GITOPS, write: Collection[str] = (),
           roots: Collection[str] = ("repo", "gitops"), pins: Optional[List[Pin]] = None) -> Tuple[List[Row], List[str]]:
    """(rows, failures): every pin of `roots` checked; one that could not be read is a failure, never `current`."""
    rows: List[Row] = []
    failures: List[str] = []
    for pin in (p for p in (PINS if pins is None else pins) if p.root in roots):
        if pin.root == "gitops" and not (gitops / ".git").exists():
            failures.append(f"**{pin.name}**: no movies-gitops checkout at {gitops} (infra/bin/fetch-gitops) -- not checked")
            continue
        try:
            rows.append(check(pin, http, root, gitops, write))
        except Exception as e:  # network or format: "could not look", never "up to date"
            failures.append(f"**{pin.name}**: could not check -- {e}")
    return rows, failures


def _latest(r: Dict[str, Any]) -> str:
    return (f"**{r['latest']}**" if r["latest"] else "=") + (f" (major: {r['later']})" if r["later"] else "")


def _ours(r: Dict[str, Any], here: str) -> bool:
    return bool(r["gitops"] == (here == "gitops"))


def _bumped(r: Dict[str, Any], here: str) -> str:
    if _ours(r, here):
        return "bumped here"
    return f"bumped in movies-gitops' PR (`{GITOPS_BRANCH}`)" if r["gitops"] else "bumped in movies' nix-update PR"


def _markdown_row(r: Dict[str, Any], here: str) -> str:
    what = {"bumped": _bumped(r, here), "behind": "**bump by hand**" + (" in movies-gitops" if r["gitops"] else ""),
            "held": "newer major: its own PR" if r.get("major") else "newer major only", "current": "current"}[r["action"]]
    files = r["own_files"] if _ours(r, here) else r["files"]  # a path in the PR's own repository reads from its root
    return f"| {r['name']} | {', '.join(f'`{f}`' for f in files)} | {r['current']} | {_latest(r)} | {what} |"


def markdown(rows: List[Row], failures: List[str], here: str = "repo") -> str:
    """A pull request body's section; `here` is the repository the PR is in ("repo" or "gitops")."""
    out = ["| pin | file | current | newest | |", "|---|---|---|---|---|"] + [_markdown_row(r, here) for r in rows]
    notes = [f"- {r['name']}: {r['note']}" for r in rows if r["note"] and r["action"] in ("behind", "held", "bumped")]
    return "\n".join(out + [""] + notes + [f"- {f}" for f in failures]) + "\n"


# ---- movies-gitops' pull request ---------------------------------------------------------------

def k3s_series(root: pathlib.Path = ROOT) -> List[str]:
    """Every kube-state-metrics series (`kube_*`) the alert rules read, sorted."""
    return sorted(set(re.findall(r"\bkube_[a-z_]+\b", (root / K3S_RULES).read_text())))


def gitops_body(rows: List[Row], failures: List[str], root: pathlib.Path = ROOT) -> str:
    """The movies-gitops PR's body: the table, and what a reviewer must check before merging."""
    bumped = [r for r in rows if r["gitops"] and r["action"] == "bumped"]
    out = ["Weekly container image pins (`infra/bin/image_pins.py` in pawelkrupinski/movies, run by its "
           "`.github/workflows/nix-update.yml`): the newest tag within each component's current major.", "",
           "**Merging this deploys it**: Flux reconciles each of these directories. Only the `image:` tag moved -- "
           "an upstream release's RBAC, flags or CRDs are not carried, so read each release's notes first. To leave "
           f"one out, push a commit to `{GITOPS_BRANCH}` reverting it: the weekly run will not overwrite a branch with "
           "commits by anyone but ci-bot.", ""]
    if any(r["name"] == "kube-state-metrics" for r in bumped):
        out += ["> [!WARNING]",
                f"> **kube-state-metrics moved: check `k3s.rules`' series names** (`{K3S_RULES}` in movies) against the "
                "release notes before merging. A renamed or removed series makes its alert silent, not red. It reads: "
                + ", ".join(f"`{s}`" for s in k3s_series(root)), ""]
    return "\n".join(out) + "\n" + markdown(rows, failures, here="gitops")


def major_slug(name: str) -> str:
    """A pin's name as a branch's last segment: `moby/buildkit` -> `moby-buildkit`."""
    return re.sub(r"[^A-Za-z0-9._-]+", "-", name)


def write_proposal(out: pathlib.Path, title: str, body: str, patch: str) -> None:
    """One pull request's input for infra/bin/propose-pr: out/{title, body.md, changes.patch}."""
    out.mkdir(parents=True, exist_ok=True)
    (out / "changes.patch").write_text(patch)
    (out / "title").write_text(title + "\n")
    (out / "body.md").write_text(body)


def patch_of(before: Dict[str, str], after: Dict[str, str]) -> str:
    """A plain unified diff, `git apply`'s -p1 form, made here rather than by `git diff`: no git environment (a hook's
    GIT_DIR) can point it at another repository."""
    return "".join("".join(difflib.unified_diff(text.splitlines(True), after[f].splitlines(True), f"a/{f}", f"b/{f}"))
                   for f, text in before.items())


def major_body(r: Row, root: pathlib.Path = ROOT) -> str:
    """A newer major's own pull request body: where it deploys, its release notes, what moves with it."""
    major = r["major"]
    weekly = GITOPS_BRANCH if r["gitops"] else "nix-update/all"
    directories = sorted({f.split("/", 1)[0] for f in r["own_files"]})
    deploys = (f"Flux reconciles {', '.join(f'`{d}/`' for d in directories)} in the cluster."
               if r["gitops"] else "the next Main run builds with it (a `Dockerfile` base ships to every web and worker pod).")
    out = [f"**{r['name']} {r['current']} -> {major['tag']}: a newer major, proposed on its own** by the weekly "
           "`.github/workflows/nix-update.yml` (`infra/bin/image_pins.py`). It is never folded into the weekly "
           f"`{weekly}` PR and never merged by machine.", "",
           f"**Merging this deploys it**: {deploys}", "",
           f"- Release notes: {major['releases'] or 'the upstream project'} -- read every release from {r['current']} to "
           f"{major['tag']}: only the image moved; an upstream RBAC, flag, argument or CRD change is not carried.",
           f"- Moves with it: {r['note'] or 'nothing else this repository pins'}.",
           f"- Files: {', '.join(f'`{f}`' for f in r['own_files'])}.",
           "- Not now? Push a commit to this branch (the weekly run leaves a branch with a person's commits alone); "
           "closed, it is proposed again next week while the major is newer.", ""]
    if r["name"] == "kube-state-metrics":
        out += [f"> [!WARNING]\n> A major renames series: check the ones `{K3S_RULES}` in movies reads: "
                + ", ".join(f"`{s}`" for s in k3s_series(root)), ""]
    return "\n".join(out) + "\n"


def write_majors(rows: List[Row], out: pathlib.Path, here: str, root: pathlib.Path = ROOT) -> List[str]:
    """Each newer major of `here`'s pins ("repo" or "gitops") as out/major/<name>/; the summary lines."""
    lines = []
    for r in (r for r in rows if r.get("major") and _ours(r, here)):
        major = r["major"]
        write_proposal(out / "major" / major_slug(r["name"]), f"Major: {r['name']} {r['current']} -> {major['tag']}",
                       major_body(r, root), patch_of(major["before"], major["after"]))
        lines.append(f"image {r['name']} {r['current']} -> {major['tag']}: a newer major, proposed in its own PR")
    return lines


def propose_gitops(http: Http, out: pathlib.Path, root: pathlib.Path = ROOT, gitops: pathlib.Path = GITOPS,
                   pins: Optional[List[Pin]] = None) -> List[str]:
    """Rewrite movies-gitops' pins in its checkout and write out/{title, body.md, changes.patch} for propose-pr, and
    each newer major as out/major/<name>/ (its own PR).

    No bump, no patch (propose-pr then proposes nothing). Returns the failures."""
    files = sorted({f for p in (PINS if pins is None else pins) if p.root == "gitops" for f in p.files})
    before = {f: (gitops / f).read_text() for f in files if (gitops / f).exists()}
    rows, failures = update(http, root, gitops, write={"gitops"}, roots=("gitops",), pins=pins)
    bumped = [r for r in rows if r["action"] == "bumped"]
    write_proposal(out, _title(bumped), gitops_body(rows, failures, root),
                   patch_of(before, {f: (gitops / f).read_text() for f in before}))
    write_majors(rows, out, "gitops", root)
    return failures


def _title(bumped: List[Dict[str, Any]]) -> str:
    return "Image pins: " + (", ".join(f"{r['name']} {r['latest']}" for r in bumped) if bumped else "nothing to bump")


DOCSTRING = __doc__ or ""  # None under python -OO


def main() -> int:
    parser = argparse.ArgumentParser(description=DOCSTRING.split("\n")[0])
    parser.add_argument("--gitops-out", type=pathlib.Path, metavar="DIR",
                        help="rewrite movies-gitops' pins in place and write its PR's title, body.md and changes.patch")
    args = parser.parse_args()
    if args.gitops_out:
        failures = propose_gitops(Http.here(), args.gitops_out)
        print((args.gitops_out / "title").read_text() + (args.gitops_out / "body.md").read_text())
    else:
        rows, failures = update(Http.here())
        print(markdown(rows, failures))
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
