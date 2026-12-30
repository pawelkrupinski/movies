"""The pinned package nix-update bumps itself: mongod (infra/bin/nix-update; its tests are nix-update's `--self-test`).

roles/mongodb-options.nix names the release once (`mongodbVersion = "x.y.z";`) and four tarballs, one
`url = "...${mongodbVersion}...";` + `hash = "sha256-...";` pair per platform. Every url is the
file's own template with the new version put in, so the file and this script cannot disagree
about where the bytes come from.

The weekly bump stays within the current major; the NEXT major (never further: featureCompatibilityVersion moves one
major at a time) is made too, from the files as they are on main, as its own pull request's change (MongodbMajor;
nix_update_body.write_major_proposals), never written to the tree."""

from __future__ import annotations

import base64
import dataclasses
import pathlib
import re
import sys
from typing import Any, Dict, List, Mapping, Optional, Pattern, Sequence, Tuple

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "scripts" / "lib"))
from seams.tool_http import Http, HttpFailed, Response  # noqa: E402
from tool_process import Command, Runner  # noqa: E402

REPO = pathlib.Path(__file__).resolve().parents[1]  # infra/, the flake root
ROOT = REPO.parent  # the git checkout
USER_AGENT = "kinowo-infra-nix-update"


def answer_ok(reply: Response, url: str) -> Response:
    if reply.status >= 400:
        raise HttpFailed(f"HTTP Error {reply.status} on {url}")
    return reply


def answer(http: Http, url: str, timeout: float) -> Response:
    """url's reply; HttpFailed for a status urllib's own urlopen raised on (400 and up)."""
    return answer_ok(http.get(url, timeout, headers={"User-Agent": USER_AGENT}), url)


def sha256_of(http: Http, url: str) -> str:
    """The sha256 of url's bytes, hashed as they stream (a mongod tarball is a few hundred MB, never held whole)."""
    reply = answer_ok(http.sha256(url, 300, headers={"User-Agent": USER_AGENT}), url)
    return reply.body_sha256 or ""


class Shell:
    """Commands run to completion under one runner and environment: (exit code, stdout, stderr)."""

    def __init__(self, runner: Runner, env: Mapping[str, str]) -> None:
        self.runner, self.env = runner, env

    def run(self, argv: Sequence[str], cwd: pathlib.Path) -> Tuple[int, str, str]:
        done = self.runner.capture(Command(argv, self.env, cwd=str(cwd)))
        return done.code, done.stdout, done.stderr


def version_key(v: str) -> Tuple[int, ...]:
    return tuple(int(p) for p in v.split("."))


def is_release(v: str) -> bool:
    return re.fullmatch(r"\d+(\.\d+)*", v) is not None


def choose(current: str, available: Sequence[str]) -> Tuple[List[str], Optional[str]]:
    """([every release in current's major newer than it, newest first], newest of a later major or None)."""
    releases = sorted({v for v in available if is_release(v)}, key=version_key, reverse=True)
    major = version_key(current)[0]
    same = [v for v in releases if version_key(v)[0] == major and version_key(v) > version_key(current)]
    later = [v for v in releases if version_key(v)[0] > major]
    return same, (later[0] if later else None)


def next_major(current: str, available: Sequence[str]) -> List[str]:
    """Every release of the major after current's, newest first: a mongod upgrade takes one major at a time."""
    major = version_key(current)[0] + 1
    return sorted({v for v in available if is_release(v) and version_key(v)[0] == major}, key=version_key, reverse=True)


MONGODB_FILE = "nix/modules/roles/mongodb-options.nix"
# The containers MongoServerVersionParitySpec holds to the same release (paths from the checkout).
# CI's is the `mongo` row of .github/pinned-images.tsv (tag AND digest; CiPinnedImageSpec), which
# start_mongo_replset.py reads, its native /opt/mongodb/<tag> home included.
MONGODB_TAG_FILES = (".github/pinned-images.tsv", "scripts/convergence_local.py")
PINNED_IMAGES = ".github/pinned-images.tsv"

MONGODB_VERSION_LINE = re.compile(r'^(\s*mongodbVersion = ")([^"]+)(";)', re.M)
URL_HASH = re.compile(r'(url = ")([^"]+)(";\s*\n\s*hash = ")(sha256-[A-Za-z0-9+/=]+)(";)')


def mongo_tag(version: str) -> Pattern[str]:
    # The spec's own pattern: bare or registry-qualified `mongo:<tag>`.
    return re.compile(r"(?<![\w.-])((?:[\w.-]+/)*mongo:)" + re.escape(version) + r"(?![\w.])")


def mongodb_shape(text: str) -> Tuple[str, List[Tuple[str, str]]]:
    """(current version, [(url template, hash)]). Refuses any other shape."""
    versions = MONGODB_VERSION_LINE.findall(text)
    if len(versions) != 1:
        raise ValueError(f"expected exactly one `mongodbVersion = \"...\";` line, found {len(versions)}")
    pairs = [(m.group(2), m.group(4)) for m in URL_HASH.finditer(text)]
    if len(pairs) != 4 or any("${mongodbVersion}" not in url for url, _ in pairs):
        raise ValueError("expected four `url = \"...${mongodbVersion}...\"; hash = \"sha256-...\";` pairs")
    return versions[0][1], pairs


def rewrite_mongodb(text: str, version: str, hashes: Dict[str, str]) -> str:
    """The file with its version and each url's hash replaced; hashes is {url template: sri}."""
    mongodb_shape(text)
    text = MONGODB_VERSION_LINE.sub(lambda m: m.group(1) + version + m.group(3), text)
    return URL_HASH.sub(lambda m: m.group(1) + m.group(2) + m.group(3) + hashes[m.group(2)] + m.group(5), text)


def rewrite_tags(text: str, current: str, version: str) -> str:
    """Every `mongo:<current>` made `<version>`. Refuses a file naming no tag."""
    pattern = mongo_tag(current)
    if not pattern.search(text):
        raise ValueError(f"names no mongo:{current}")
    return pattern.sub(lambda m: m.group(1) + version, text)


def mongodb_releases(http: Http) -> Dict[str, Dict[str, Optional[str]]]:
    """{version: {archive url: published sha256}} for every production release."""
    return releases_in(answer(http, "https://downloads.mongodb.org/full.json", 300).json())


def releases_in(listing: Dict[str, List[Dict[str, Any]]]) -> Dict[str, Dict[str, Optional[str]]]:
    """{version: {archive url: published sha256}} of the production releases in MongoDB's `full.json`."""
    out: Dict[str, Dict[str, Optional[str]]] = {}
    for release in listing["versions"]:
        if not release.get("production_release"):
            continue
        out[release["version"]] = {d["archive"]["url"]: d["archive"].get("sha256")
                                   for d in release.get("downloads", []) if "archive" in d}
    return out


def digest_field(tag_document: Dict[str, Any]) -> str:
    """The tag document's digest, "" when the field is absent or null."""
    return tag_document.get("digest") or ""


def _tag_digest(http: Http, version: str) -> Optional[str]:
    """The digest field of Docker Hub's tag document, None for a tag it does not have."""
    url = f"https://hub.docker.com/v2/repositories/library/mongo/tags/{version}"
    reply = http.get(url, 60, headers={"User-Agent": USER_AGENT})
    if reply.status == 404:
        return None
    return digest_field(answer_ok(reply, url).json())


def docker_hub_digest(http: Http, version: str) -> Optional[str]:
    """The digest Docker Hub's `mongo:<version>` points at (its index), None when there is no such tag."""
    digest = _tag_digest(http, version)
    if digest is None:
        return None
    if not re.fullmatch(r"sha256:[0-9a-f]{64}", digest):
        raise ValueError(f"Docker Hub's mongo:{version} names no digest ({digest!r})")
    return digest


def rewrite_pinned_digest(text: str, version: str, digest: str) -> str:
    """The pins table with `mongo:<version>`'s digest made `digest` (after rewrite_tags moved the tag)."""
    pattern = re.compile(r"((?:[\w.-]+/)*mongo:" + re.escape(version) + r")@sha256:[0-9a-f]{64}")
    if not pattern.search(text):
        raise ValueError(f"pins no mongo:{version}@sha256:<digest>")
    return pattern.sub(lambda m: m.group(1) + "@" + digest, text)


def header_comment(text: str, line_pattern: Pattern[str]) -> str:
    """The comment block right above the pinned line: why it is pinned."""
    found = line_pattern.search(text)
    assert found is not None  # the pinned line is there: mongodb_shape found it first
    lines = text[:found.start()].rstrip("\n").splitlines()
    out: List[str] = []
    for line in reversed(lines):
        if not line.strip().startswith("#"):
            break
        out.append(line.strip().lstrip("#").strip())
    return " ".join(reversed(out))


@dataclasses.dataclass
class MongodbMajor:
    """The next major, as its own pull request's change: main's pinned files before and after, and what was checked."""
    current: str
    take: str
    before: Dict[str, str]
    after: Dict[str, str]
    checked: str


@dataclasses.dataclass
class MongodbBump:
    """What bump_mongodb found: the pin, the version to take (None when nothing newer is proposable), the newer major
    it holds back, and the PR's wording."""
    name: str
    path: str
    current: str
    take: Optional[str]
    later: Optional[str]
    header: str
    notes: List[str]
    checked: str = ""
    major: Optional[MongodbMajor] = None
    failures: List[str] = dataclasses.field(default_factory=list)


class Refused(Exception):
    """A pinned package's new bytes did not match upstream's checksum."""


def _newest_on_docker_hub(http: Http, newer: Sequence[str], notes: List[str]) -> Optional[Tuple[str, str]]:
    """(the newest release Docker Hub also has, its digest), None when it has none; a release it lacks is said in `notes`."""
    for v in newer:
        digest = docker_hub_digest(http, v)
        if digest:
            return v, digest
        notes.append(f"mongodb {v}: Docker Hub has no `mongo:{v}` yet, and CI's mongod must run "
                     "the same release (MongoServerVersionParitySpec) -- not proposed")
    return None


def _listed_hash(releases: Dict[str, Dict[str, Optional[str]]], take: str, url: str) -> str:
    """The sha256 MongoDB's listing gives for `url` in release `take`; Refused when it lists none."""
    want = releases[take].get(url)
    if not want:
        raise Refused(f"MongoDB's listing for {take} has no {url} (the file's url template no longer matches upstream)")
    return want


def _check_digest(url: str, digest: str, want: str) -> None:
    """Refused unless the downloaded tarball's digest is the listed one."""
    if digest != want:
        raise Refused(f"downloaded {url} hashes to {digest} but MongoDB's listing says {want}")


def _verified_hash(http: Http, template: str, take: str, releases: Dict[str, Dict[str, Optional[str]]]) -> str:
    """The sri hash of the tarball a url template names for `take`, after checking it against MongoDB's own listing."""
    url = template.replace("${mongodbVersion}", take)
    want = _listed_hash(releases, take, url)
    digest = sha256_of(http, url)
    _check_digest(url, digest, want)
    return "sha256-" + base64.b64encode(bytes.fromhex(digest)).decode()


NIX_PATH = "infra/" + MONGODB_FILE  # the pinned file, from the checkout


def pinned_texts(text: str) -> Dict[str, str]:
    """{path from the checkout: text} of every file a bump moves, as they are now."""
    return {NIX_PATH: text, **{p: (ROOT / p).read_text() for p in MONGODB_TAG_FILES}}


def bumped_texts(before: Dict[str, str], current: str, take: str, digest: str, hashes: Dict[str, str]) -> Dict[str, str]:
    """`before` moved from `current` to `take`: the version and hashes, every `mongo:` tag, and CI's pinned digest."""
    after = {p: rewrite_tags(before[p], current, take) for p in MONGODB_TAG_FILES}
    after[PINNED_IMAGES] = rewrite_pinned_digest(after[PINNED_IMAGES], take, digest)
    after[NIX_PATH] = rewrite_mongodb(before[NIX_PATH], take, hashes)
    return after


def _write(texts: Dict[str, str]) -> None:
    for p, t in texts.items():
        (ROOT / p).write_text(t)


def _listed_releases(http: Http) -> Dict[str, Dict[str, Optional[str]]]:
    """MongoDB's production releases; ValueError for an empty listing (upstream listing nothing is not none being newer)."""
    releases = mongodb_releases(http)
    if not releases:
        raise ValueError("upstream listed no releases at all, which is not the same as none being newer")
    return releases


def _verified_hashes(http: Http, pairs: List[Tuple[str, str]], take: str,
                     releases: Dict[str, Dict[str, Optional[str]]]) -> Dict[str, str]:
    """{url template: sri hash} for each platform's tarball of `take`, each checked against MongoDB's own listing."""
    return {template: _verified_hash(http, template, take, releases) for template, _ in pairs}


def checked_summary(digest: str) -> str:
    """The PR's account of what the bump verified and moved."""
    return ("each tarball matches MongoDB's published sha256; `mongo:` tags in "
            + ", ".join(f"`{p}`" for p in MONGODB_TAG_FILES) + f" moved with it (CI's pin to Docker Hub's {digest}; "
            "mirror-pinned-images.yml copies it to GHCR once this lands, CI pulling it from mirror.gcr.io until then)")


def job_image_note(current: str, take: str) -> str:
    """start_mongo_replset.py looks for a job image's native mongod at /opt/mongodb/<the pin's tag>."""
    return (f"mongodb {take}: a CI job image baking its native mongod at `/opt/mongodb/{current}` "
            "(bitcashier/infra `nix/files/movies-job-image/Dockerfile`) must bake "
            f"`/opt/mongodb/{take}` too; until then CI starts the `mongo:{take}` container (slower, same release)")


def _taken(http: Http, found: MongodbBump, text: str, pairs: List[Tuple[str, str]],
           releases: Dict[str, Dict[str, Optional[str]]], proposal: Tuple[str, str]) -> MongodbBump:
    """`found` with the proposed release written into the pinned files, its tarballs verified first."""
    take, digest = proposal
    found.take = take
    _write(bumped_texts(pinned_texts(text), found.current, take, digest, _verified_hashes(http, pairs, take, releases)))
    found.checked = checked_summary(digest)
    found.notes.append(job_image_note(found.current, take))
    return found


def _next_major(http: Http, current: str, text: str, pairs: List[Tuple[str, str]],
                releases: Dict[str, Dict[str, Optional[str]]], notes: List[str]) -> Optional[MongodbMajor]:
    """The next major's newest release Docker Hub also has, from main's files and its tarballs verified; None when
    there is none yet."""
    proposal = _newest_on_docker_hub(http, next_major(current, list(releases)), notes)
    if proposal is None:
        return None
    take, digest = proposal
    before = pinned_texts(text)
    after = bumped_texts(before, current, take, digest, _verified_hashes(http, pairs, take, releases))
    return MongodbMajor(current, take, before, after, checked_summary(digest))


def _with_next_major(http: Http, found: MongodbBump, text: str, pairs: List[Tuple[str, str]],
                     releases: Dict[str, Dict[str, Optional[str]]]) -> None:
    """`found` given its next major, or the failure to make it: the run then fails, and the minor still goes."""
    try:
        found.major = _next_major(http, found.current, text, pairs, releases, found.notes)
    except Exception as e:  # network, format or a checksum refused: "could not propose", never "no major"
        found.failures.append(f"**mongodb** next major: could not propose -- {e}")


def bump_mongodb(http: Http) -> MongodbBump:
    """Bump mongod in place when its major has a newer release Docker Hub also has, and make the next major's change
    (first: from main's files, before the bump writes them). A failed major is a failure, never the minor's."""
    text = (REPO / MONGODB_FILE).read_text()
    current, pairs = mongodb_shape(text)
    releases = _listed_releases(http)
    newer, later = choose(current, list(releases))
    found = MongodbBump("mongodb", NIX_PATH, current, None, later, header_comment(text, MONGODB_VERSION_LINE), [])
    _with_next_major(http, found, text, pairs, releases)
    proposal = _newest_on_docker_hub(http, newer, found.notes)
    return found if proposal is None else _taken(http, found, text, pairs, releases, proposal)
