"""`nix-update --self-test` (infra/bin/nix-update-test.sh runs it): offline checks of the version choice, the file
rewrites and every pin's shape, against the real files of this tree."""

from __future__ import annotations

import json
import pathlib
from typing import Dict, List, Optional, Tuple
from unittest import mock

import hashlib

import nix_update_mongodb
from tool_process import Captured, RecordingRunner
from seams.tool_files import Files
from seams.tool_http import Http, Request, Response
from nix_update_body import (ANSI, DIFF_LINE, PinnedUpgrades, Upgrade, changed, mongodb_major_body, moved_note, pinned_failure,
                             pinned_found, pull_request_body, unbuilt_note, upgrade_status, write_major_proposals)
from nix_update_inputs import updated_inputs
from nix_update_mongodb import (MONGODB_FILE, MONGODB_TAG_FILES, MONGODB_VERSION_LINE, PINNED_IMAGES, REPO, ROOT,
                                MongodbBump, MongodbMajor, Refused, Shell, bump_mongodb, choose, header_comment, mongodb_shape,
                                next_major, rewrite_mongodb, rewrite_pinned_digest, rewrite_tags, sha256_of)

def expect(failures: List[str], what: str, got: object, want: object) -> None:
    if got != want:
        failures.append(f"{what}: got {got!r}, want {want!r}")


def check_choice(failures: List[str]) -> None:
    expect(failures, "same major only", choose("8.3.11", ["8.2.9", "8.3.11", "8.3.13", "8.3.12", "8.4.0", "9.0.4", "9.0.2"]),
           (["8.4.0", "8.3.13", "8.3.12"], "9.0.4"))
    expect(failures, "nothing newer", choose("8.3.11", ["8.3.11", "8.2.9"]), ([], None))
    expect(failures, "prereleases ignored", choose("8.3.11", ["8.3.12-rc0", "8.3.12"]), (["8.3.12"], None))
    expect(failures, "major only newer", choose("8.3.13", ["8.3.13", "9.0.0"]), ([], "9.0.0"))
    expect(failures, "the next major only, newest first: featureCompatibilityVersion moves one major at a time",
           next_major("8.3.13", ["8.3.14", "9.0.2", "9.0.4", "9.0.5-rc0", "10.0.1"]), ["9.0.4", "9.0.2"])
    expect(failures, "digest field", [nix_update_mongodb.digest_field({"digest": "sha256:ab"}),
                                      nix_update_mongodb.digest_field({"digest": None}), nix_update_mongodb.digest_field({})],
           ["sha256:ab", "", ""])


def check_mongodb_rewrites(failures: List[str]) -> None:
    sample = ('  # Pinned ahead of nixpkgs.\n  mongodbVersion = "8.3.11";\n  x = {\n'
              + "".join(f'    "{p}" = pkgs.fetchurl {{\n      url = "https://h/{p}-${{mongodbVersion}}.tgz";\n'
                        f'      hash = "sha256-{p}=";\n    }};\n' for p in ("a", "b", "c", "d")) + "  };\n")
    expect(failures, "shape", mongodb_shape(sample)[0], "8.3.11")
    new = rewrite_mongodb(sample, "8.3.13", {f"https://h/{p}-${{mongodbVersion}}.tgz": f"sha256-N{p}=" for p in "abcd"})
    expect(failures, "rewrite", new, sample.replace('"8.3.11"', '"8.3.13"').replace("sha256-a=", "sha256-Na=")
           .replace("sha256-b=", "sha256-Nb=").replace("sha256-c=", "sha256-Nc=").replace("sha256-d=", "sha256-Nd="))
    for broken, why in ((sample.replace("  mongodbVersion", "  # mongodbVersion"), "no version line"),
                        (sample.replace("${mongodbVersion}.tgz\";\n      hash = \"sha256-d=", "8.3.11.tgz\";\n      hash = \"sha256-d="),
                         "a url not built from the version")):
        try:
            mongodb_shape(broken)
            failures.append(f"mongodb_shape accepted a file with {why}")
        except ValueError:
            pass
    expect(failures, "header", header_comment("x\n  # Why one,\n  # why two.\n  mongodbVersion = \"1\";\n", MONGODB_VERSION_LINE),
           "Why one, why two.")


def check_pins_and_diffs(failures: List[str]) -> None:
    expect(failures, "tags", rewrite_tags("image=mirror.gcr.io/library/mongo:8.3.11\nrun mongo:8.3.11 --x\nmongo:8.3.111\n",
                                          "8.3.11", "8.3.13"),
           "image=mirror.gcr.io/library/mongo:8.3.13\nrun mongo:8.3.13 --x\nmongo:8.3.111\n")
    pin = "mongo\tdocker.io/library/mongo:8.3.13@sha256:" + "a" * 64 + "\tghcr.io/o/mongo\n"
    expect(failures, "pinned digest", rewrite_pinned_digest(pin, "8.3.13", "sha256:" + "b" * 64), pin.replace("a" * 64, "b" * 64))
    expect(failures, "diff line", changed("openssl: 3.5.1 → 3.5.2, +4.1 KiB"), "3.5.1 → 3.5.2")
    expect(failures, "coloured size dropped", changed(ANSI.sub("", "libgcrypt: 1.12.2 → 1.12.4, \x1b[31;1m+9.6 KiB\x1b[0m")),
           "1.12.2 → 1.12.4")
    expect(failures, "size-only line ignored", DIFF_LINE.match("openssl: +4.1 KiB"), None)


def check_body(failures: List[str]) -> None:
    """A taken bump reaches the pull request's body, with the reason the package is pinned."""
    bump = MongodbBump("mongodb", "infra/mongodb.nix", "8.3.11", "8.3.13", None, "Pinned ahead.", [], "checked")
    upgrade = Upgrade(PinnedUpgrades(bumped=[bump]), {}, {}, [], [], [], ["mongo-1"], {}, {}, "")
    body = pull_request_body(upgrade)
    expect(failures, "body names the pinned package", "Why <code>mongodb</code> is pinned" in body and "> Pinned ahead." in body, True)


def check_run_readings(failures: List[str]) -> None:
    """What the pins' look and the host builds say, as values the run only dispatches on."""
    bump = MongodbBump("mongodb", "infra/mongodb.nix", "8.3.11", "8.3.13", "9.0.4", "Pinned ahead.", ["note"], "checked")
    found = pinned_found(bump)
    expect(failures, "found: bumped, held and noted", (found.bumped, found.held, found.notes, found.failed),
           ([bump], [bump], ["note"], False))
    quiet = pinned_found(MongodbBump("mongodb", "infra/mongodb.nix", "8.3.11", None, None, "", [], "checked"))
    expect(failures, "found: nothing to take", (quiet.bumped, quiet.held, quiet.failed), ([], [], False))
    refused = pinned_failure(Refused("too far"))
    expect(failures, "refusal is named", (refused.failures, refused.failed), (["**mongodb**: REFUSED -- too far"], True))
    expect(failures, "anything else could not be checked", pinned_failure(OSError("down")).failures,
           ["**mongodb**: could not check upstream -- down"])
    expect(failures, "status of a failed look", (upgrade_status(refused, []), upgrade_status(found, ["x"]), upgrade_status(found, [])),
           (1, 1, 0))
    expect(failures, "moved note", (moved_note([]), moved_note(["a", "b"])), ([], ["flake inputs moved: a, b"]))
    expect(failures, "unbuilt note", (unbuilt_note({}), unbuilt_note({"b": "x", "a": "y"})),
           ([], ["2 host(s) do not build: a, b"]))


RELEASES: Dict[str, Dict[str, Optional[str]]] = {
    v: {f"https://h/{p}-{v}.tgz": f"{ord(p):064x}" for p in "abcd"} for v in ("8.3.13", "8.3.14", "9.0.4", "10.0.1")}
DOCKER_DIGEST = "sha256:" + "d" * 64
NO_DOCKER_TAGS = ("8.3.14",)


def _lay_out(root: pathlib.Path, files: Dict[str, str]) -> None:
    for name, text in files.items():
        (root / name).parent.mkdir(parents=True, exist_ok=True)
        (root / name).write_text(text)


def _download_entries(urls: Dict[str, Optional[str]]) -> List[Dict[str, Dict[str, Optional[str]]]]:
    return [{"archive": {"url": u, "sha256": h}} for u, h in urls.items()]


def _full_listing() -> Response:
    versions = [{"version": v, "production_release": True, "downloads": _download_entries(urls)}
                for v, urls in RELEASES.items()]
    return Response(200, json.dumps({"versions": versions}).encode())


def _tag_document(tag: str) -> Response:
    return Response(200, json.dumps({"digest": DOCKER_DIGEST}).encode()) if tag not in NO_DOCKER_TAGS else Response(404)


def _upstream(request: Request) -> Response:
    """MongoDB's full.json (RELEASES) and Docker Hub's tag documents (a tag of NO_DOCKER_TAGS has none)."""
    return _full_listing() if request.url.endswith("/full.json") else _tag_document(request.url.rsplit("/", 1)[1])


def _published_hash(_http: Http, url: str) -> str:
    return next(urls[url] for urls in RELEASES.values() if url in urls) or ""


def _bump_in(disk: Files, files: Dict[str, str]) -> Tuple[MongodbBump, str]:
    """bump_mongodb over a scratch checkout of `files`, MongoDB and Docker Hub answering from RELEASES and
    DOCKER_DIGEST: (what it found, the pins table afterwards)."""
    with disk.scratch() as tmp:
        root = pathlib.Path(tmp)
        _lay_out(root, files)
        with mock.patch.object(nix_update_mongodb, "REPO", root / "infra"), mock.patch.object(nix_update_mongodb, "ROOT", root), \
                mock.patch.object(nix_update_mongodb, "sha256_of", _published_hash):
            return bump_mongodb(Http.in_memory(_upstream)), (root / PINNED_IMAGES).read_text()


def _sample() -> str:
    return ('  mongodbVersion = "8.3.11";\n'
            + "".join(f'  x{p} = {{\n    url = "https://h/{p}-${{mongodbVersion}}.tgz";\n    hash = "sha256-{p}=";\n  }};\n'
                      for p in "abcd"))


def _says(bump: MongodbBump, text: str) -> bool:
    return any(text in note for note in bump.notes)


def check_bump(failures: List[str], disk: Files) -> None:
    """A taken bump writes Docker Hub's digest, not a tarball's hash, into the pins table CI pulls `mongo:<tag>` by."""
    sample = _sample()
    bump, pins = _bump_in(disk, {"infra/" + nix_update_mongodb.MONGODB_FILE: sample,
                           PINNED_IMAGES: "mongo\tdocker.io/library/mongo:8.3.11@sha256:" + "a" * 64 + "\tghcr.io/o/mongo\n",
                           "scripts/convergence_local.py": "MONGO = 'mongo:8.3.11'\n"})
    expect(failures, "bump takes the newest release Docker Hub also has", bump.take, "8.3.13")
    expect(failures, "a release Docker Hub lacks is said", _says(bump, "no `mongo:8.3.14` yet"), True)
    expect(failures, "pins table digest", pins, f"mongo\tdocker.io/library/mongo:8.3.13@{DOCKER_DIGEST}\tghcr.io/o/mongo\n")
    major = bump.major
    expect(failures, "the next major is proposed, not the newest", major and (major.current, major.take), ("8.3.11", "9.0.4"))
    if major:
        expect(failures, "the major is made from main's files, before the minor bump wrote them",
               major.before[PINNED_IMAGES], "mongo\tdocker.io/library/mongo:8.3.11@sha256:" + "a" * 64 + "\tghcr.io/o/mongo\n")
        expect(failures, "the major moves every file the parity spec holds",
               (major.after[PINNED_IMAGES], major.after["scripts/convergence_local.py"],
                '"9.0.4"' in major.after["infra/" + nix_update_mongodb.MONGODB_FILE]),
               (f"mongo\tdocker.io/library/mongo:9.0.4@{DOCKER_DIGEST}\tghcr.io/o/mongo\n", "MONGO = 'mongo:9.0.4'\n", True))


def check_bump_wording(failures: List[str]) -> None:
    """The PR's account names the digest the CI pin moved to, and the job image's native mongod the bump leaves behind."""
    expect(failures, "the summary names the digest", f"Docker Hub's {DOCKER_DIGEST}" in nix_update_mongodb.checked_summary(DOCKER_DIGEST), True)
    expect(failures, "the job image note names both mongod paths",
           [f"`/opt/mongodb/{v}`" in nix_update_mongodb.job_image_note("8.3.11", "8.3.13") for v in ("8.3.11", "8.3.13")], [True, True])


def _major() -> MongodbMajor:
    return MongodbMajor("8.3.11", "9.0.4", {"a.txt": "mongo:8.3.11\n"}, {"a.txt": "mongo:9.0.4\n"}, "checked against MongoDB")


def check_major_body(failures: List[str]) -> None:
    """A major's own PR says where it deploys, links the release notes, and gives the upgrade path and the files."""
    body = mongodb_major_body(_major())
    for want in ("never merged by machine", "**Merging this deploys it.**", "`nix-update/all`",
                 "https://www.mongodb.com/docs/manual/release-notes/9.0/", "featureCompatibilityVersion",
                 'setFeatureCompatibilityVersion: "9.0"', "`8.3`", "MongoServerVersionParitySpec",
                 "`.github/pinned-images.tsv`", "`scripts/ci/start-mongo-replset.sh`", "/opt/mongodb/9.0.4"):
        expect(failures, f"the major's body says {want}", want in body, True)


def check_major_proposals(failures: List[str], disk: Files) -> None:
    """mongod's major and this repository's image majors each become out/major/<name>/ for propose-pr --branch-prefix."""
    bump = MongodbBump("mongodb", "infra/mongodb.nix", "8.3.11", None, "9.0.4", "", [], "", major=_major())
    image = {"name": "moby/buildkit", "gitops": False, "current": "v0.33.1", "own_files": ["x.yml"], "note": "",
             "major": {"tag": "v1.0.0", "releases": "", "before": {"x.yml": "b:v0.33.1\n"}, "after": {"x.yml": "b:v1.0.0\n"}}}
    with disk.scratch() as tmp:
        out = pathlib.Path(tmp)
        lines = write_major_proposals(out, PinnedUpgrades(held=[bump]), [image])
        expect(failures, "one proposal a major", sorted(p.name for p in (out / "major").iterdir()), ["moby-buildkit", "mongodb"])
        expect(failures, "mongod's patch", (out / "major" / "mongodb" / "changes.patch").read_text(),
               "--- a/a.txt\n+++ b/a.txt\n@@ -1 +1 @@\n-mongo:8.3.11\n+mongo:9.0.4\n")
        expect(failures, "mongod's title", (out / "major" / "mongodb" / "title").read_text(), "Major: mongodb 8.3.11 -> 9.0.4\n")
        expect(failures, "the summary says each", len(lines), 2)


def check_releases(failures: List[str]) -> None:
    """Only production releases are listed, each archive with the sha256 MongoDB published (None when it gave none)."""
    listing = {"versions": [
        {"version": "8.3.13", "production_release": True,
         "downloads": [{"archive": {"url": "https://h/a.tgz", "sha256": "ab"}}, {"archive": {"url": "https://h/b.tgz"}},
                       {"msi": {}}]},
        {"version": "8.4.0-rc1", "downloads": [{"archive": {"url": "https://h/c.tgz"}}]}]}
    expect(failures, "production releases only", nix_update_mongodb.releases_in(listing),
           {"8.3.13": {"https://h/a.tgz": "ab", "https://h/b.tgz": None}})


def check_updated_inputs(failures: List[str]) -> None:
    """The weekly run moves nixpkgs and leaves fleetkit, the code both fleets share, to a person."""
    inputs = updated_inputs(json.loads((REPO / "flake.lock").read_text()))
    expect(failures, "fleetkit left alone, nixpkgs moved", ("fleetkit" in inputs, "nixpkgs" in inputs), (False, True))


def check_real_files(failures: List[str]) -> None:
    """The real files keep the shape the weekly run rewrites, so a file reshaped by hand fails here (on every push, via
    scripts/run-script-tests) rather than on next Monday's run."""
    try:
        current, _ = mongodb_shape((REPO / MONGODB_FILE).read_text())
        header_comment((REPO / MONGODB_FILE).read_text(), MONGODB_VERSION_LINE)
        for p in MONGODB_TAG_FILES:
            try:
                moved = rewrite_tags((ROOT / p).read_text(), current, "0.0.0")
                if p == PINNED_IMAGES:
                    rewrite_pinned_digest(moved, "0.0.0", "sha256:" + "0" * 64)
            except ValueError as e:
                failures.append(f"{p}: {e}")
    except ValueError as e:
        failures.append(f"infra/{MONGODB_FILE}: {e}")


def check_effects_come_in(failures: List[str]) -> None:
    """The tarball's hash is of the bytes the injected Http answers; a command runs through the injected runner, in its
    directory and under its environment, its code and both streams handed back."""
    http = Http.in_memory(lambda request: Response(200, b"tarball") if request.url == "https://h/t.tgz" else Response(404))
    expect(failures, "sha256_of hashes the answered bytes", sha256_of(http, "https://h/t.tgz"), hashlib.sha256(b"tarball").hexdigest())
    runner = RecordingRunner()
    runner.captured = lambda command: Captured(3, "out", "err")  # type: ignore[method-assign]
    expect(failures, "Shell.run answers code, stdout, stderr", Shell(runner, {"PATH": "/x"}).run(["nix", "eval"], pathlib.Path("/w")),
           (3, "out", "err"))
    command = runner.commands[0]
    expect(failures, "Shell.run's command", (list(command.argv), dict(command.env), command.cwd), (["nix", "eval"], {"PATH": "/x"}, "/w"))


def failures_of(disk: Files) -> List[str]:
    failures: List[str] = []
    for check in (check_choice, check_mongodb_rewrites, check_pins_and_diffs, check_body, check_run_readings, check_bump_wording, check_releases,
                  check_updated_inputs, check_real_files, check_effects_come_in, check_major_body):
        check(failures)
    check_bump(failures, disk)
    check_major_proposals(failures, disk)
    return failures


def report(failures: List[str]) -> int:
    for f in failures:
        print(f"FAIL {f}")
    print(f"{'FAILED' if failures else 'ok'}: self-test, {len(failures)} failure(s)")
    return 1 if failures else 0


def self_test(disk: Files) -> int:
    return report(failures_of(disk))
