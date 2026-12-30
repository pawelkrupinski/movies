"""The OCI distribution API, anonymously: a repository's tags, a tag's digest, an image's env (infra/bin/image_pins.py's
registry adapter, its effects through the injected Http; tests: infra/bin/image_pins_test.py's fake registry).
Python 3.9 (scripts/run-script-tests' floor)."""

import pathlib
import re
import sys
import urllib.parse
from typing import Any, Dict, List, Optional

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "scripts" / "lib"))
from seams.tool_http import Http, Response  # noqa: E402

USER_AGENT = "kinowo-infra-image-pins"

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
