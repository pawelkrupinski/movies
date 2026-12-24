"""A RECORDING DOWNLOADED ONCE INTO THE SHARED CACHE (scripts/lib; scripts/identity-tools's identity_recording,
identity_recording_cached, identity_newest_recording and identity_recording_run): a "Record scrape fixtures" run's
corpus/ and enrichment-<cc>/ (with `corpus`: the scrape corpus alone), fetched by scripts/identity-fetch-recording.sh,
one download of a run's country at a time across agents. With IDENTITY_FILLS (the fill assets a hermetic leg laid over
its tree, as its log names them), the pair with those fills laid over it, cached apart from the bare pair: the two
answer differently.

  Recordings(ctx, locks).recording(run, cc, what="") -> the fixtures directory holding that run's corpus/ and enrichment-<cc>/
  .cached(run, cc)             that directory when the cache already holds it, else fails: never downloads
  .newest(cc="")               the id of the newest successful run (with a country: the newest holding its corpus, each
                               newer one skipped said on stderr); fails when none of the newest 20 holds it -- or when a
                               run's artifacts could not be read: an unreadable run is never skipped for an older one
  .run_named(spec, cc)         the run id a --recording names; `prod-latest`: the freshest COMPLETE nightly recording of
                               that country, as `prod-latest-<cc>.txt` on the convergence-fixtures release names it

Each `recording` or `cached` answer touches <cache>/recordings/<key>/.last-used: what scripts/identity-recordings prune
judges a recording's last use by (APFS keeps no read time it could read instead)."""
from __future__ import annotations

import os
import re
from functools import partial
from typing import Iterable, List, Tuple

from processes import machine
from processes import tool_python
from identity_tooling.base.identity_context import Context, Failed
from identity_tooling.base.identity_lock import Locks

NEWEST_WITH_COUNTRY = 20
LAST_USED = ".last-used"
LISTED = 100


def fetch_request(repo: str, fills: str, run: str, cc: str, what: str, directory: str) -> Tuple[str, List[str]]:
    """(the line said, the fetch command) of downloading a recording: `what` alone is the corpus only, `fills` its
    fill answers too."""
    alone = f", its {what} alone" if what else ""
    say = f"downloading recording {run} ({cc}{alone}{', with its fills' if fills else ''}) into {directory}"
    return say, [os.path.join(repo, "scripts", "identity-fetch-recording.sh"),
                 *(["--corpus-only"] if what else []), *(["--fills", fills] if fills else []), run, directory, cc]


def fills_text(fills: str) -> str:
    """The fills named, comma or space separated, one a line, sorted."""
    words = sorted(re.sub(" +", "\n", fills.replace(",", " ")).split("\n"))
    return "\n".join(words) + "\n"


def fills_label(code: int, cksum_out: str) -> str:
    """The cache-key part for the fills: their checksum (empty when cksum gave none)."""
    words = cksum_out.split()
    return f"-fills-{words[0] if code == 0 and words else ''}"


def missing_message(ids: List[str], cc: str) -> str:
    """Why no recording was found: none succeeded, or none of the newest holds the country's corpus."""
    if not ids:
        return 'no successful "Record scrape fixtures" run'
    return f"none of the newest {NEWEST_WITH_COUNTRY} successful recordings holds a {cc} corpus: name one with --recording"


def held_line(holds: bool, run: str, cc: str) -> str:
    if holds:
        return f"recording {run}: the newest holding a {cc} corpus"
    return f"recording {run} skipped: it holds no {cc} corpus (no live scrape-fixtures-{cc} artifact)"


def first_holding(ids: List[str], holdings: Iterable[bool]) -> str:
    """The first run whose holding is true, "" when none; `holdings` is consumed lazily, so none is read past it."""
    return next((run for run, holds in zip(ids, holdings) if holds), "")


class Recordings:
    def __init__(self, ctx: Context, locks: Locks) -> None:
        self.ctx, self.locks = ctx, locks

    def key(self, run: str) -> str:
        """The run's cache key: the run, and with IDENTITY_FILLS a digest of the fills it names."""
        fills = self.ctx.fills
        return run + (self.fills_suffix(fills) if fills else "")

    def fills_suffix(self, fills: str) -> str:
        code, out = machine.output(["cksum"], text_in=fills_text(fills))
        return fills_label(code, out)

    def directory(self, run: str) -> str:
        return os.path.join(self.ctx.cache, "recordings", self.key(run))

    def fixtures(self, run: str) -> str:
        return os.path.join(self.directory(run), "pair", "test", "resources", "fixtures")

    def used(self, run: str) -> None:
        """The recording's .last-used touched: it was read now."""
        self.ctx.files.write_text(os.path.join(self.directory(run), LAST_USED), "")

    def recorded(self, fixtures: str, cc: str, what: str = "") -> bool:
        """Whether the recording is laid out: the corpus is laid out last."""
        files = self.ctx.files
        return files.is_file(os.path.join(fixtures, "corpus", f"cinema-scrapes-{cc}.json.gz")) and (
            what == "corpus" or files.is_dir(os.path.join(fixtures, f"enrichment-{cc}")))

    def recording(self, run: str, cc: str, what: str = "") -> str:
        fixtures = self.fixtures(run)
        if not self.recorded(fixtures, cc, what):
            with self.locks.held(f"recording-{self.key(run)}-{cc}"):
                self.download(run, cc, what)
        self.used(run)
        return fixtures

    def cached(self, run: str, cc: str) -> str:
        fixtures = self.fixtures(run)
        if not self.recorded(fixtures, cc):
            self.ctx.log(f"recording {run} holds no {cc} corpus and tree in {fixtures} "
                         "(fetch it: scripts/identity-fetch-recording.sh)")
            raise Failed(1)
        self.used(run)
        return fixtures

    def download(self, run: str, cc: str, what: str) -> None:
        directory = self.directory(run)
        if self.recorded(self.fixtures(run), cc, what):
            return
        say, argv = fetch_request(self.ctx.repo, self.ctx.fills, run, cc, what, directory)
        self.ctx.log(say)
        if machine.status(argv, out=2) != 0:
            self.ctx.log(f"could not download recording {run} ({cc})")
            raise Failed(1)

    def run_named(self, spec: str, cc: str) -> str:
        return self.prod_latest(cc) if spec == "prod-latest" else spec

    def prod_latest(self, cc: str) -> str:
        script = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "vcs", "gh_download.py")
        status, out = machine.captured(tool_python.isolated(script, "prod-latest", cc), env=self.ctx.env)
        if status != 0:
            raise Failed(1)
        run = out.strip()
        self.ctx.log(f"prod-latest {cc} recording: run {run}")
        return run

    def newest(self, cc: str = "") -> str:
        ids = self.listed(NEWEST_WITH_COUNTRY if cc else 1)
        run = self.pick(ids, cc)
        self.require_found(run, ids, cc)
        return run

    def pick(self, ids: List[str], cc: str) -> str:
        """The newest run (holding a `cc` corpus when one is asked for); "" when there is none."""
        return first_holding(ids, map(partial(self.holding, cc), ids)) if cc else next(iter(ids), "")

    def holding(self, cc: str, run: str) -> bool:
        """Whether the run holds a `cc` corpus, saying so either way."""
        holds = self.holds(run, cc)
        self.ctx.log(held_line(holds, run, cc))
        return holds

    def require_found(self, run: str, ids: List[str], cc: str) -> None:
        if not run:
            self.ctx.log(missing_message(ids, cc))
            raise Failed(1)

    def listed(self, count: int) -> List[str]:
        """The newest runs by CREATION time, not listing order: GitHub's status-filtered listing is not in creation
        order (`--limit 1` named 2026-09-25's run on 2026-10-07, the newest being 2026-10-06's -- 2026-10-17)."""
        status, out = self.ctx.gh(self.ctx.gh_read, "run", "list", "-R", self.ctx.repository, "--workflow",
                                  "Record scrape fixtures", "--status", "success", "-L", str(LISTED), "--json",
                                  "databaseId,createdAt", "-q", '.[] | "\\(.databaseId)\\t\\(.createdAt)"')
        if status != 0:
            self.ctx.log('could not list the "Record scrape fixtures" runs (gh failed or timed out): name one with --recording')
            raise Failed(1)
        rows = [line.split("\t") for line in out.splitlines() if line]
        rows.sort(key=lambda row: row[1] if len(row) > 1 else "", reverse=True)
        return [row[0] for row in rows[:count]]

    def holds(self, run: str, cc: str) -> bool:
        """Whether the run holds the country's corpus: already cached, or a live scrape-fixtures-<cc> artifact."""
        if self.recorded(self.fixtures(run), cc, "corpus"):
            return True
        status, out = self.ctx.gh(self.ctx.gh_read, "api", f"repos/{self.ctx.repository}/actions/runs/{run}/artifacts?per_page=100",
                                  "--paginate", "-q",
                                  f'.artifacts[] | select(.name == "scrape-fixtures-{cc}" and (.expired | not)) | .name')
        if status != 0:
            self.ctx.log(f"could not read recording {run}'s artifacts (gh failed or timed out): name one with --recording")
            raise Failed(1)
        return bool(out.strip())
