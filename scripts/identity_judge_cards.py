#!/usr/bin/env python3
"""An evidence card for every UNJUDGED take of the unmatched-cluster capture — the listing's title, venues, year, runtime,
directors, catalogue ids and synopsis from the recording beside the taken record's title, original title, year,
runtime and directors — with a verdict SUGGESTED only where the evidence decides it (a year and a director shared →
right; a record running >30% longer than the venue's slot, a short billed as a feature, the year and the directors
both disagreeing → wrong; scripts.JudgeEvidence.suggest). Everything else stays open. Writes drafts for a human or an agent to confirm; it NEVER edits identity-judgements.tsv.

  scripts/identity-judge-cards [--fixtures SRC] [--country cc[,cc]]... [--out DIR] [--all] [--live|--offline]
                               (--countries a,b alike)

  --fixtures SRC  the capture (default: this checkout's): a directory, an "Identity capture" run id, or a git ref
                  (origin/chore/identity-capture — the weekly capture's branch, read without checking it out). Its
                  judgements come with it (a run's: this checkout's).
  --out DIR       default target/identity-judge: cards.md (one card per title × film, decisive ones first),
                  labels-draft.tsv (the decisive suggestions as identity-judgements.tsv rows, noted "— CONFIRM"), open.tsv
  --all           card the judged takes too, and write suggestions.tsv beside each label's verdict: how far the
                  suggestions can be trusted
  --live          read TMDB_API_KEY from the Touch ID vault when it is not set, for the records the capture never
                  read (default: TMDB_API_KEY if set, else those records stay unknown); --offline: never ask TMDB

The capture, the judgements and the classpath come from scripts/identity-tools (identity_capture, identity_judgements,
identity_classpath, IDENTITY_JAVA) through scripts/lib/identity_tooling/ci/identity_ref_trees.py until that library moves. Tested by
scripts/identity_judge_cards_test.py."""
from __future__ import annotations

import os
import sys
from dataclasses import dataclass, field
from typing import Callable, List, Mapping, NoReturn, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
from identity_tooling.ci import identity_ref_trees  # noqa: E402
from cli import tool_cli  # noqa: E402
from cli import tool_countries  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402

TOOL = "identity-judge-cards"
HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)


def usage() -> str:
    return (__doc__ or "").split("\n\nThe capture, the judgements")[0] + "\n"


@dataclass
class Options:
    files: Files
    fixtures: str = ""
    countries: List[str] = field(default_factory=lambda: [])
    passed: List[str] = field(default_factory=lambda: [])
    offline: bool = False

    def word(self, argv: List[str], i: int) -> int:
        flag = argv[i]
        if flag.split("=", 1)[0] in ("--country", "--countries"):
            self.countries, i = tool_countries.flag_at(argv, i, self.countries)
        elif flag in ("--fixtures", "--out"):
            value = tool_cli.value_at(argv, i)
            if flag == "--fixtures":
                self.fixtures = value
            else:
                self.files.make_directories(value)
                self.passed += [flag, os.path.realpath(value)]
            i += 1
        elif flag in ("--all", "--offline"):
            self.offline = self.offline or flag == "--offline"
            self.passed.append(flag)
        elif flag != "--live":
            raise tool_cli.Refused(f"unknown argument {flag}", with_usage=True)
        return i


def wants_vault_key(argv: Sequence[str], env: Mapping[str, str]) -> bool:
    """A --live read with no TMDB_API_KEY in the environment: the key is then the vault's to give."""
    return "--live" in argv and not env.get("TMDB_API_KEY")


def with_vault_key(argv: List[str], env: Mapping[str, str], replace: Callable[[Sequence[str]], NoReturn]) -> Optional[int]:
    """--live with no TMDB_API_KEY: this tool again under `secrets run` (vault-env.sh's ensure_vault_env); 1 when there
    is no secrets CLI to read it with. None: go on."""
    if not wants_vault_key(argv, env):
        return None
    if machine.on_path("secrets", env.get("PATH")) is None:
        print("[vault] TMDB_API_KEY not set, and no `secrets` CLI on PATH to read it from the vault", file=sys.stderr)
        return 1
    replace(["secrets", "run", "movies", "TMDB_API_KEY", "--", os.path.join(HERE, TOOL), *argv])


def lacks_key(o: Options, env: Mapping[str, str]) -> bool:
    """A live read with no TMDB key at hand: what the capture never read stays unknown."""
    return not o.offline and not env.get("TMDB_API_KEY")


def countries_of(o: Options) -> List[str]:
    """The countries asked, every country when none."""
    return o.countries or list(tool_countries.CODES)


def country_args(o: Options) -> List[str]:
    return ["--country", ",".join(o.countries)] if o.countries else []


def cards(o: Options, env: Mapping[str, str]) -> int:
    refs = identity_ref_trees.RefTrees(env, tool_process.SubprocessRunner(), TOOL)
    if lacks_key(o, env):
        refs.log("no TMDB_API_KEY: a record the capture never read stays unknown (--live reads the key from the vault)")
    captured = refs.call("identity_capture", [o.fixtures, *countries_of(o)])
    if captured.code != 0:
        return captured.code
    return judged(refs, o, captured.stdout.rstrip("\n"))


def judged(refs: identity_ref_trees.RefTrees, o: Options, capture: str) -> int:
    """The cards over the capture, against the judgements its ref carries (none: an empty labels path)."""
    judgements = refs.function("identity_judgements", [capture]) or ""
    return refs.run_java(REPO, ["scripts.IdentityJudgeCards", "--fixtures", capture, "--labels", judgements, *country_args(o),
                                *o.passed])


def main(argv: List[str], env: Mapping[str, str], files: Files, replace: Callable[[Sequence[str]], NoReturn]) -> int:
    if argv[:1] in (["-h"], ["--help"]):
        sys.stdout.write(usage())
        return 0
    vault = with_vault_key(argv, env, replace)
    if vault is not None:
        return vault
    code, o = tool_cli.parse_call(TOOL, usage(), lambda: tool_cli.read_options(Options(files), argv, usage(), Options.word))
    return cards(o, env) if o is not None else code or 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), Files.here(), machine.replace))
