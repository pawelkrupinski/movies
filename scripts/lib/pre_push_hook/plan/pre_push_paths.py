"""THE PRE-PUSH HOOK'S PATH CLASSES (scripts/hooks/pre-push; its header says what each check guards): which changed path
belongs to which area -- the identity paths, what moves takes, what the identity specs read by class alone, what a
drift fix touches, a production path, what the lint specs read -- and the ratchets' path filters (`--coupling-plan`,
`--quality-plan`, `--js-quality-plan`, `--py-quality-plan`). Pure: a pattern is a bash `case` pattern (`*` crosses
`/`), matched by fnmatchcase; what a file's first line says comes in as a function."""
from __future__ import annotations

import re
from fnmatch import fnmatchcase
from typing import Callable, Iterable, List, Sequence, Tuple

FirstLine = Callable[[str], str]  # a path's first line, "" when it cannot be read


def matches(path: str, patterns: Sequence[str]) -> bool:
    """Whether `path` matches one of the bash `case` patterns."""
    return any(fnmatchcase(path, pattern) for pattern in patterns)


# The worker's identity adapters: the concept packages that adapt the identity model to the stores and the worker.
IDENTITY_ADAPTERS = tuple(f"worker/src/main/scala/services/{name}/*" for name in (
    "tmdb", "agreementasks", "identitystaging", "lookupfill", "identityvenuepages", "identityprojection",
    "identitymodel"))

IDENTITY = (
    "identity/*", *IDENTITY_ADAPTERS,
    "*/src/test/scala/services/identity/*",
    "common/src/main/resources/title-rules.tsv", "common/src/main/resources/title-words.tsv",
    "common/src/main/scala/services/titles/rules/*", "common/src/main/scala/services/titles/TitleNormalizer.scala",
    "*/src/test/scala/services/titles/rules/*", "worker/src/test/scala/scripts/*",
    "worker/src/test/scala/tools/HardClusterRatchetSpec.scala", "worker/src/test/scala/tools/CountryScope.scala",
    "worker/src/fixtures/*", "testkit/src/main/scala/services/identity/*",
    "testkit/src/main/scala/services/movies/SingleCountryNormalizer.scala",
    "testkit/src/main/scala/services/movies/NormalizerTrace.scala",
    "test/resources/fixtures/identity-*", "test/resources/fixtures/corpus/*", "test/resources/fixtures/drift-slices/*")
TAKES = (
    "identity/src/main/*", *IDENTITY_ADAPTERS,
    "common/src/main/resources/title-rules.tsv", "common/src/main/resources/title-words.tsv",
    "common/src/main/scala/services/titles/rules/*", "common/src/main/scala/services/titles/TitleNormalizer.scala",
    "test/resources/fixtures/identity-judgements.tsv")
# What the identity specs read by CLASS alone (2026-11-19: common's code and the testkit), the test-impact selection
# then keeping only the specs whose classes reach the change. The worker's test tree since 2026-12-12: the identity specs
# build on its doubles and builders outside services/identity/ (ProjectedRows, HydratedMovieCache, RecordingEventBus,
# InMemoryScheduledRunStore, TmdbStoreWrites, ...; the compiler's record, TestImpact.reach), and a change to one ran
# none of them before landing.
IDENTITY_REACH = ("common/src/main/scala/*", "common/src/main/java/*", "testkit/src/main/scala/*", "worker/src/test/*")
DRIFT = ("worker/src/main/*", "worker/src/test/scala/scripts/IdentityDrift*",
         "worker/src/test/scala/scripts/IdentityLiveDrift*", "scripts/ci/identity-drift-check*",
         "scripts/ci/identity_drift_check*", "scripts/ci/commit_rules*", "scripts/ci/commit_facts.py",
         "scripts/ci/allow_list_rules.py", "scripts/ci/drift_guard_rules.py", "scripts/ci/retype_rules.py")
PRODUCTION = ("*/src/main/*", "conf/*", "*/conf/*", "build.sbt", "project/*", "infra/nix/*", "infra/kubernetes/*",
              "Dockerfile")
LINT_READ = ("scripts/*", ".github/*", ".claude/*", "CLAUDE.md", "build.sbt", "project/*", "*/src/test/*",
             "*/src/it/*", "*/src/page/*.scala", "worker/src/fixtures/*", "scrapers/src/fixtures/*",
             "http/src/fixtures/*", "repochecks/src/fixtures/*", "testkit/*")


def is_identity_path(path: str) -> bool:
    return matches(path, IDENTITY)


def is_take_path(path: str) -> bool:
    return matches(path, TAKES)


def is_identity_reach_path(path: str) -> bool:
    return matches(path, IDENTITY_REACH)


def is_drift_path(path: str) -> bool:
    return is_identity_path(path) or matches(path, DRIFT)


def is_production_path(path: str) -> bool:
    return matches(path, PRODUCTION)


def read_by_lint_specs(path: str) -> bool:
    """Whether a push of `path` runs the sbt check for the lint specs (the mobile apps' trees are no sbt module's)."""
    return not matches(path, ("android/*", "ios/*")) and matches(path, LINT_READ)


SHELL_SHEBANG = re.compile(r"^#!.*[/ ](ba|da|k)?sh( |$)")
PYTHON_SHEBANG = re.compile(r"^#!.*python")


def basename(path: str) -> str:
    return path.rsplit("/", 1)[-1]


def is_shell_path(path: str, first_line: FirstLine) -> bool:
    """What shellcheck reads: a .sh, the hooks (bar the Python ones), and a tool with no extension whose shebang names a shell."""
    if matches(path, ("*.sh",)):
        return True
    if matches(path, ("scripts/hooks/*",)):
        return "python" not in first_line(path)
    return "." not in basename(path) and bool(SHELL_SHEBANG.search(first_line(path)))


TOOL_ROOTS = ("scripts/", "infra/", ".github/", "android/scripts/", "ios/scripts/")


def is_tool_name(path: str) -> bool:
    """An extension-less file where the tools live: a shell tool, or one migrated from it (its frozen shell rows gone)."""
    return path.startswith(TOOL_ROOTS) and "." not in basename(path) and "/src/" not in path


def identity_change(paths: Iterable[str]) -> List[str]:
    """`identity` when one of the paths can move takes."""
    return ["identity"] if any(is_take_path(p) for p in paths) else []


MODULES = "(geodata|base|http|common|identity|scrapers|worker|web)"
COUPLING = re.compile(
    rf"^({MODULES}/src/main/.*\.(scala|java)|build\.sbt|coupling\.sbt|project/[^/]*\.(scala|sbt)|quality/baselines/(measure|effect)-rules\.tsv|vendor/ratchets/(jvm|sbt)/.*|"
    r"test/resources/coupling-(baseline|layers|exemptions|fanout-refs|collaborators)\.tsv|"
    r"scripts/ci/coupling_(ratchet|rows|violations|growth|exemption_table|exemption_history|reasons|renames|splits|"
    r"verdicts)\.py|scripts/design-rules/(coupling_exemptions|exemptions|table_cli)\.py)$")
QUALITY = re.compile(
    rf"^({MODULES}/src/main/.*\.scala|[^/]+/src/[^/]+/scala/.*\.scala|quality/baselines/.*|project/[^/]*\.scala|"
    r"coupling\.sbt|test/resources/(complexity|length|duplication|test-duplication|test-length|scala-mixed|scala-safety|scala-typed-ids|scala-hand-json|scala-value-class|scala-hand-release|scala-implicit-use|scala-mutable-sink|scala-pass-through|scala-object-state|scala-mutable-signature|scala-point-markers|scala-ports|scala-source-rules|scala-family|scala-warnings)-baseline\.tsv|"
    r"test/resources/scala-mixed-exceptions\.tsv|"
    r"scripts/ci/quality_ratchet\.py|scripts/ratchets_lib/opt_in_kinds\.py|"
    r"scripts/design-rules/(naming_lint|design_check|js_modules|exemptions|data_tables|mixed_exceptions|table_cli)\.py|vendor/ratchets/.*|"
    r"scripts/ratchets_lib/design_rules\.py|test/resources/design-(rules|baseline|exemptions|introductions)\.tsv)$")
JS_QUALITY = re.compile(
    r"^(web/src/main/assets/js/.*|infra/version-dashboard/src/.*|test/resources/js-quality-baseline\.tsv|"
    r"ratchets\.tsv|scripts/ci/trailers\.py|"
    r"scripts/js-quality/.*|scripts/js-quality-report|scripts/js_quality_report\.py|"
    r"scripts/lib/pinned_npm_tools\.py|scripts/design-rules/[a-z_]+\.py|scripts/ratchets_lib/design_rules\.py|"
    r"test/resources/design-(rules|baseline|exemptions|introductions)\.tsv)$")
PYTHON_TREES = ("scripts/*", ".github/scripts/*", "infra/bin/*", "infra/nix/bin/*", "infra/nix/files/*",
                "android/scripts/*", "ios/scripts/*")
PY_QUALITY = tuple(tree + ".py" for tree in PYTHON_TREES) + (
    "test/resources/py-quality-baseline.tsv", "test/resources/py-types-baseline.tsv", "scripts/ratchets_lib/migrated.py", "scripts/py-quality-report",
    "ratchets.tsv",
    "test/resources/design-rules.tsv", "test/resources/design-baseline.tsv", "test/resources/design-exemptions.tsv",
    "test/resources/design-introductions.tsv",
    "test/resources/quality-exceptions.tsv",
    "pyrightconfig.json",
    "vendor/ratchets/*")  # the measures and engine every Python gate runs (2026-12-23: a bump of them ran none)


def coupling_paths(paths: Iterable[str]) -> List[str]:
    return [p for p in paths if COUPLING.search(p)]


def quality_paths(paths: Iterable[str]) -> List[str]:
    return [p for p in paths if QUALITY.search(p)]


def js_quality_paths(paths: Iterable[str]) -> List[str]:
    return [p for p in paths if JS_QUALITY.search(p)]


def is_py_quality_path(path: str, first_line: FirstLine) -> bool:
    """A Python tool (a .py, or an extension-less file whose first line names python), its baseline, the measure, its
    engine or pyrightconfig.json; a self-test is reported, never held."""
    if path.endswith("_test.py"):
        return False
    return matches(path, PY_QUALITY) or is_extensionless_python(path, first_line)


def is_held_python(path: str, first_line: FirstLine) -> bool:
    """A Python tool the Python gates hold (a .py of a Python tree, or an extension-less one); a self-test is not held."""
    return not path.endswith("_test.py") and (
        matches(path, tuple(tree + ".py" for tree in PYTHON_TREES)) or is_extensionless_python(path, first_line))


def is_extensionless_python(path: str, first_line: FirstLine) -> bool:
    """An extension-less file of a Python tree whose first line names python (the registry's `python-extensionless`)."""
    return matches(path, PYTHON_TREES) and "." not in basename(path) and bool(PYTHON_SHEBANG.search(first_line(path)))


def py_quality_paths(paths: Iterable[str], first_line: FirstLine) -> List[str]:
    return [p for p in paths if is_py_quality_path(p, first_line)]


# WHAT A LIVING DOC NAMES (the `docrefs` check, scripts/ci/doc_refs.py, and the plan's selection by the paths docs name)
PREFIXES = ("scripts/", ".github/", "docs/", "test/resources/", "infra/")
HISTORY_PREFIXES = ("docs/identity-experiments/", "docs/investigations/", "docs/proposals/", "docs/synopsis-resolution/",
                    "docs/venue-maps/")
HISTORY_DOCS = frozenset({"docs/agent-workflow-history.md", "docs/design/identity-known-wrongs-and-todos.md",
                          "docs/white-cinema-investigations.md"})
SPAN = re.compile(r"`([^`\n]+)`")
PLACEHOLDER = re.compile(r"[*<>{}$\[\]|=()]|\.\.\.|…")
TAIL = re.compile(r"(?::\d+(?:-\d+)?|#.*)$")


def is_living(path: str) -> bool:
    """Whether a tracked file is a doc this check reads (pure)."""
    if not path.endswith(".md") or path in HISTORY_DOCS or path.startswith(HISTORY_PREFIXES):
        return False
    return path == "CLAUDE.md" or path.startswith(".claude/skills/") or (
        path.startswith("docs/") and (path.count("/") == 1 or path.startswith("docs/design/")))


def named_path(token: str) -> str:
    """The repository path a backticked word names, its `:line` or `#anchor` tail and punctuation cut; "" when none (pure)."""
    path = TAIL.sub("", token.strip(",;:.'\"")).rstrip(",;:.")
    return path if path.startswith(PREFIXES) and not PLACEHOLDER.search(path) else ""


def words_of(span: str) -> List[str]:
    """The words of a backticked span that may name a path: none for an absolute or `~` one, outside the repository (pure)."""
    return [] if span.startswith(("~", "/")) else span.split()


def mentions(text: str) -> List[Tuple[int, str]]:
    """Each (line, path) a doc's backticks name under a watched prefix (pure)."""
    named = [(number, named_path(word)) for number, line in enumerate(text.splitlines(), 1)
             for span in SPAN.findall(line) for word in words_of(span)]
    return [(number, path) for number, path in named if path]
