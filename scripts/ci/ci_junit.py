"""A job's JUnit reports as metrics lines: totals, the slowest suites and tests (job_metrics.py's `tests`, `suite` and
`test` lines). Pure over the parsed reports apart from the glob and the parse."""
import glob
import os
import xml.etree.ElementTree as ElementTree
from typing import Any, Dict, List, Set, Tuple

Line = Dict[str, Any]
TOP = 15
JUNIT_GLOBS = ["target/test-reports/**/*.xml", "*/target/test-reports/**/*.xml",
               "page-tests-playwright/**/junit*.xml", "page-tests-playwright/reports/**/*.xml",
               "ios-localserver*.xml", "android/app/build/test-results/**/*.xml"]


def _failed(case: Any) -> bool:
    return case.find("failure") is not None or case.find("error") is not None


def _status(case: Any) -> str:
    if _failed(case):
        return "failed"
    return "skipped" if case.find("skipped") is not None else "passed"


def _parsed_reports(paths: List[str]) -> List[Tuple[str, Any]]:
    """(path, root element) of each JUnit report that parses."""
    parsed: List[Tuple[str, Any]] = []
    for path in paths:
        try:
            parsed.append((path, ElementTree.parse(path).getroot()))
        except (ElementTree.ParseError, OSError):
            continue
    return parsed


def _suites_in(root: Any) -> List[Any]:
    return [root] if root.tag == "testsuite" else list(root.iter("testsuite"))


def _suite_line(name: str, cases: List[Any], suite: Any) -> Line:
    """The `suite` line of one suite."""
    seconds = _suite_seconds(suite, cases)
    return {"kind": "suite", "suite": name[:200], "tests": len(cases), "failed": sum(map(_failed, cases)),
            "skipped": sum(1 for case in cases if case.find("skipped") is not None), "time_s": round(seconds, 2)}


def _suite_seconds(suite: Any, cases: List[Any]) -> float:
    return float(suite.get("time") or sum(float(case.get("time") or 0) for case in cases) or 0)


def _test_line(name: str, case: Any) -> Line:
    return {"kind": "test", "suite": name[:200], "test": (case.get("name") or "")[:200],
            "time_s": round(float(case.get("time") or 0), 3), "status": _status(case)}


def _glob(root: str, pattern: str) -> List[str]:
    return glob.glob(os.path.join(root, pattern), recursive=True)


def _report_paths(root: str) -> List[str]:
    return sorted({path for pattern in JUNIT_GLOBS for path in _glob(root, pattern)})


def _unseen_suites(reports: List[Tuple[str, Any]]) -> List[Tuple[str, List[Any], Any]]:
    """(name, cases, suite) of every suite of the reports. sbt writes a suite's report twice (the root's
    target/test-reports and the module's): each is counted once."""
    found: List[Tuple[str, List[Any], Any]] = []
    seen: Set[Tuple[Any, ...]] = set()
    for path, root in reports:
        for suite in _suites_in(root):
            cases = list(suite.findall("testcase"))
            name = suite.get("name") or os.path.basename(path)
            full, short = (name, len(cases), suite.get("time"), suite.get("timestamp"), suite.get("hostname")), (name, len(cases), suite.get("time"))
            if full not in seen and short not in seen:
                found.append((name, cases, suite))
            seen.update((full, short))
    return found


def _totals(files: int, found: List[Tuple[str, List[Any], Any]], suites: List[Line]) -> Line:
    """The `tests` line's figures: reports read, tests, failed, skipped and the suites' total seconds."""
    return {"files": files, "tests": sum(s["tests"] for s in suites), "failed": sum(s["failed"] for s in suites),
            "skipped": sum(s["skipped"] for s in suites),
            "time_s": round(sum(_suite_seconds(suite, cases) for _, cases, suite in found), 1)}


def _slowest(suites: List[Line], tests: List[Line]) -> List[Line]:
    """The slowest suites and tests, then the failed tests the slowest do not already hold."""
    slow_tests = sorted(tests, key=lambda t: -t["time_s"])[:TOP]
    failed_tests = [t for t in tests if t["status"] == "failed"][:TOP]
    return sorted(suites, key=lambda s: -s["time_s"])[:TOP] + slow_tests + [t for t in failed_tests if t not in slow_tests]


def junit(root: str = ".") -> List[Line]:
    """Every JUnit report under the job's known report paths: totals, the slowest suites and tests."""
    reports = _parsed_reports(_report_paths(root))
    if not reports:
        return []
    found = _unseen_suites(reports)
    suites = [_suite_line(name, cases, suite) for name, cases, suite in found]
    tests = [_test_line(name, case) for name, cases, _ in found for case in cases]
    return [dict(kind="tests", suites=len(suites), **_totals(len(reports), found, suites))] + _slowest(suites, tests)
