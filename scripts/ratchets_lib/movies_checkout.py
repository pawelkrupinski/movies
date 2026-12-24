"""THE CHECKOUT THIS PROCESS JUDGES, built once (the shared library's engine takes its checkout, never fetches one:
`ratchets.checkout.Checkout` = the files, git's history and ratchets.tsv, parsed). The movies tools keep module-level
entry points (a ratchet's `main` reads the working directory); this is their composition root, the one place the three
are built, once per working directory and run, and handed down. A unit test hands the library its own in-memory ones."""
from __future__ import annotations

import functools
import os

import ratchets_path

ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import baseline_ratchet, config, measured_rows, tool_git, tool_process  # noqa: E402
from ratchets.checkout import Checkout  # noqa: E402
from ratchets.seams.tool_files import Files  # noqa: E402


@functools.lru_cache(maxsize=None)
def checkout_at(root: str) -> Checkout:
    """The checkout at `root`: its files, its git, its registry, and where gates record their measured rows for the results artifact
    (`RATCHETS_RESULTS_DIR`, read once with the rest of the environment: the library's own gate_run reads it the same way)."""
    files = Files(Files.here().disk, root)
    env = tool_process.environment()
    return Checkout(files, tool_git.SubprocessGitRepo(tool_git.Git.here(root)), config.load(files, root, env),
                    env.get(measured_rows.ENVIRONMENT) or None)


def here() -> Checkout:
    """The checkout of the working directory (what a ratchet judges when it is run)."""
    return checkout_at(os.getcwd())


def record_measured(spec: baseline_ratchet.Spec, current: baseline_ratchet.Rows) -> None:
    """For a gate that judges through the engine's `check` (which records nothing): the rows it measured, recorded for the results
    artifact as the engine's own `run` does, when the run was handed a results directory; nowhere otherwise."""
    checkout = here()
    if checkout.results is not None:
        rows = "".join(f"{kind}\t{key}\t{baseline_ratchet.show(value)}\n" for (kind, key), value in sorted(current.items()))
        measured_rows.record(checkout.files, checkout.results, spec.tool, spec.baseline, spec.exceptions or "", rows)
