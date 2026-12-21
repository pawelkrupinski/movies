"""THE LIBRARY'S QUALITY GATES AS THIS REPOSITORY'S REGISTRY CONFIGURES THEM (ratchets.tsv `quality-language` rows and settings): the Swift,
Kotlin, Nix, Terraform and Twirl gate (`ratchets.file_quality`), the JS/TS gate (`ratchets.js_quality`), the Python quality gate
(`ratchets.py_quality`) and the strict typing gate (`ratchets.py_types`), each one baseline. What the
ratchet diff, its registry (scripts/ci/ratchet_specs.py) and the report entries read of them -- the baselines, kinds, engine specs and
production paths -- comes from here, derived from the registry, so no second list of them exists."""
from __future__ import annotations

import os
import sys
from functools import lru_cache
from typing import Dict, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # ratchets_path and movies_checkout beside it
import ratchets_path  # noqa: E402

ratchets_path.enable()
from ratchets import baseline_ratchet, config, file_quality, js_quality, py_quality, py_types, quality_languages  # noqa: E402
from ratchets.checkout import Checkout  # noqa: E402
from ratchets.quality_languages import LanguageRow  # noqa: E402
import movies_checkout  # noqa: E402

ROOT = ratchets_path.ROOT
FAMILY_KINDS = baseline_ratchet.FAMILY_KINDS
JS_KINDS = js_quality.KINDS


@lru_cache(maxsize=None)
def checkout() -> Checkout:
    """This repository's checkout (the registry is its ratchets.tsv, whatever the working directory)."""
    return movies_checkout.checkout_at(ROOT)


def registry() -> config.Config:
    return checkout().registry


def file_rows() -> Dict[str, LanguageRow]:
    """The Swift, Kotlin, Nix, Terraform and Twirl rows the registry enables, by language."""
    return {name: row for name, row in quality_languages.enabled(registry()).items() if name in quality_languages.FILE_LANGUAGES}


def file_specs() -> Dict[str, baseline_ratchet.Spec]:
    return {name: file_quality.spec_for(registry(), row) for name, row in file_rows().items()}


def file_kinds(language: str) -> Tuple[str, ...]:
    """The kinds one file-level language freezes (its spec's trailers')."""
    return tuple(kind for kinds in file_quality.spec_for(registry(), file_rows()[language]).trailers.values() for kind in kinds)


def js_row() -> LanguageRow:
    return js_quality.js_row(registry())


def js_baseline() -> str:
    return js_row().baseline


def js_production_paths() -> Tuple[str, ...]:
    """The path prefixes the JS/TS gate holds: its areas file's, each as a directory."""
    return js_quality.production_paths(checkout().files.read_text(js_row().areas))



def py_spec() -> baseline_ratchet.Spec:
    """The Python quality gate's spec: its families (the registry's `python-extra-rows`) frozen, and its baseline."""
    return py_quality.spec_for(registry(), bool(registry().setting("python-extra-rows")))


def py_kinds() -> Tuple[str, ...]:
    return py_spec().kinds


def types_spec() -> baseline_ratchet.Spec:
    """The strict typing gate's spec: annotation debt (frozen, only falling) and every other rule (0)."""
    return py_types.spec_for(registry())


def types_kinds() -> Tuple[str, ...]:
    return (registry().setting("pyright-debt-kind"), py_types.OTHER)
