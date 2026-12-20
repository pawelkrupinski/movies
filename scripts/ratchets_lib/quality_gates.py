"""THE LIBRARY'S QUALITY GATES AS THIS REPOSITORY'S REGISTRY CONFIGURES THEM (ratchets.tsv `quality-language` rows): the Swift, Kotlin,
Nix, Terraform and Twirl gate (`ratchets.file_quality`) and the JS/TS gate (`ratchets.js_quality`), each one baseline. What the
ratchet diff, its registry (scripts/ci/ratchet_specs.py) and the report entries read of them -- the baselines, kinds, engine specs and
production paths -- comes from here, derived from the registry, so no second list of them exists."""
from __future__ import annotations

from functools import lru_cache
from typing import Dict, Tuple

import ratchets_path

ratchets_path.enable()
from ratchets import baseline_ratchet, config, file_quality, js_quality, quality_languages  # noqa: E402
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


def js_spec() -> baseline_ratchet.Spec:
    return js_quality.spec_for(registry(), js_row(), js_production_paths())


def js_gated(key: str) -> bool:
    return baseline_ratchet.gated(js_spec(), key)
