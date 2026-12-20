"""THE EXCEPTION TABLES, movies' entry to the shared library's `ratchets.exemptions` (vendor/ratchets; the one exception model,
its `Table`, `refusals` and the why lints are the library's, held by its tests). This file only hands the library what it asks
of its caller: the repository the pushed ranges are read from (the one checkout of the run, scripts/ratchets_lib/movies_checkout.py;
a caller passing no `repo` gets the working directory's) and the design exemptions' path (the registry's `design-exemptions`).
Every exception table of the repository is built on `Table` through here; see docs/design/ratchet-unification.md."""
from __future__ import annotations

import os
from typing import Callable, List, Mapping, Optional, Sequence, Tuple

import trailers  # scripts/ci's entry to the library's trailers (the importer has put scripts/ci on the path): the one place the working directory's repository is chosen, and the library's path
import movies_checkout  # scripts/ratchets_lib, on the path since trailers
from ratchets import exemptions as library, tool_git
from ratchets.exemptions import (DATA_TABLE_SHAPE as DATA_TABLE_SHAPE, Key as Key, Reason as Reason, Table as Table,  # re-exported
                                 added_rows as added_rows, data_table_reason as data_table_reason, limit_problems as limit_problems,
                                 limit_verdict as limit_verdict, limits as limits, loosened as loosened, measure_problems as measure_problems,
                                 measured_rows as measured_rows, parse as parse, presence_problems as presence_problems, row_problems as row_problems,
                                 show as show, specific_reason as specific_reason)

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))


def setting(name: str) -> str:
    """The `name` setting of this repository's registry (ratchets.tsv; the checkout these tools are in, whatever the working directory): the path of an exception table."""
    return movies_checkout.checkout_at(ROOT).registry.setting(name)


def trailer_problems(ranges: Sequence[str], trailer_kinds: Mapping[str, Tuple[str, ...]], table: str,
                     repo: Optional[tool_git.GitRepo] = None) -> List[str]:
    return library.trailer_problems(ranges, trailer_kinds, table, trailers.repository(repo))


def refusals(table: Table, text: str, measured: Mapping[Key, float], ranges: Sequence[str] = (),
             judged: Callable[[str], bool] = lambda _: True, repo: Optional[tool_git.GitRepo] = None) -> List[str]:
    return library.refusals(table, text, measured, ranges, judged, trailers.repository(repo))
