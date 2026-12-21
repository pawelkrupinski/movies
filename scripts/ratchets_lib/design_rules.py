"""THE DESIGN RULES TABLE OF THIS CHECKOUT, read through the shared library (vendor/ratchets): the library's defaults, then the
table the registry's `design-rules` setting names (ratchets.tsv). The one place a movies tool turns a checkout's root into its
`rules_table.Rules`; the quality reports and the shell gate read their limits from it."""
from __future__ import annotations

import os

import ratchets_path

ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import config, rules_table, tool_process  # noqa: E402
from ratchets.seams.tool_files import Files, LocalDisk  # noqa: E402

FAMILY_EXCEPTIONS = "test/resources/family-exceptions.tsv"  # the families kept on purpose (their rows left to this table)


def load(root: str) -> rules_table.Rules:
    """The rules of the checkout at `root` (read from its disk: the rules are the checkout's, whatever the working directory)."""
    base = os.path.abspath(root)
    files = Files(LocalDisk(), base)
    registry = config.load(files, base, tool_process.environment())
    return rules_table.load(files, registry.setting("design-rules"))
