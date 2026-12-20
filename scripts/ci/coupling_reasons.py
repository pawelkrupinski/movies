"""THE ONE REASON LINT every exception table shares, movies' entry to the shared library's `ratchets.reasons` (vendor/ratchets; the
lint of a row's `<role>: <specific why>`, a limit column's verdict and the kept split are the library's, held by its tests). The
callers keep this module's name and path; the library path comes from scripts/ratchets_lib."""
from __future__ import annotations

import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "ratchets_lib"))
import ratchets_path  # noqa: E402
ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets.reasons import (EXEMPT_TRAILER as EXEMPT_TRAILER, GENERIC_REASONS as GENERIC_REASONS, ISO_DATE as ISO_DATE,  # noqa: E402,F401  (re-exported)
                              REASON_MIN_CHARS as REASON_MIN_CHARS, REASON_MIN_WORDS as REASON_MIN_WORDS,
                              REASON_SHAPE as REASON_SHAPE, ROLE_MAX_WORDS as ROLE_MAX_WORDS, kept_split as kept_split,
                              limit_verdict as limit_verdict, reason_problems as reason_problems, table_limits as table_limits)
