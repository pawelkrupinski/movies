#!/usr/bin/env python3
"""coupling_exemptions.py's tests: every row of the coupling exemption table carries its date and a specific why in the one
exception model's columns (`kind pattern added why limit`); a row added or its limit raised (`exempt` is the highest) needs
`Coupling: <why>` in its own commit, a fan-out or package row added also `Coupling: exempt <Class> — <reason>` (a row
dropped or a limit lowered none); the checked-in table holds. COUPLING_EXEMPTIONS_UNDER_TEST names another copy of the tool
(the mutation test's mutants)."""
from __future__ import annotations

import os
import subprocess
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path[:0] = [os.path.join(os.path.dirname(HERE), "lib")]
from harness.cli_harness import ScratchRepositoryCase  # noqa: E402

TOOL = os.environ.get("COUPLING_EXEMPTIONS_UNDER_TEST") or os.path.join(HERE, "coupling_exemptions.py")
RATCHET = os.path.join(os.path.dirname(HERE), "ci", "coupling_ratchet.py")
EXEMPTIONS = "test/resources/coupling-exemptions.tsv"
ROOTS_WHY = "composition root: every collaboration is wired here, so its fan-out is the application's size"
EXEMPTION_ROWS = f"# kind\tpattern\tadded\twhy\tlimit\nroot\tmodules.*\t2026-11-18\t{ROOTS_WHY}\texempt\n"
STAGE = "services.identity.Clustering"
STAGE_WHY = "pipeline stage: clusters a family's members; needs the evidence, edges and solver it sequences"
BUNDLES_WHY = "metric bundles: each registers its own Prometheus series and no caller swaps one for another"
WIRING_WHY = "venue table: one row a venue, each naming the scraper class that reads it"


def row(kind: str, pattern: str, why: str, limit: str = "exempt", added: str = "2026-11-19") -> str:
    return f"{kind}\t{pattern}\t{added}\t{why}\t{limit}\n"


def class_row(why: str = STAGE_WHY, added: str = "2026-11-19") -> str:
    return row("class", STAGE, why, added=added)


class CouplingExemptionsTest(ScratchRepositoryCase):
    def setUp(self):
        super().setUp()
        self.base = self.commit({EXEMPTIONS: EXEMPTION_ROWS}, "base")

    def check(self, rng=None):
        done = self.run_python(TOOL, "check", *(["--range", rng] if rng else []))
        return done.returncode, done.stdout + done.stderr

    def assert_fails(self, *said, rng=None):
        rc, out = self.check(rng)
        self.assertEqual(1, rc, out)
        for s in said:
            self.assertIn(s, out)

    def assert_passes(self, rng=None):
        rc, out = self.check(rng)
        self.assertEqual(0, rc, out)
        return out

    def exempt(self, added_row: str, message: str) -> str:
        return self.commit({EXEMPTIONS: EXEMPTION_ROWS + added_row}, message)

    def test_the_base_table_passes(self):
        self.assertIn("coupling exemptions: 1 rows", self.assert_passes())

    def test_the_checked_in_table_holds(self):
        done = subprocess.run([sys.executable, "-I", "-B", TOOL, "check"], cwd=ROOT, capture_output=True, text=True)
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)

    def test_a_row_added_without_a_trailer_fails(self):
        head = self.exempt(row("registry", "worker.Wiring", WIRING_WHY), "exempt it")
        self.assert_fails("registry worker.Wiring added (no `Coupling:` trailer)", rng=f"{self.base}..{head}")

    def test_a_row_added_with_both_trailers_passes(self):
        head = self.exempt(row("registry", "worker.Wiring", WIRING_WHY), f"exempt it\n\nCoupling: exempt Wiring — {WIRING_WHY}")
        self.assert_passes(f"{self.base}..{head}")

    def test_a_trailer_folded_onto_a_continuation_line_passes(self):
        # git reads an indented continuation line as part of the trailer's value; the tool must read it whole
        folded = WIRING_WHY.replace(" each naming", "\n each naming")
        head = self.exempt(row("registry", "worker.Wiring", WIRING_WHY), f"exempt it\n\nCoupling: exempt Wiring — {folded}")
        self.assert_passes(f"{self.base}..{head}")

    def test_a_foundation_row_needs_only_the_coupling_trailer(self):
        head = self.exempt(row("foundation", "models.base", "foundation package: stable value types every layer reads"),
                           "exempt it\n\nCoupling: the base value types")
        self.assert_passes(f"{self.base}..{head}")

    def test_a_limit_raised_without_a_trailer_fails(self):
        first = self.exempt(row("config", "settings.Config", "config root: resolves every setting in one place", "40"),
                            "limit it\n\nCoupling: exempt Config — config root: resolves every setting in one place")
        head = self.commit({EXEMPTIONS: EXEMPTION_ROWS + row("config", "settings.Config", "config root: resolves every setting in one place", "60")}, "raise it")
        self.assert_fails("config settings.Config loosened (no `Coupling:` trailer)", rng=f"{first}..{head}")

    def test_a_limit_made_exempt_without_a_trailer_fails(self):
        first = self.exempt(row("config", "settings.Config", "config root: resolves every setting in one place", "40"),
                            "limit it\n\nCoupling: exempt Config — config root: resolves every setting in one place")
        head = self.commit({EXEMPTIONS: EXEMPTION_ROWS + row("config", "settings.Config", "config root: resolves every setting in one place")}, "lift it")
        self.assert_fails("config settings.Config loosened", rng=f"{first}..{head}")

    def test_a_limit_lowered_or_a_row_dropped_needs_no_trailer(self):
        first = self.exempt(row("config", "settings.Config", "config root: resolves every setting in one place", "40"),
                            "limit it\n\nCoupling: exempt Config — config root: resolves every setting in one place")
        lowered = self.commit({EXEMPTIONS: EXEMPTION_ROWS + row("config", "settings.Config", "config root: resolves every setting in one place", "30")}, "lower it")
        self.assert_passes(f"{first}..{lowered}")
        dropped = self.commit({EXEMPTIONS: "# empty\n"}, "no roots exempt")
        self.assert_passes(f"{self.base}..{dropped}")

    def test_a_batch_where_only_the_other_commit_carries_the_trailer_fails(self):
        own = EXEMPTION_ROWS + row("registry", "worker.Wiring", WIRING_WHY)
        self.commit({EXEMPTIONS: own}, f"change A: exempt it\n\nCoupling: exempt Wiring — {WIRING_WHY}")
        web = row("registry", "web.Wiring", WIRING_WHY)
        head = self.commit({EXEMPTIONS: own + web}, "change B: exempt more")
        self.assert_fails(f"{head[:9]} change B: exempt more: exemption registry web.Wiring added", rng=f"{self.base}..{head}")

    def test_a_row_of_a_kind_the_table_does_not_hold_fails(self):
        head = self.exempt(row("contract", "services.cinemas.*", WIRING_WHY), "exempt it\n\nCoupling: a contract")
        self.assert_fails("contract services.cinemas.*: not a root / registry / config / class / foundation / package row",
                          rng=f"{self.base}..{head}")

    def test_the_old_column_order_fails(self):
        head = self.commit({EXEMPTIONS: EXEMPTION_ROWS + f"class\t{STAGE}\texempt\tidentity\t{STAGE_WHY}\n"}, "old order")
        self.assert_fails("no YYYY-MM-DD date", rng=f"{self.base}..{head}")

    def test_a_generic_reason_fails(self):
        why = "resolver class: it is complex and all of its collaborators are needed here"
        head = self.exempt(class_row(why), f"Clustering exempt\n\nCoupling: exempt Clustering — {why}")
        self.assert_fails("`complex` is generic", "`needed` is generic", rng=f"{self.base}..{head}")

    def test_the_class_name_as_the_whole_reason_fails(self):
        head = self.exempt(class_row("Clustering"), f"Clustering exempt\n\nCoupling: exempt Clustering — {STAGE_WHY}")
        self.assert_fails("the class's name is the whole reason", "lead with the class's role", rng=f"{self.base}..{head}")

    def test_a_short_reason_fails(self):
        head = self.exempt(class_row("stage: runs the Clustering"), f"Clustering exempt\n\nCoupling: exempt Clustering — {STAGE_WHY}")
        self.assert_fails("too short: 40+ characters and 6+ words besides the class's name", rng=f"{self.base}..{head}")

    def test_a_row_without_its_date_fails(self):
        head = self.exempt(class_row(added=""), f"Clustering exempt\n\nCoupling: exempt Clustering — {STAGE_WHY}")
        self.assert_fails("its `added` column '' is no YYYY-MM-DD date", rng=f"{self.base}..{head}")

    def test_a_row_already_in_the_table_is_linted_without_a_commit(self):
        self.commit({EXEMPTIONS: EXEMPTION_ROWS + class_row("complex")}, "a bad row that got in")
        self.assert_fails("`complex` is generic")

    def test_a_missing_exempt_trailer_fails(self):
        head = self.exempt(class_row(), "Clustering exempt\n\nCoupling: a pipeline stage")
        self.assert_fails("AN EXEMPTION ROW IS NOT ADMITTED",
                          "no `Coupling: exempt Clustering — <reason>` trailer in the commit's final trailer block",
                          rng=f"{self.base}..{head}")

    def test_the_trailer_may_name_the_class_in_full_and_use_two_hyphens(self):
        head = self.exempt(class_row(), f"Clustering exempt\n\nCoupling: exempt {STAGE} -- {STAGE_WHY}")
        self.assert_passes(f"{self.base}..{head}")

    def test_a_trailer_outside_the_final_block_fails(self):
        head = self.exempt(class_row(), f"Clustering exempt\n\nCoupling: exempt Clustering — {STAGE_WHY}\n\n"
                                        "Co-Authored-By: someone <someone@example.com>")
        self.assert_fails("no `Coupling: exempt Clustering", rng=f"{self.base}..{head}")

    def test_a_generic_trailer_reason_fails(self):
        head = self.exempt(class_row(), "Clustering exempt\n\nCoupling: exempt Clustering — needed")
        self.assert_fails("its trailer's reason ('needed')", rng=f"{self.base}..{head}")

    def test_a_package_row_is_held_like_a_class_row(self):
        head = self.exempt(row("package", "services.metrics", BUNDLES_WHY), f"metrics exempt\n\nCoupling: exempt services.metrics — {BUNDLES_WHY}")
        self.assert_passes(f"{self.base}..{head}")

    def test_a_package_row_without_its_exempt_trailer_fails(self):
        head = self.exempt(row("package", "services.metrics", BUNDLES_WHY), "metrics exempt\n\nCoupling: a metrics package")
        self.assert_fails("no `Coupling: exempt metrics — <reason>` trailer", rng=f"{self.base}..{head}")


class WeeklyListTest(ScratchRepositoryCase):
    """The weekly list (`coupling_ratchet.py new-exemptions`, scripts/coupling-report --new-exemptions) reads the same columns."""

    def test_it_lists_each_new_row_with_its_reason_and_commit(self):
        base = self.commit({EXEMPTIONS: EXEMPTION_ROWS}, "base")
        head = self.commit({EXEMPTIONS: EXEMPTION_ROWS + class_row()}, f"Clustering exempt\n\nCoupling: exempt Clustering — {STAGE_WHY}")
        voting_why = "pipeline stage: votes a cluster's film from the scored candidates it gathers"
        voting = row("class", "services.identity.Voting", voting_why, "14")
        later = self.commit({EXEMPTIONS: EXEMPTION_ROWS + voting}, f"Voting exempt, Clustering struck\n\nCoupling: exempt Voting — {voting_why}")
        done = self.run_python(RATCHET, "new-exemptions", "--since", "7d", "--rev", "HEAD")
        self.assertEqual(0, done.returncode, done.stdout + done.stderr)
        self.assertNotEqual(base, head)
        self.assertIn(f"- 2026-11-19 {head[:9]} `class` **{STAGE}** (struck since) (exempt): {STAGE_WHY}", done.stdout)
        self.assertIn(f"  trailer: Coupling: exempt Clustering — {STAGE_WHY}", done.stdout)
        self.assertIn(f"{later[:9]} `class` **services.identity.Voting** (14): {voting_why}", done.stdout)


if __name__ == "__main__":
    unittest.main()
