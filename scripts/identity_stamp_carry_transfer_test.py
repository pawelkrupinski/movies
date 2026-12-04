#!/usr/bin/env python3
"""identity_stamp_carry_transfer.py, THE REBASE TRANSFER: a proof of one range stands for another only with the same
patch and identity-equal bases (every stamp, not only the carried ones), and any unreadable digest or missing patch-id
refuses. The module under test is `module` (identity_stamp_carry_transfer_mutation_test.py swaps in each mutant)."""
from __future__ import annotations

import os
import sys
import unittest
from types import ModuleType

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_stamp_carry_transfer  # noqa: E402

module: ModuleType = identity_stamp_carry_transfer
PATCH = "a" * 40


def digests(**moved: str) -> dict[str, str]:
    """A commit's raw digests: each stamp's own, unless `moved` names another (keyword: the stamp, underscored)."""
    out = {"identity-rules": "1" * 64, "venue-slot": "2" * 64, "agreement-rules": "3" * 64}
    out.update({k.replace("_", "-"): v for k, v in moved.items()})
    return out


class TransferTest(unittest.TestCase):
    def refusals(self, *args, **kwargs) -> list[str]:
        return module.transfer_refusals(*args, **kwargs)

    def test_an_unrelated_gained_commit_carries(self):
        """Main gained commits that change nothing any stamp hashes: the same patch over identity-equal bases."""
        self.assertEqual([], self.refusals(PATCH, PATCH, digests(), digests(), digests(), digests()))
        self.assertEqual([], self.refusals(PATCH, PATCH, digests(), digests()))

    def test_a_gained_commit_touching_a_carried_stamps_input_never_carries(self):
        why = self.refusals(PATCH, PATCH, digests(), digests(identity_rules="9" * 64))
        self.assertEqual(1, len(why), why)
        self.assertIn("identity-rules: the bases differ", why[0])

    def test_a_gained_commit_touching_a_stamp_the_proof_does_not_carry_never_carries_either(self):
        """venue-slot is never carried by a what-if, yet a base that moved it is not the base the proof ran on."""
        why = self.refusals(PATCH, PATCH, digests(), digests(venue_slot="9" * 64))
        self.assertEqual(["venue-slot"], [w.split(":")[0] for w in why], why)

    def test_heads_that_differ_never_carry(self):
        why = self.refusals(PATCH, PATCH, digests(), digests(), digests(), digests(agreement_rules="9" * 64))
        self.assertEqual(["agreement-rules"], [w.split(":")[0] for w in why], why)
        self.assertIn("heads differ", why[0])

    def test_a_changed_lane_patch_never_carries(self):
        why = self.refusals(PATCH, "b" * 40, digests(), digests(), digests(), digests())
        self.assertEqual(1, len(why), why)
        self.assertIn("the lane's patch changed", why[0])

    def test_a_missing_patch_id_never_carries_even_on_both_sides(self):
        for old, new in (("", PATCH), (PATCH, ""), ("", "")):
            with self.subTest(old=old, new=new):
                self.assertIn("a patch-id is missing", " ".join(self.refusals(old, new, digests(), digests())))

    def test_a_digest_that_could_not_be_made_never_carries_even_when_both_are_unreadable(self):
        for old, new in (({}, digests()), (digests(), {}), ({}, {}),
                         (digests(identity_rules="error"), digests(identity_rules="error"))):
            with self.subTest(old=old, new=new):
                why = self.refusals(PATCH, PATCH, old, new)
                self.assertTrue(why)
                self.assertIn("could not be read", why[0])

    def test_an_unreadable_head_digest_never_carries(self):
        why = self.refusals(PATCH, PATCH, digests(), digests(), {}, {})
        self.assertEqual(3, len(why), why)


if __name__ == "__main__":
    unittest.main()
