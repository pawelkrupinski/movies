"""scripts/ci/coupling_renames.py over an in-memory git history: what a range renamed, from the files at each revision, the
name-status lines and the pure-move verdicts a `History` answers -- no git, no process.
Run: python3 scripts/ci/coupling_renames_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import Dict, List, Sequence, Set

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from coupling_renames import RenameEvidence, members, rename_credit, source_of  # noqa: E402

LAYERS = "layer\tservices\t3\nlayer\tmodels\t1\n"


class InMemoryHistory:
    """Files per revision (a missing one reads as empty text, as `text_at` does), the range's name-status lines and the commits
    a pure-move check calls PURE. `declaring` answers as git grep would: the rev:path of each file declaring the type."""

    def __init__(self, files: Dict[str, Dict[str, str]], name_status: Dict[str, str] = {},
                 pure: Set[str] = frozenset(), commits: Sequence[str] = ()) -> None:  # type: ignore[assignment]
        self.files, self.statuses, self.pure, self.log = files, name_status, set(pure), list(commits)

    def file_at(self, rev: str, path: str) -> str:
        return self.files.get(rev, {}).get(path, "")

    def name_status(self, *args: str) -> str:
        return self.statuses.get(" ".join(args), "")

    def changed_sources(self, base: str, head: str) -> List[str]:
        return sorted(p for p in self.files.get(head, {}) if p.endswith(".scala") and self.file_at(base, p) != self.file_at(head, p))

    def declaring(self, rev: str, simple: str) -> str:
        words = (f"class {simple}\n", f"object {simple}\n", f"trait {simple}\n", f"enum {simple}\n")
        return "".join(f"{rev}:{path}\n" for path, text in self.files.get(rev, {}).items()
                       if any(w in text + "\n" for w in words))

    def commits(self, rng: str, paths: Sequence[str]) -> List[str]:
        return list(self.log) if paths else []

    def pure_move(self, sha: str) -> bool:
        return sha in self.pure


def scala(package: str, declaration: str) -> str:
    return f"package {package}\n\n{declaration}\n"


class ClassRenameTest(unittest.TestCase):
    def test_a_class_whose_source_git_renames_is_a_rename(self) -> None:
        history = InMemoryHistory(
            {"base": {"a/src/main/Old.scala": scala("services.x", "final class Old")},
             "head": {"a/src/main/New.scala": scala("services.x", "final class New")}},
            {"-M -C base head": "R100\ta/src/main/Old.scala\ta/src/main/New.scala\n"})
        evidence = RenameEvidence("base..head", history)
        self.assertEqual("git renames a/src/main/Old.scala to a/src/main/New.scala",
                         evidence.class_renamed("services.x.Old", "services.x.New"))

    def test_a_class_no_source_declares_at_either_end_is_no_rename(self) -> None:
        evidence = RenameEvidence("base..head", InMemoryHistory({}))
        self.assertEqual("", evidence.class_renamed("services.x.Old", "services.x.New"))

    def test_a_pure_commit_that_moves_the_declaration_is_a_rename_the_check_vouches_for(self) -> None:
        history = InMemoryHistory(
            {"base": {"a/src/main/Old.scala": scala("services.x", "final class Old")},
             "head": {"a/src/main/New.scala": scala("services.x", "final class New")},
             "c1^": {"a/src/main/Old.scala": scala("services.x", "final class Old")},
             "c1": {"a/src/main/New.scala": scala("services.x", "final class New")}},
            {"-M -C base head": "", "-M c1^ c1": "R90\ta/src/main/Old.scala\ta/src/main/New.scala\n"},
            pure={"c1"}, commits=["c1"])
        self.assertEqual("scripts/pure-move-check calls c1 a PURE MOVE",
                         RenameEvidence("base..head", history).class_renamed("services.x.Old", "services.x.New"))
        impure = InMemoryHistory(history.files, history.statuses, pure=set(), commits=["c1"])
        self.assertEqual("", RenameEvidence("base..head", impure).class_renamed("services.x.Old", "services.x.New"))

    def test_the_package_of_a_source_is_the_one_its_clause_declares_so_a_class_of_another_package_is_not_found(self) -> None:
        history = InMemoryHistory({"rev": {"a/src/main/X.scala": scala("services.other", "class X")}})
        self.assertIsNone(source_of(history, "rev", "services.x.X"))
        self.assertEqual("a/src/main/X.scala", source_of(history, "rev", "services.other.X"))


class SplitAwayTest(unittest.TestCase):
    def test_a_file_gaining_two_of_the_members_the_origin_lost_took_over_its_code(self) -> None:
        history = InMemoryHistory(
            {"base": {"o.scala": "def a\ndef b\ndef c\n", "p.scala": "def z\n"},
             "head": {"o.scala": "def c\n", "p.scala": "def z\ndef a\ndef b\n", "q.scala": "def y\n"}})
        evidence = RenameEvidence("base..head", history)
        self.assertEqual(["p.scala"], evidence.split_away("o.scala", "n.scala"))

    def test_no_origin_or_destination_is_no_split(self) -> None:
        self.assertEqual([], RenameEvidence("base..head", InMemoryHistory({})).split_away(None, "n.scala"))


class PackageRenameTest(unittest.TestCase):
    def test_every_source_git_renames_out_of_a_package_landing_in_the_new_one_is_a_package_rename(self) -> None:
        files = {"base": {"a/src/main/A.scala": scala("services.old", "class A"),
                          "test/resources/coupling-layers.tsv": LAYERS},
                 "head": {"b/src/main/A.scala": scala("services.new", "class A"),
                          "test/resources/coupling-layers.tsv": LAYERS}}
        history = InMemoryHistory(files, {"-M -C base head": "R100\ta/src/main/A.scala\tb/src/main/A.scala\n"})
        evidence = RenameEvidence("base..head", history)
        self.assertEqual("git renames its sources", evidence.package_renamed("services.old", "services.new"))
        self.assertEqual("", evidence.package_renamed("services.old", "services.elsewhere"))


class CreditTest(unittest.TestCase):
    def test_a_frozen_class_row_carries_over_to_the_renamed_class_at_or_below_its_value(self) -> None:
        history = InMemoryHistory(
            {"base": {"a/src/main/Old.scala": scala("services.x", "final class Old")},
             "head": {"a/src/main/New.scala": scala("services.x", "final class New")}},
            {"-M -C base head": "R100\ta/src/main/Old.scala\ta/src/main/New.scala\n"})
        credited, notes, refused = rename_credit("fanout", {"services.x.Old": 12}, {"services.x.New": 11},
                                                 RenameEvidence("base..head", history))
        self.assertEqual(({"services.x.New": "services.x.Old"}, 1, []), (credited, len(notes), refused))
        _, _, past = rename_credit("fanout", {"services.x.Old": 12}, {"services.x.New": 13},
                                   RenameEvidence("base..head", history))
        self.assertEqual(1, len(past))


class MembersTest(unittest.TestCase):
    def test_the_declared_names_of_a_source(self) -> None:
        self.assertEqual({"A", "b", "C"}, members("class A { def b = 1 }\nval C = 2"))


if __name__ == "__main__":
    unittest.main()
