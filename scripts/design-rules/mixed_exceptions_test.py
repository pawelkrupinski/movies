#!/usr/bin/env python3
"""mixed_exceptions.py's tests: an exception row at its key's measure passes; a rise past its limit, a fall below it and a key
no longer measured are refused; a row's date, specific why and shape are linted; a row added or loosened needs `Design:`."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(os.path.dirname(HERE), "lib")]
from harness.cli_harness import ScratchRepositoryCase  # noqa: E402

TOOL = os.path.join(HERE, "mixed_exceptions.py")
TABLE = "test/resources/scala-mixed-exceptions.tsv"
METHOD = "worker/a/B.scala:B.run"
CLONES = "scrapers/a/B.scala|scrapers/a/C.scala"
WHY = "retry loop: each attempt's own outcome decides the next wait, the IO and its answer are one step"


def rows(*extra: str) -> str:
    return "\n".join(["# the measure's rows", "limit\tcognitive\t15", *extra]) + "\n"


class MixedExceptionsTest(ScratchRepositoryCase):
    def setUp(self) -> None:
        super().setUp()
        self.base = self.commit({TABLE: "# none\n"}, "base")

    def check(self, current: str, rng: str = "") -> "tuple[int, str]":
        path = os.path.join(self.dir.name, "current.tsv")
        with open(path, "w") as f:
            f.write(current)
        done = self.run_python(TOOL, "check", "--current", path, *(["--range", rng] if rng else []))
        return done.returncode, done.stdout + done.stderr

    def except_(self, kind: str = "mixed", added: str = "2026-12-09", why: str = WHY, limit: str = "4",
                message: str = "keep\n\nDesign: a retry loop", key: str = METHOD) -> str:
        return self.commit({TABLE: f"# exceptions\n{kind}\t{key}\t{added}\t{why}\t{limit}\n"}, message)

    def fails(self, current: str, *said: str) -> None:
        rc, out = self.check(current)
        self.assertEqual(1, rc, out)
        for s in said:
            self.assertIn(s, out)

    def test_a_row_at_its_measure_passes_for_either_kind(self) -> None:
        self.except_()
        rc, out = self.check(rows(f"mixed\t{METHOD}\t4"))
        self.assertEqual(0, rc, out)
        self.assertIn("scala exceptions: 1 kept", out)
        self.except_(kind="clock-reads", limit="2")
        self.assertEqual(0, self.check(rows(f"clock-reads\t{METHOD}\t2"))[0])

    def test_repeat_reads_and_a_clone_group_are_kinds_too(self) -> None:
        self.except_(kind="repeat-reads", limit="2")
        self.assertEqual(0, self.check(rows(f"repeat-reads\t{METHOD}\t2"))[0])
        self.except_(kind="copies", key=CLONES, limit="2", why="constructor header: the clone is the 5-line header every origin client shares")
        self.assertEqual(0, self.check(rows(f"copies\t{CLONES}\t2"))[0])
        self.fails(rows(f"copies\t{CLONES}\t3"), "past its exemption's limit 2")

    def test_a_test_clone_file_is_a_kind_too(self) -> None:
        one = "common/src/test/scala/ASpec.scala"
        self.except_(kind="test-clone-lines", key=one, limit="2", why="scenario table: each test states its own input rows, the clone is that literal layout")
        self.assertEqual(0, self.check(rows(f"test-clone-lines\t{one}\t2"))[0])
        self.fails(rows(f"test-clone-lines\t{one}\t3"), "past its exemption's limit 2")
        self.except_(kind="test-clone-lines", key="common/src/test/scala/B.scala|common/src/test/scala/A.scala", limit="2")
        self.fails(rows("test-clone-lines\tcommon/src/test/scala/B.scala|common/src/test/scala/A.scala\t2"), "not `<mixed|clock-reads|repeat-reads|")

    def test_a_value_class_lambda_is_keyed_by_its_line(self) -> None:
        line = "common/src/test/scala/models/IdsSpec.scala:21"
        self.except_(kind="value-class-lambda", key=line, limit="1",
                     why="boxing regression spec: the lambda unwraps a value class on purpose, the shape that once threw")
        self.assertEqual(0, self.check(rows(f"value-class-lambda\t{line}\t1"))[0])
        self.except_(kind="value-class-lambda", key="common/src/test/scala/models/IdsSpec.scala", limit="1")
        self.fails(rows("value-class-lambda\tcommon/src/test/scala/models/IdsSpec.scala\t1"), "not `<mixed|clock-reads|repeat-reads|")

    def test_a_safety_kind_is_held_too_a_partial_call_keyed_by_its_source(self) -> None:
        source = "common/a/Codec.scala"
        self.except_(kind="partial-call", key=source, limit="3", why="BSON wire codec: the driver hands absent fields over as null, read at this edge")
        self.assertEqual(0, self.check(rows(f"partial-call\t{source}\t3"))[0])
        self.fails(rows(f"partial-call\t{source}\t4"), "past its exemption's limit 3")
        self.except_(kind="partial-call", key=METHOD, limit="3")
        self.fails(rows(f"partial-call\t{METHOD}\t3"), "not `<mixed|clock-reads|repeat-reads|")
        self.except_(kind="string-id", key=source, limit="2", why="BSON wire codec: the driver's documents carry their ids as plain strings")
        self.assertEqual(0, self.check(rows(f"string-id\t{source}\t2"))[0])
        self.fails(rows(f"string-id\t{source}\t3"), "past its exemption's limit 2")
        self.except_(kind="private-transport", key=source, limit="1", why="TLS probe: dials the host itself to read its certificate chain, no fetch")
        self.assertEqual(0, self.check(rows(f"private-transport\t{source}\t1"))[0])
        self.fails(rows(f"private-transport\t{source}\t2"), "past its exemption's limit 1")
        self.except_(kind="swallowed-error", limit="1")
        self.assertEqual(0, self.check(rows(f"swallowed-error\t{METHOD}\t1"))[0])

    def test_hand_json_is_held_only_for_the_json_ld_flattening(self) -> None:
        """THE ONE HAND-JSON EXCEPTION (the owner, 2026-12-14): the JSON-LD flattening, a `hand-json <path>` row held to its
        limit like any other; a row for any other source is refused, whatever its why or trailer."""
        flattening = "common/src/main/scala/tools/JsonLdNodes.scala"
        why = "JSON-LD flattening: a block may be one node, an array or a @graph wrapper, no fixed schema to decode into"
        self.except_(kind="hand-json", key=flattening, limit="5", why=why)
        self.assertEqual(0, self.check(rows(f"hand-json\t{flattening}\t5"))[0])
        self.fails(rows(f"hand-json\t{flattening}\t6"), "past its exemption's limit 5")
        other = "scrapers/src/main/scala/services/cinemas/uk/VistaParser.scala"
        self.except_(kind="hand-json", key=other, limit="50", why=why)
        self.fails(rows(f"hand-json\t{other}\t50"), "hand-json", other, "only")

    def test_hand_json_is_held_for_the_tmdb_store_conversion_too_and_no_other_source(self) -> None:
        """THE SECOND HAND-JSON EXCEPTION (the owner, 2026-12-14): TmdbStore's arbitrary JSON tree to BSON, whose stored format
        stays stable; a row for it is accepted and held to its limit, while any other source is still refused."""
        store = "worker/src/main/scala/services/tmdb/TmdbStore.scala"
        why = "TMDB store: bsonOf converts an arbitrary JSON tree to BSON for storage, the stored format kept stable"
        self.except_(kind="hand-json", key=store, limit="5", why=why)
        self.assertEqual(0, self.check(rows(f"hand-json\t{store}\t5"))[0])
        self.fails(rows(f"hand-json\t{store}\t6"), "past its exemption's limit 5")
        other = "worker/src/main/scala/services/tmdb/TmdbWire.scala"
        self.except_(kind="hand-json", key=other, limit="1", why=why)
        self.fails(rows(f"hand-json\t{other}\t1"), "hand-json", other, "only")

    def test_a_family_kept_on_purpose_is_keyed_by_its_roots_name(self) -> None:
        """CLAUDE.md, "A family of implementations is reviewed as one" (2026-12-14): a family row is keyed by its root's FQN, held
        to its score; a path for a key is refused."""
        why = "pipeline port: its members are the stages it sequences, each a distinct reading of one listing"
        self.except_(kind="family", key="services.identity.AnswerSource", limit="103", why=why)
        self.assertEqual(0, self.check(rows("family\tservices.identity.AnswerSource\t103"))[0])
        self.fails(rows("family\tservices.identity.AnswerSource\t104"), "past its exemption's limit 103")
        self.except_(kind="family", key="worker/a/B.scala:B", limit="12", why=why)
        self.fails(rows("family\tworker/a/B.scala:B\t12"), "family<TAB><root FQN>")

    def test_an_unknown_kind_and_an_unsorted_or_single_clone_key_are_refused(self) -> None:
        self.except_(kind="lines")
        self.fails(rows(f"mixed\t{METHOD}\t4"), "not a mixed / clock-reads / repeat-reads / construction-io / copies / test-clone-lines / swallowed-error")
        self.except_(kind="copies", key="scrapers/a/C.scala|scrapers/a/B.scala", limit="2")
        self.fails(rows(f"copies\t{CLONES}\t2"), "not `<mixed|clock-reads|repeat-reads|")
        self.except_(kind="copies", key="scrapers/a/B.scala", limit="2")
        self.fails(rows(f"copies\t{CLONES}\t2"), "not `<mixed|clock-reads|repeat-reads|")

    def test_a_rise_a_fall_and_a_key_gone_are_refused(self) -> None:
        self.except_()
        self.fails(rows(f"mixed\t{METHOD}\t5"), "past its exemption's limit 4")
        self.fails(rows(f"mixed\t{METHOD}\t3"), "lower the limit to it")
        self.fails(rows(), "within its rule now (or gone)")

    def test_a_row_without_a_date_a_specific_why_or_its_shape_fails(self) -> None:
        self.except_(added="today")
        self.fails(rows(f"mixed\t{METHOD}\t4"), "is no YYYY-MM-DD date")
        self.except_(why="retry loop: needed")
        self.fails(rows(f"mixed\t{METHOD}\t4"), "too short")
        self.commit({TABLE: f"mixed\t{METHOD}\t2026-12-09\t{WHY}\n"}, "no limit")
        self.fails(rows(f"mixed\t{METHOD}\t4"), "not `<mixed|clock-reads|repeat-reads|")
        self.except_(kind="cognitive")
        self.fails(rows(f"mixed\t{METHOD}\t4"), "not a mixed / clock-reads / repeat-reads / construction-io / copies / test-clone-lines / swallowed-error")

    def test_a_row_added_or_loosened_needs_the_design_trailer(self) -> None:
        head = self.except_(message="keep\n\nComplexity: not this one")
        rc, out = self.check(rows(f"mixed\t{METHOD}\t4"), f"{self.base}..{head}")
        self.assertEqual(1, rc, out)
        self.assertIn("Design:", out)
        self.commit({TABLE: "# none again\n"}, "strike")
        base = self.except_()
        head = self.except_(limit="5", message="loosen it")
        rc, out = self.check(rows(f"mixed\t{METHOD}\t5"), f"{base}..{head}")
        self.assertEqual(1, rc, out)
        self.assertIn("loosened", out)
        head = self.except_(limit="3", message="a fall needs no trailer")
        self.assertEqual(0, self.check(rows(f"mixed\t{METHOD}\t3"), f"{base}..{head}")[0])


if __name__ == "__main__":
    unittest.main()
