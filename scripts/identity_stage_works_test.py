#!/usr/bin/env python3
"""scripts/identity-stage-works.py: Wikidata's rows read into works, and each work's search name and names written."""
import importlib.machinery
import importlib.util
import os
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))


def load():
    path = os.path.join(HERE, "identity-stage-works.py")
    loader = importlib.machinery.SourceFileLoader("identity_stage_works", path)
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


def row(work, name, lang, kind):
    return {"work": {"value": f"http://www.wikidata.org/entity/{work}"}, "name": {"value": name},
            "lang": {"value": lang}, "kind": {"value": kind}}


ROWS = [row("Q10", "Swan  Lake", "en", "label"), row("Q10", "Jezioro łabędzie", "pl", "label"),
        row("Q10", "Swan Lake (ballet)", "en", "alias"), row("Q2", "  ", "en", "label"), row("Q2", "Giselle", "fr", "label")]


class IdentityStageWorksTest(unittest.TestCase):
    def test_rows_are_read_into_names_by_language_and_labels(self):
        works, labels = load().works_and_labels(ROWS)
        self.assertEqual({"Q10": {"en": {"Swan Lake", "Swan Lake (ballet)"}, "pl": {"Jezioro łabędzie"}}, "Q2": {"fr": {"Giselle"}}}, works)
        self.assertEqual({"Q10": {"en": "Swan Lake", "pl": "Jezioro łabędzie"}, "Q2": {"fr": "Giselle"}}, labels)

    def test_a_work_is_named_by_its_english_label_else_its_first_labelled_language_else_its_first_name(self):
        lines = load().work_lines(*load().works_and_labels(ROWS))
        self.assertEqual(["Q2\tGiselle\tGiselle", "Q10\tSwan Lake\tJezioro łabędzie|Swan Lake|Swan Lake (ballet)"], lines)


if __name__ == "__main__":
    unittest.main()
