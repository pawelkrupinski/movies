#!/usr/bin/env python3
"""convergence_publish_pin.findings_verdict: what a recording's served-corpus findings make the pin say and decide."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "lib"))
import convergence_publish_pin as pin  # noqa: E402

SERVED = "/d/pl-served-served.txt"


class FindingsVerdictTest(unittest.TestCase):
    def test_no_served_file_refuses_without_an_alert(self) -> None:
        alerts, refusal = pin.findings_verdict("pl", "9", "/d", ["/d/pl-served-other.txt"], ["x\n"])
        self.assertEqual([], alerts)
        self.assertIn("no served-corpus findings in recording 9's verify diagnostics (/d)", refusal or "")

    def test_a_served_file_with_only_its_run_header_passes(self) -> None:
        self.assertEqual(([], None), pin.findings_verdict("pl", "9", "/d", [SERVED], ["# corpus-run 9\n\n"]))

    def test_findings_alert_with_the_first_twelve_and_refuse_with_an_empty_reason(self) -> None:
        text = "# corpus-run 9\n" + "".join(f"a\tb\tc{n}\n" for n in range(15))
        alerts, refusal = pin.findings_verdict("pl", "9", "/d", [SERVED], [text])
        self.assertEqual("", refusal)
        self.assertIn("verify found 15 served-corpus finding(s)", alerts[0])
        self.assertEqual(13, len(alerts))


if __name__ == "__main__":
    unittest.main()
