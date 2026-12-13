"""Negative controls for the PR smoke gate."""

import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import builtin_oracles as runner


class GateTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name)
        (self.root / "targets").mkdir()
        (self.root / "targets/control.roc").write_text("app [target] {}")
        self.row = "control targets/control.roc ff\n"
        self.inventory = self.root / "inventory.txt"
        self.inventory.write_text(self.row)
        self.report = {
            "format": "roc-star-quality/2", "target": "control", "command": "check",
            "outcome": "passed",
            "examples": [{
                "name": "boundary", "outcome": "passed", "metric_valid": True,
                "trace_rules_passed": True, "observations": [{"complete": True}],
            }],
            "goals": {
                "status": "reached", "required": True, "declared": 2,
                "inventory": [{"name": "boundary", "reached": True},
                              {"name": "mutant:truncated", "reached": True}],
            },
        }

    def test_control(self):
        self.assertEqual(list(runner.inventory(self.root)), ["control"])
        runner.validate(self.report, "control", "check")

    def test_missing_or_duplicate_target(self):
        for rows in ["", self.row * 2]:
            self.inventory.write_text(rows)
            with self.assertRaises(ValueError):
                runner.inventory(self.root)

    def test_unavailable_or_invalid_archive(self):
        with patch.object(runner, "ROOT", self.root), patch.object(runner, "CACHE", self.root):
            with self.assertRaises(FileNotFoundError):
                runner.dependencies()
            vendor = self.root / "vendor"
            vendor.mkdir()
            (vendor / (runner.PACKAGES[0][2] + ".tar.zst")).write_bytes(b"wrong bytes")
            with self.assertRaisesRegex(ValueError, "SHA-256"):
                runner.dependencies()

    def test_empty_examples(self):
        self.report["examples"] = []
        with self.assertRaises(ValueError):
            runner.validate(self.report, "control", "check")

    def test_invalid_observations(self):
        for key, value in [("metric_valid", False), ("trace_rules_passed", False),
                           ("outcome", "rejected"), ("observations", []),
                           ("observations", [{"complete": False}])]:
            with self.subTest(key=key), patch.dict(self.report["examples"][0], {key: value}):
                with self.assertRaises(ValueError):
                    runner.validate(self.report, "control", "check")

    def test_unreached_goal_or_absent_mutation_check(self):
        goals = self.report["goals"]
        for change in [{"status": "unreached"}, {"required": False},
                       {"inventory": goals["inventory"][:1], "declared": 1}]:
            with patch.dict(goals, change), self.assertRaises(ValueError):
                runner.validate(self.report, "control", "check")


if __name__ == "__main__":
    unittest.main()
