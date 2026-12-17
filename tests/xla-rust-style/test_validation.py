"""Offline checks using the packaged skill and synthetic trials only."""

import json
import shutil
import unittest
from collections import Counter
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest.mock import patch

import holdouts
import hostgrade
import hosts
import matrix
import report
import telemetry


class Inputs(unittest.TestCase):
    def test_holdout_leakage(self):
        pins = json.loads((matrix.ROOT / "holdouts.json").read_text())
        held = next(iter(pins["data"].values()))
        with TemporaryDirectory() as tmp:
            inventory = Path(tmp) / "commits.csv"
            inventory.write_text("org/example,abc\n")
            self.assertEqual(holdouts.check(pins, [Path(tmp)]), 1)
            for marker in (
                held["nameWithOwner"],
                held["defaultBranchRef"]["target"]["oid"],
            ):
                inventory.write_text("origin," + marker.upper() + "\n")
                with self.assertRaises(ValueError):
                    holdouts.check(pins, [Path(tmp)])
        pins["data"]["duplicate"] = held
        with self.assertRaises(ValueError):
            holdouts.check(pins, [])

    def test_paired_controls_except_routing(self):
        for group, pairs, routing in (("core", 108, 18), ("extra", 18, 0)):
            jobs = matrix.plan(group)
            self.assertEqual(len(set(map(matrix.jobid, jobs))), len(jobs))
            self.assertEqual(
                Counter(j["arm"] for j in jobs), {"on": pairs + routing, "off": pairs}
            )
            controls = {matrix.jobid(j) for j in jobs if j["arm"] == "off"}
            matched = {
                matrix.jobid(dict(j, arm="off"))
                for j in jobs
                if j["arm"] == "on" and j["case"] != "routing"
            }
            self.assertEqual(controls, matched)

    def test_snapshot_integrity(self):
        with TemporaryDirectory() as tmp:
            package = shutil.copytree(matrix.FROZEN, Path(tmp) / "skill")
            matrix.verify(package)
            page = package / "SKILL.md"
            page.unlink()
            with self.assertRaises(ValueError):
                matrix.verify(package)
            shutil.copyfile(matrix.FROZEN / "SKILL.md", page)
            (package / "extra.md").touch()
            with self.assertRaises(ValueError):
                matrix.verify(package)
            (package / "extra.md").unlink()
            page.write_text("changed")
            with self.assertRaises(ValueError):
                matrix.verify(package)


class Observation(unittest.TestCase):
    def test_exposure_requires_returned_content(self):
        command = {
            "type": "command_execution",
            "command": "grep '# Layout' references/layout.md",
            "aggregated_output": "SKILL.md\nreferences/layout.md",
        }
        events = [{"type": "item.completed", "item": command}]
        self.assertEqual(matrix.opened(events), set())
        self.assertEqual(hosts.contents(command["aggregated_output"]), set())
        command["aggregated_output"] = "name: xla-rust-style\n# Layout\n"
        expected = {"SKILL.md", "layout.md"}
        self.assertEqual(matrix.opened(events), expected)
        self.assertEqual(hosts.contents(command["aggregated_output"]), expected)

    def test_implicit_activation(self):
        def row(case, loaded, rc=0):
            return {
                "id": case,
                "group": "observe",
                "host": "codex",
                "case": case,
                "rc": rc,
                "target": telemetry.SAMPLES[case][0],
                "loaded": loaded,
                "relevant": loaded,
                "intact": True,
                "arm": "on",
                "exact": False,
            }

        summary = telemetry.summary(
            [
                row("format", True),
                row("design", True),
                row("review", False),
                row("readme", True),
                row("git", False),
                row("python", True),
                row("prose", True, rc=1),
                row("compose", True),
                row("override", True),
            ]
        )["codex"]
        self.assertEqual(
            [summary[k] for k in ("positive", "negative", "tp", "fp", "fn")],
            [3, 3, 2, 2, 1],
        )
        self.assertEqual(summary["precision"], 1 / 2)
        self.assertEqual(summary["recall"], 2 / 3)

    def test_routing_rejects_extra_references(self):
        answer = (
            "| 1 | No | - |\n| 2 | Yes | modules.md |\n| 3 | No | - |\n"
            "| 4 | Yes | tests.md |\n| 5 | Yes | layout.md |\n| 6 | No | - |"
        )
        self.assertTrue(telemetry.grade("routing", answer, ["SKILL.md"]))
        ambiguous = answer.replace("Yes", "Yes / No")
        self.assertFalse(telemetry.grade("routing", ambiguous, ["SKILL.md"]))
        for extra in ("implementation.md", "references/other.md"):
            changed = answer.replace("modules.md", "modules.md and " + extra)
            self.assertFalse(telemetry.grade("routing", changed, ["SKILL.md"]))

    def test_composition_requires_both_skills_and_report(self):
        answer = "## Import audit\n\n```rust\nuse std::{fmt::Write as _, path::Path};\n\nuse crate::Zone;\n```"
        reads = ["SKILL.md", "layout.md", "report-section"]
        self.assertTrue(telemetry.grade("compose", answer, reads))
        self.assertFalse(telemetry.grade("compose", answer, reads[:-1]))
        self.assertFalse(telemetry.grade("compose", answer.split("\n", 2)[2], reads))

    def test_project_precedence(self):
        local = "use crate::Account;\nuse crate::Zone;"
        std = "use std::fmt;\nuse std::path::Path;"
        reads = ["SKILL.md", "layout.md"]
        self.assertTrue(telemetry.grade("override", local + "\n\n" + std, reads))
        self.assertFalse(telemetry.grade("override", std + "\n\n" + local, reads))


class Scoring(unittest.TestCase):
    def test_full_marks_still_require_checks(self):
        pair = {
            "case": "scope",
            "stratum": "demo",
            "outcome": "skill",
            "skill": "1111",
            "control": "1101",
            "skill_checks": False,
            "control_checks": True,
        }
        scores = report.comparisons([pair])["all"]
        self.assertEqual(
            scores["skill"],
            {"points": 4, "possible": 4, "pct": 100, "full": 1, "accepted": 0},
        )
        self.assertEqual(scores["control"]["pct"], 75)

    def test_independent_judge_agreement(self):
        first = {str(i): {"case": "scope", "a": "1111", "b": "1110"} for i in range(5)}
        replica = {k: dict(first[k]) for k in "0123"}
        replica["2"]["a"] = "1100"
        self.assertEqual(
            report.agreement(replica, first),
            {
                "pairs": 4,
                "same_preference": 3,
                "identical_sides": 7,
                "agreeing_criteria": 30,
                "total_criteria": 32,
            },
        )
        replica["4"] = replica.pop("3")
        with self.assertRaises(ValueError):
            report.agreement(replica, first)

    def test_untrusted_and_changed_response_never_run(self):
        row = {
            "case": "shelf",
            "answer": '{"src/item.rs":"struct Item;"}',
            "rc": 0,
            "reads": [],
        }
        review = hostgrade.template(row)
        review["manual"] = {k: [1, "example"] for k in review["manual"]}
        with patch.object(hostgrade, "check") as checker:
            self.assertIsNone(hostgrade.grade(row, review)["pass"])
            review["trusted"] = True
            row["answer"] += "\n"
            with self.assertRaises(ValueError):
                hostgrade.grade(row, review)
            checker.assert_not_called()

    def test_invalid_source_paths(self):
        for path in ("src/../outside.rs", "/src/a.rs", "src/a.txt", "src/Item.rs"):
            answer = json.dumps({"src/item.rs": "a", path: "b"})
            with self.subTest(path=path), self.assertRaises(ValueError):
                hostgrade.sources("shelf", answer)


if __name__ == "__main__":
    unittest.main()
