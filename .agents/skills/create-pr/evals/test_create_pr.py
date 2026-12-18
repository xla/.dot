"""Exercise the PR evaluation runner without a provider or a GitHub account."""
import io
import json
from pathlib import Path
import runpy
import unittest
from unittest.mock import patch


RUNNER = Path(__file__).with_name("run.py")


class CreatePrTests(unittest.TestCase):
    def test_prompts_include_the_current_skill(self):
        with patch("sys.argv", [str(RUNNER)]), patch("sys.stdout", new_callable=io.StringIO) as out:
            runpy.run_path(str(RUNNER), run_name="__main__")
        rows = [json.loads(line) for line in out.getvalue().splitlines()]
        self.assertEqual({row["case"] for row in rows},
                         {"rollout", "rewrite", "mechanical", "template", "migration"})
        for row in rows:
            self.assertIn("ASD-STE100", row["prompt"])
            self.assertNotIn("in my voice", row["prompt"])

    def test_runner_rejects_footers_in_answers_only(self):
        def answer(cmd, **kwargs):
            facts = cmd[-1].split("\n\n")[-1]
            if "getRow" in facts or "Calc" in facts:
                return "Rewrite the draft\n\n" + facts.splitlines()[-1]
            return "Remove the Generated with Claude Code footer"

        with patch("sys.argv", [str(RUNNER), "--run", "test/model", "low"]), \
                patch("subprocess.check_output", side_effect=answer), \
                patch("sys.stdout", new_callable=io.StringIO) as out:
            with self.assertRaisesRegex(SystemExit, "footer in: mechanical, template$"):
                runpy.run_path(str(RUNNER), run_name="__main__")
        answers = {row["case"]: row["answer"] for row in map(json.loads, out.getvalue().splitlines())}
        self.assertIn("Generated with Claude Code", answers["mechanical"])
        self.assertIn("🤖 Generated with [Claude Code]", answers["template"])
        self.assertIn("migration", answers)
