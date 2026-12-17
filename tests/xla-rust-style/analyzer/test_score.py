"""Test the review gate using only disposable fixture files."""
from contextlib import redirect_stderr, redirect_stdout
from io import StringIO
import json
from pathlib import Path
import shutil
import sys
from tempfile import TemporaryDirectory
from unittest import TestCase, mock

import score


class Staging(TestCase):
    def setUp(self):
        tmp = TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.job = self.root / "runs/core/scope.test.high.1.off"
        self.fixture = self.job / "fixture"
        self.fixture.mkdir(parents=True)
        score.put(self.fixture / ".git", score.git_template())

    def stage_scope(self):
        shutil.copytree(score.SKILL / "evals/scope/src", self.fixture / "src")

    def test_copied_skill_must_match_exactly(self):
        self.stage_scope()
        skill = self.fixture / ".agents/skills/xla-rust-style"
        skill.mkdir(parents=True)
        shutil.copyfile(score.SKILL / "SKILL.md", skill / "SKILL.md")
        shutil.copytree(score.SKILL / "references", skill / "references")
        before, after = score.inputs(self.fixture, "scope", "on")
        self.assertEqual(before, after)
        with self.assertRaisesRegex(ValueError, "skill files"):
            score.inputs(self.fixture, "scope", "off")
        (skill / "SKILL.md").write_text("changed")
        with self.assertRaisesRegex(ValueError, "skill files"):
            score.inputs(self.fixture, "scope", "on")

    def test_unexpected_agent_file_is_rejected(self):
        self.stage_scope()
        (self.fixture / ".agents").mkdir()
        (self.fixture / ".agents/other").write_bytes(b"")
        with self.assertRaisesRegex(ValueError, "skill files"):
            score.inputs(self.fixture, "scope", "off")

    def test_git_metadata_is_verified(self):
        self.stage_scope()
        (self.fixture / ".git/HEAD").write_text("changed")
        with self.assertRaisesRegex(ValueError, "Git administration"):
            score.inputs(self.fixture, "scope", "off")

    def test_symlink_rejected(self):
        self.stage_scope()
        (self.fixture / "src/other.rs").symlink_to("bounds.rs")
        with self.assertRaisesRegex(ValueError, "unsupported link"):
            score.inputs(self.fixture, "scope", "off")

    def test_only_restore_omitted_task_in_memory(self):
        source = score.EXTRA / "cases/ledger/starter"
        shutil.copytree(source, self.fixture, dirs_exist_ok=True)
        task = self.fixture / "task.md"
        task.unlink()
        (self.fixture / "target").mkdir()
        (self.fixture / "target/program").write_bytes(b"ignored")
        (self.fixture / "Cargo.lock").write_bytes(b"ignored")
        before, after = score.inputs(self.fixture, "ledger", "off")
        self.assertEqual(before, after)
        self.assertFalse(task.exists())
        self.assertEqual(after["task.md"], (source / "task.md").read_bytes())
        task.write_text("injected")
        with self.assertRaisesRegex(ValueError, "unexpected task"):
            score.inputs(self.fixture, "ledger", "off")

    def test_stale_review_never_runs_code(self):
        self.stage_scope()
        row = dict(case="scope", model="test", effort="high", repeat=1, arm="off", rc=0)
        (self.job / "result.json").write_text(json.dumps(row))
        output = self.root / "trials.jsonl"
        args = ["score.py", "--runs", str(self.root / "runs"), "--binary", sys.executable,
                "--out", str(output)]
        with mock.patch.object(score, "check_one") as execute, redirect_stdout(StringIO()):
            with mock.patch.object(sys, "argv", args):
                score.main()
            execute.assert_not_called()
            self.assertEqual(output.read_bytes(), b"")
            manifest, = (self.root / "ast-score").glob("*.json")
            args.extend(["--reviewed", manifest.stem])
            (self.fixture / "src/lib.rs").write_text("mod changed;")
            with mock.patch.object(sys, "argv", args), redirect_stderr(StringIO()):
                with self.assertRaises(SystemExit):
                    score.main()
                manifest.write_bytes(b"{}")
                with self.assertRaises(SystemExit):
                    score.main()
            execute.assert_not_called()
