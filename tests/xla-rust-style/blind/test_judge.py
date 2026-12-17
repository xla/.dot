"""Synthetic cases exercise the judge mechanics without real condition labels."""

import csv
import subprocess
import sys
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory


class Blinding(unittest.TestCase):
    def setUp(self):
        tmp = TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.work = Path(tmp.name)

        for i in range(1, 4):
            path = self.work / "items" / str(i)
            path.mkdir(parents=True)
            (path / "task.md").write_text("Tidy the imports for this example")
            (path / "A").write_text("alpha")
            (path / "B").write_text("beta")
        (self.work / "example.csv").write_text(
            "pair_id,skill_side,stratum,repeat,case\n"
            "1,A,sample,1,layout\n2,B,sample,2,layout\n3,B,sample,3,layout\n"
        )

    def command(self, mode, lines="", ok=True):
        script = Path(__file__).resolve().with_name("judge.py")
        path = "example.csv" if mode == "reveal" else "items"
        proc = subprocess.run(
            [sys.executable, str(script), mode, path],
            input=lines,
            text=True,
            check=False,
            cwd=self.work,
            capture_output=True,
        )
        self.assertEqual(proc.returncode == 0, ok, proc.stderr)
        return proc.stdout

    def test_sealing_and_reveal(self):
        self.command("reveal", ok=False)
        self.assertEqual(self.command("pending"), self.command("pending"))
        self.command("score", "1 1010 1000 entry-A\n")
        self.command("score", "1 0000 0001 repeated", ok=False)
        self.command("seal", ok=False)
        self.command("score", "2 1111 1110 entry-B\n3 1001 0011 entry-C")
        self.command("seal")
        self.command("score", "2 0000 0010 changed", ok=False)
        self.command("reveal")
        with (self.work / "decoded.csv").open() as f:
            decoded = list(csv.DictReader(f))
        self.assertEqual([r["outcome"] for r in decoded], ["skill", "control", "tie"])
        self.assertEqual(decoded[1]["skill"], "1110")
        self.assertEqual(decoded[1]["repeat"], "2")
        with (self.work / "judgments.tsv").open("a") as f:
            f.write("\n")
        self.command("reveal", ok=False)

    def test_changed_input_cannot_be_sealed(self):
        self.command("score", "1 1111 0001 a\n2 0111 1111 b\n3 0010 0110 c")
        (self.work / "items/2/A").write_text("post hoc change")
        self.command("seal", ok=False)


if __name__ == "__main__":
    unittest.main()
