"""Stage fresh opaque generalisation trials, or verify and decode one or more sealed pair batches."""

import argparse
import csv
import json
import secrets
import shutil
import subprocess
import sys
from pathlib import Path

from matrix import ROOT, jobid, plan


def novel(runs, stage):
    stage.mkdir(parents=True)
    with (runs / "novel-key.csv").open("x", newline="") as out:
        w = csv.writer(out, lineterminator="\n")
        w.writerow(["id", "trial"])
        for j in plan("extra"):
            trial = jobid(j)
            path = runs / "extra" / trial
            if json.loads((path / "result.json").read_text())["rc"]:
                raise ValueError("failed trial " + trial)
            d = stage / (j["case"] + "-" + secrets.token_hex(5))
            d.mkdir()
            w.writerow([d.name, trial])
            for s in (path / "fixture").rglob("*"):
                r = s.relative_to(path / "fixture")
                if set(r.parts) & {".git", ".agents", "target"} or s.suffix not in {
                    ".rs",
                    ".toml",
                }:
                    continue
                if s.is_symlink():
                    raise ValueError("symlink in submission")
                (d / r).parent.mkdir(exist_ok=True, parents=True)
                shutil.copyfile(s, d / r)
            shutil.copyfile(
                ROOT / "generalisation/cases" / j["case"] / "starter/task.md",
                d / "task.md",
            )


def decode(key, judges, dest):
    with key.open(newline="") as f:
        items = list(csv.DictReader(f))
    rows = []
    if len(items) != 108:
        raise ValueError("expected 108 key rows")
    for judge in judges:
        with (judge / "judgments.tsv").open(newline="") as f:
            known = {r["pair_id"]: r["case"] for r in csv.DictReader(f, delimiter="\t")}
        subset = [r for r in items if r["pair_id"] in known]
        if any(known[r["pair_id"]] != r["case"] for r in subset):
            raise ValueError("case mismatch")
        batch = key.parent / ("key-" + secrets.token_hex(5) + ".csv")
        with batch.open("x", newline="") as f:
            w = csv.DictWriter(f, fieldnames=list(items[0]))
            w.writeheader()
            w.writerows(subset)
        subprocess.run(
            [
                sys.executable,
                "-B",
                str(ROOT / "blind/judge.py"),
                "reveal",
                str(batch.resolve()),
            ],
            cwd=judge,
            check=True,
        )
        with (judge / "decoded.csv").open(newline="") as f:
            rows.extend(csv.DictReader(f))
    expected = {
        (j["case"], j["model"] + "-" + j["effort"], str(j["repeat"]))
        for j in plan("core")
        if j["arm"] == "off"
    }
    if (
        len(rows) != 108
        or {(r["case"], r["stratum"], r["repeat"]) for r in rows} != expected
        or len({r["pair_id"] for r in rows}) != 108
    ):
        raise ValueError("missing or duplicate matched trial")
    published = dest.with_name("key.csv")
    if key.resolve() != published.resolve():
        shutil.copyfile(key, published)
    with dest.open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
        w.writeheader()
        w.writerows(rows)


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest="mode", required=True)
    a = sub.add_parser("novel")
    a.add_argument("runs", type=Path)
    a.add_argument("stage", type=Path)
    a = sub.add_parser("decode")
    a.add_argument("key", type=Path)
    a.add_argument("out", type=Path)
    a.add_argument("judges", nargs="+", type=Path)
    x = p.parse_args()
    if x.mode == "novel":
        novel(x.runs, x.stage)
    else:
        decode(x.key, x.judges, x.out)
