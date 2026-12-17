#!/usr/bin/env python3
"""Verify host fixtures, blind identical submissions and score historical replay."""
import argparse
from collections import Counter
from hashlib import sha256
from itertools import product
import json
from pathlib import Path
import shutil
from statistics import mean
import subprocess
import tempfile

from run import CASES, check, snapshot

SKILL = Path(".agents/skills/xla-rust-style")


def inventory(root):
    if root.is_symlink() or not root.is_dir():
        raise ValueError("Expected a real fixture directory")
    entries = {}
    for p in root.rglob("*"):
        if p.is_symlink() or not (p.is_dir() or p.is_file()):
            raise ValueError("Unexpected link or special file")
        entries[p.relative_to(root)] = (
            "dir" if p.is_dir() else sha256(p.read_bytes()).hexdigest(), p.stat().st_mode & 0o777)
    return entries


def verify(root, frozen, manifest, temp):
    digest = {Path(p): h for h, p in (line.split("  ", 1)
              for line in manifest.read_text().splitlines())}
    if {k: v[0] for k, v in inventory(frozen).items() if v[0] != "dir"} != digest:
        raise ValueError("Frozen package hash mismatch")
    allowed = temp / "injected" / "skills" / SKILL.name
    shutil.copytree(frozen / "references", allowed / "references")
    shutil.copy2(frozen / "SKILL.md", allowed)
    enabled = inventory(temp / "injected")
    subprocess.run(["git", "init", "-q", str(temp / "empty")], check=True, timeout=20)
    metadata = inventory(temp / "empty/.git")
    trials = {}
    for case, repeat, arm in product(CASES, range(1, 4), ("on", "off")):
        folder = root / f"{case}-{repeat}-{arm}"
        fixture = folder / "fixture"
        record = json.loads((folder / "result.json").read_text())
        if (record["case"], record["repeat"], record["arm"], record["rc"]) != (case, repeat, arm, 0):
            raise ValueError("Incomplete or inconsistent host record")
        if fixture.is_symlink() or inventory(fixture / ".git") != metadata:
            raise ValueError("Unexpected Git metadata")
        if arm == "on":
            if inventory(fixture / ".agents") != enabled:
                raise ValueError("Injected skill changed")
        elif (fixture / ".agents").exists() or (fixture / ".agents").is_symlink():
            raise ValueError("Unexpected control skill")
        trials[case, repeat, arm] = fixture
    return trials


def collect(root, frozen, manifest):
    outputs, labels, scores = {}, {}, {}
    with tempfile.TemporaryDirectory() as work:
        temp = Path(work)
        trials = verify(root, frozen, manifest, temp)
        for (case, repeat, arm), fixture in trials.items():
            files = {k: v for k, v in inventory(fixture).items()
                     if k.parts[0] not in (".git", ".agents")}
            summary = sorted((k.as_posix(), v[0]) for k, v in files.items())
            alias = sha256(json.dumps([case, summary]).encode()).hexdigest()[:16]
            labels[case, repeat, arm] = alias
            if alias in scores:
                continue
            # Copy only verified non-host content. Reject unrelated files via check().
            clean = temp / alias
            clean.mkdir()
            for name, (kind, _) in files.items():
                dest = clean / name
                if kind == "dir":
                    dest.mkdir(parents=True, exist_ok=True)
                else:
                    dest.parent.mkdir(parents=True, exist_ok=True)
                    shutil.copyfile(fixture / name, dest)
            scores[alias] = check(case, clean)
            outputs[alias] = {k: (clean / k).read_bytes() for k in snapshot(case)
                              if (clean / k).is_file()}
    return labels, scores, outputs


def aggregate(rows):
    return {
        "n": len(rows),
        "exact": sum(r.get("exact", False) for r in rows),
        "recognized": sum(r["status"] == "pass" for r in rows),
        "review": sum(r["status"] == "review" for r in rows),
        "failed": sum(r["status"] == "fail" for r in rows),
        "manual": dict(Counter(r["manual"] for r in rows)),
        "unrelated_churn": sum(r.get("unrelated_churn") is True for r in rows),
        "mean_changed_line_f1": round(mean(r.get("changed_line_f1", 0) for r in rows), 4),
        "mean_edit_site_iou": round(mean(r.get("edit_site_iou", 0) for r in rows), 4),
    }


def report(labels, scores, assessments):
    rows = []
    for (case, repeat, arm), alias in sorted(labels.items()):
        review = assessments.get(alias, {})
        rows.append(dict(scores[alias], repeat=repeat, arm=arm, variant=alias,
                         manual=review.get("review", "unassessed"),
                         unrelated_churn=review.get("unrelated_churn")))
    summaries = {}
    for case in ("all", *CASES):
        selected = [r for r in rows if case == "all" or r["case"] == case]
        summaries[case] = {arm: aggregate([r for r in selected if r["arm"] == arm])
                           for arm in ("on", "off")}
        summaries[case]["variants"] = sorted({r["variant"] for r in selected})
        summaries[case]["pairs"] = sum(
            labels[c, i, "on"] == labels[c, i, "off"]
            for c in CASES if case == "all" or c == case for i in range(1, 4))
    return dict(
        scope="Static review of matched source excerpts. No compilation or execution.",
        method="Review unique content IDs without arm labels, then join the saved notes to trials.",
        verification={"git_metadata_matches_fresh_init": len(labels),
                      "injected_skill_matches": sum(k[-1] == "on" for k in labels),
                      "control_skill_absent": sum(k[-1] == "off" for k in labels)},
        identical_pairs_key="pairs counts identical on/off submissions within matched repeats.",
        summary=summaries,
        assessments={a: assessments[a] for a in sorted(scores) if a in assessments},
        rows=rows)


def main():
    here = Path(__file__).resolve().parent
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("trials", type=Path)
    ap.add_argument("--skill", type=Path, required=True)
    ap.add_argument("--manifest", type=Path, default=here.parent / "manifest.sha256")
    ap.add_argument("--assessments", type=Path, default=here / "assessments.json")
    ap.add_argument("--blind", action="store_true", help="Emit anonymous static scores only.")
    ap.add_argument("--out", type=Path)
    args = ap.parse_args()
    labels, scores, _ = collect(args.trials, args.skill, args.manifest)
    if args.blind:
        results = {key: scores[key] for key in sorted(scores)}
    else:
        assessments = json.loads(args.assessments.read_text()) if args.assessments.exists() else {}
        results = report(labels, scores, assessments)
    data = json.dumps(results, indent=2) + "\n"
    if args.out:
        args.out.write_text(data)
    else:
        print(data, end="")


if __name__ == "__main__":
    main()
