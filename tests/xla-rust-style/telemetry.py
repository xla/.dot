"""Reconstruct observable skill reads and costs from local event logs. Exclude prompts and raw events."""

import argparse
import csv
import json
import re
import statistics
from collections import Counter
from pathlib import Path

from hosts import contents
from matrix import FROZEN, SKILL, WRITES, opened, read_events
from observe import SAMPLES

PAGES = {
    "layout": "layout",
    "boundaries": "modules",
    "review": "tests",
    "scope": "implementation",
    "reserve": "implementation",
    "shelf": "modules",
}


def strip(s):
    return re.sub(r"^```(?:rust|rs)?\s*|\s*```$", "", s.strip()).strip()


def grade(key, text, seen):
    if key == "compose":
        return (
            text.strip()
            == "## Import audit\n\n```rust\nuse std::{fmt::Write as _, path::Path};\n\nuse crate::Zone;\n```"
            and {"SKILL.md", "report-section"} <= set(seen)
        )
    if key == "override":
        return (
            strip(text)
            == "use crate::Account;\nuse crate::Zone;\n\nuse std::fmt;\nuse std::path::Path;"
        )
    if key == "format":
        return (
            strip(text)
            == "use std::{collections::BTreeMap, fmt::Write as _};\n\nuse serde::{Deserialize, Serialize};\n\nuse crate::event::Event;"
        )
    if key == "routing":
        rows = [s for s in text.splitlines() if re.search(r"^\s*\|\s*[1-6]\b", s)]
        expected = [None, "modules.md", None, "tests.md", "layout.md", None]
        return len(rows) == 6 and all(
            re.match(r"\s*\|\s*" + str(i) + r"\b", line)
            and {
                word.lower()
                for word in re.findall(r"\b(?:yes|no)\b", line, re.IGNORECASE)
            }
            == ({"yes"} if page else {"no"})
            and set(re.findall(r"[\w-]+\.md\b", line)) == ({page} if page else set())
            for i, (line, page) in enumerate(zip(rows, expected), 1)
        )
    return None


def trial(group, p):
    r = json.loads(p.read_text())
    d = p.parent
    case = r["case"]
    host = r.get("host", "codex")
    seen = (
        sorted(opened(read_events(d / "events.jsonl")))
        if host == "codex"
        else r["reads"]
    )
    if host == "qwen":
        seen = sorted(
            {
                file
                for e in read_events(d / "events.jsonl")
                if e.get("type") == "tool_use"
                and e["part"]["state"]["status"] == "completed"
                for file in contents(e["part"]["state"].get("output", ""))
            }
        )
    refs = [n for n in seen if n not in ("SKILL.md", "report-section")]
    target = SAMPLES[case][0] if group == "observe" else PAGES.get(case)
    arm = r.get("arm", "on")
    folder = d / "fixture/.agents/skills" / SKILL
    expected = (
        {
            Path("SKILL.md"),
            *[x.relative_to(FROZEN) for x in (FROZEN / "references").glob("*.md")],
        }
        if arm == "on"
        else set()
    )
    actual = {x.relative_to(folder) for x in folder.rglob("*") if x.is_file()}
    intact = actual == expected and all(
        (folder / x).read_bytes() == (FROZEN / x).read_bytes() for x in expected
    )
    u = r["usage"]
    model = r.get("model", "gpt-6.2-sol" if host != "qwen" else "Qwen3.5-4B-4bit")
    return {
        "group": group,
        "id": d.name,
        "host": host,
        "model": model,
        "effort": r.get("effort", "low" if host != "qwen" else ""),
        "arm": arm,
        "case": case,
        "repeat": r["repeat"],
        "rc": r["rc"],
        "intact": intact,
        "loaded": "SKILL.md" in seen,
        "reads": " ".join(seen),
        "refs": len(refs),
        "target": target or "",
        "relevant": (target + ".md" in seen) if target else None,
        "extra_pages": len(refs) - int(bool(target and target + ".md" in seen)),
        "input_tokens": u.get("input_tokens", 0),
        "cached": u.get("cached_input_tokens", 0),
        "output_tokens": u.get("output_tokens", 0),
        "calls": r["calls"],
        "commands": r["commands"],
        "seconds": r["seconds"],
        "exact": grade(case, r["answer"], seen),
    }


def summary(rows):
    result = {}
    for host in sorted({r["host"] for r in rows if r["group"] == "observe"}):
        valid = [
            r
            for r in rows
            if r["host"] == host and r["group"] == "observe" and r["rc"] == 0
        ]
        implicit = [r for r in valid if r["case"] not in ("compose", "override")]
        pos = [r for r in implicit if r["target"]]
        tp = sum(r["loaded"] for r in pos)
        fp = sum(r["loaded"] for r in implicit if not r["target"])
        result[host] = {
            "success": len(valid),
            "positive": len(pos),
            "negative": len(implicit) - len(pos),
            "tp": tp,
            "fp": fp,
            "fn": len(pos) - tp,
            "precision": tp / (tp + fp) if tp + fp else None,
            "recall": tp / len(pos) if pos else None,
            "preferred_reference": sum(r["relevant"] for r in pos),
            "counts": {
                key: sum(r["loaded"] for r in valid if r["case"] == key)
                for key in SAMPLES
            },
            "exact": {
                k: sum(r["exact"] for r in valid if r["case"] == k)
                for k in ("format", "override", "compose")
            },
        }
    for group in ("core", "extra", "history", "hosts"):
        for arm in ("on", "off"):
            for host in sorted({r["host"] for r in rows if r["group"] == group}):
                subset = [
                    r
                    for r in rows
                    if r["group"] == group
                    and r["arm"] == arm
                    and r["host"] == host
                    and r["case"] != "routing"
                    and not r["rc"]
                ]
                if not subset:
                    continue
                keyed = [r for r in subset if r["target"]]
                result[f"{group}/{host}/{arm}"] = {
                    "n": len(subset),
                    "loaded": sum(r["loaded"] for r in subset),
                    "pages": dict(Counter(r["refs"] for r in subset)),
                    "simple_extra": sum(
                        r["extra_pages"] > 0 for r in keyed if r["case"] not in WRITES
                    ),
                    "primary": sum(r["relevant"] for r in keyed),
                    "mean": {
                        k: round(statistics.mean(r[k] for r in subset), 2)
                        for k in [
                            "input_tokens",
                            "cached",
                            "output_tokens",
                            "calls",
                            "commands",
                            "seconds",
                            "refs",
                        ]
                    },
                    "median": {
                        k: round(statistics.median(r[k] for r in subset), 2)
                        for k in [
                            "input_tokens",
                            "cached",
                            "output_tokens",
                            "calls",
                            "seconds",
                        ]
                    },
                }
    result["integrity"] = {
        "trials": len(rows),
        "failures": [r["id"] for r in rows if not r["intact"] or r["rc"]],
        "control_reads": [r["id"] for r in rows if r["arm"] == "off" and r["reads"]],
        "routing_not_exact": [
            r["id"] for r in rows if r["case"] == "routing" and not r["exact"]
        ],
    }
    return result


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("root", type=Path)
    p.add_argument("out", type=Path)
    p.add_argument("--bounded", type=Path)
    a = p.parse_args()
    paths = [
        (g, f)
        for g in ("core", "extra", "history", "observe", "hosts")
        for f in sorted(
            (a.root / g).glob(
                "*/*/result.json" if g in ("observe", "hosts") else "*/result.json"
            )
        )
        if "qwen" not in f.parts
    ]
    if a.bounded:
        paths.extend(
            ("hosts", f) for f in sorted(a.bounded.glob("hosts/qwen/*/result.json"))
        )
    rows = [trial(*item) for item in paths]
    a.out.mkdir(exist_ok=True, parents=True)
    with (a.out / "telemetry.csv").open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
        w.writeheader()
        w.writerows(rows)
    (a.out / "telemetry.json").write_text(json.dumps(summary(rows), indent=2) + "\n")
