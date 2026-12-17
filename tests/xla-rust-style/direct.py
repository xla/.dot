"""Strict and snippet-only compliance on matched local generation probes. Never execute generated code."""

import argparse
import json
import re
from pathlib import Path

from local import probes
from telemetry import grade, strip


def evaluate(case, text):
    matches = re.findall(r"```(?:rust|rs)?\s*(.*?)```", text, re.DOTALL)
    snippet = matches[0].strip() if len(matches) == 1 else strip(text)
    only = strip(text) == snippet
    if case in ("format", "override"):
        conforms = grade(case, snippet, [])
    else:
        # Recognize two idiomatic solutions. Review other answers manually.
        pattern = r"if\s+self\.left\s*<\s*n\s*\{\s*return Err\(Error::Empty\);\s*\}\s+self\.left\s*-=\s*n;\s*\n\s*\n\s*Ok\(\(\)\)"
        checked = r"self\.left\s*=\s*self\.left\.checked_sub\(n\)\.ok_or\(Error::Empty\)\?;\s*\n\s*\n\s*Ok\(\(\)\)"
        conforms = any(re.fullmatch(p, snippet) is not None for p in (pattern, checked))
    return {"strict": only and conforms, "snippet": conforms}


def score(folder):
    rows = {}
    for i, key, arm in probes():
        name = f"{key}-{i}-{arm}"
        row = json.loads((folder / (name + ".json")).read_text())
        if (i, key, arm) != (row["repeat"], row["case"], row["arm"]):
            raise ValueError("input mismatch")
        rows[name] = {**row, **evaluate(key, row["answer"])}
    groups = {}
    for arm in ("on", "off"):
        source = [r for r in rows.values() if r["arm"] == arm]
        groups[arm] = {
            label: sum(bool(r[label]) for r in source)
            for label in ("complete", "strict", "snippet")
        }
    return {"counts": groups, "trials": rows}


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("folders", type=Path, nargs="+")
    a = p.parse_args()
    print(json.dumps({f.name: score(f) for f in a.folders}, indent=2))
