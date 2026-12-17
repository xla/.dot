"""Reserve entire upstream projects. Compare pins with local inputs without opening held-out source."""

import argparse
import json
import re
from pathlib import Path

from matrix import FROZEN, ROOT


def check(pins, paths):
    flat = []
    for row in pins["data"].values():
        name, rev = row["nameWithOwner"], row["defaultBranchRef"]["target"]["oid"]
        if not re.fullmatch("[a-f0-9]{40}", rev):
            raise ValueError("invalid pin")
        flat.extend((name.lower(), rev))
    if len(flat) != 6 or len(set(flat)) != 6:
        raise ValueError("expected three distinct repositories and revisions")
    count = 0
    for path in paths:
        if not path.exists():
            raise ValueError("missing input")
        for f in path.rglob("*") if path.is_dir() else [path]:
            if f.is_file():
                body = f.read_text().lower()
                if any(marker in body for marker in flat):
                    raise ValueError("reserved identifier in " + f.name)
                count += 1
    return count


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument(
        "corpus",
        type=Path,
        help="Private directory with discovery, commit and PR inventories",
    )
    a = p.parse_args()
    pins = json.loads((ROOT / "holdouts.json").read_text())
    paths = [
        FROZEN,
        ROOT / "generalisation/cases",
        ROOT / "history/run.py",
        ROOT / "observe.py",
        *[a.corpus / n for n in ["discovery.csv", "commits.csv", "pull-requests.csv"]],
    ]
    print(json.dumps({"reserved": 3, "scanned": check(pins, paths), "matches": 0}))
