"""Make one side assignment per complete paired trial. Keep the secret salt and key away from the judge."""

import csv
import hashlib
import hmac
import json
import re
import secrets
import shutil
import sys
from pathlib import Path

from matrix import FROZEN


def redact(text):
    # Delete disclosure sentences without changing substantive judgments.
    parts = re.split(r"(?<=[.?!]) +|(?<=\n)", text)
    return (
        "".join(
            chunk + (" " if not chunk.endswith("\n") else "")
            for chunk in parts
            if not re.search(
                r"(?i)\bskills?\b|\[project\]|xla-rust-style|references/\w+\.md|project-specific guidance",
                chunk,
            )
        ).strip()
        + "\n"
    )


def stage(work, root):
    salt = work / "blind.salt"
    if not salt.exists():
        salt.write_bytes(secrets.token_bytes(32))
    key = salt.read_bytes()
    rows = []
    withheld = (
        set((work / "quarantined").read_text().splitlines())
        if (work / "quarantined").exists()
        else set()
    )
    root.mkdir(exist_ok=True)
    for path in sorted((work / "core").glob("*.on")):
        twin = path.with_suffix(".off")
        if not all((d / "result.json").is_file() for d in (path, twin)):
            continue
        on, off = [json.loads((d / "result.json").read_text()) for d in (path, twin)]
        if any(r["rc"] or not r["answer"] for r in (on, off)):
            continue
        case = on["case"]
        tag = hmac.new(key, path.stem.encode(), hashlib.sha256).hexdigest()
        sid = tag[:12]
        if sid in withheld:
            tag = hmac.new(
                key, ("restage:" + path.stem).encode(), hashlib.sha256
            ).hexdigest()
            sid = tag[:12]
            dest_root = root.with_name("blind2")
            dest_root.mkdir(exist_ok=True)
        else:
            dest_root = root
        side = "AB"[int(tag[-1], 16) % 2]
        row = [sid, side, on["model"] + "-" + on["effort"], on["repeat"], case]
        dest = dest_root / sid
        if not dest.exists():
            temp = work / ("stage-" + sid)
            temp.mkdir(exist_ok=True)
            shutil.copyfile(FROZEN / "evals" / case / "task.md", temp / "task.md")
            for k, folder, info in [
                (side, path, on),
                ("B" if side == "A" else "A", twin, off),
            ]:
                sub = temp / k
                sub.mkdir()
                if case in ("shelf", "scope", "reserve"):
                    for f in sorted((folder / "fixture").glob("**/*.rs")):
                        rel = f.relative_to(folder / "fixture")
                        if f.is_symlink() or rel.parts[0] in {
                            ".git",
                            ".agents",
                            "target",
                        }:
                            continue
                        (sub / rel).parent.mkdir(exist_ok=True, parents=True)
                        shutil.copyfile(f, sub / rel)
                else:
                    s = re.sub(
                        r"(?i)(?:\$?xla-rust-style|xla.s Rust style|[\w./-]+SKILL\.md)",
                        "[project]",
                        info["answer"],
                    )
                    (sub / "answer.md").write_text(redact(s))
            temp.rename(dest)
        rows.append(row)
    with (work / "key.csv").open("w") as f:
        w = csv.writer(f)
        w.writerow(["pair_id", "skill_side", "stratum", "repeat", "case"])
        w.writerows(rows)
    print(len(rows), "pairs")


if __name__ == "__main__":
    stage(*map(Path, sys.argv[1:]))
