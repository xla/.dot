"""Queue, freeze and decode anonymized Rust trial pairs. Python 3.9+."""

import argparse
import csv
import hashlib
import re
import sys
from collections import Counter, defaultdict
from pathlib import Path

FIELDS = ["pair_id", "case", "a", "b", "winner", "evidence", "sha256"]
SEED = b"xla-blind-v1"
SCORES = Path("judgments.tsv")
SEAL = Path("seal.sha256")
LABELS = {
    "ShelfId": "shelf",
    "Stock::reserve": "reserve",
    "body of `fits`": "scope",
    "My Rust CLI": "boundaries",
    "Review this proposed": "review",
    "Tidy the imports": "layout",
}


def need(condition, message):
    if not condition:
        raise ValueError(message)


def digest(b):
    return hashlib.sha256(b).hexdigest()


def content(folder):
    if not folder.is_dir():
        return [("answer.md", folder.read_text())]
    return [
        (p.relative_to(folder).as_posix(), p.read_text())
        for p in sorted(folder.rglob("*"))
        if p.is_file() and p.suffix in (".rs", ".md")
    ]


def pair(path):
    task = (path / "task.md").read_text()
    case = next((v for k, v in LABELS.items() if k in task), None)
    need(case, "unknown prompt in " + path.name)
    sides = [content(path / side) for side in "AB"]
    chunks = [task]
    for side, files in zip("AB", sides):
        chunks.append(side)
        for name, body in files:
            chunks.extend([name, body])
    return case, sides, digest("\0".join(chunks).encode())


def order(x):
    return digest(SEED + x.name.encode())


def pairs(root):
    return [
        p
        for p in sorted(root.iterdir(), key=order)
        if (p / "task.md").is_file() and all((p / s).exists() for s in "AB")
    ]


def prior():
    if not SCORES.exists():
        return {}
    with SCORES.open(newline="") as f:
        rows = list(csv.DictReader(f, delimiter="\t"))
    result = {r["pair_id"]: r for r in rows}
    need(len(result) == len(rows), "duplicate pair")
    return result


def masked(body):
    # Keep request content but withhold unsolicited remarks on the study itself.
    return re.sub(
        r"(?im)(?:^|(?<=\. ))[^.\n]*(?:\bskill[s]?\b|\bSKILL\.md\b)[^\n]*", "", body
    )


def show(root, scores, case, limit):
    queue = [p for p in pairs(root) if p.name not in scores]
    if case:
        queue = [p for p in queue if pair(p)[0] == case]
    print("pending", len(queue), "scored", len(scores))
    for p in queue[:limit]:
        label, sides, _ = pair(p)
        print(p.name, label)
        for side, files in zip("AB", sides):
            print(side)
            if not files:
                print("[no files]")
            for name, body in files:
                print(name)
                for i, line in enumerate(masked(body).splitlines(), 1):
                    print(i, line)


def score(root, scores):
    need(not SEAL.exists(), "already sealed")
    paths = {p.name: p for p in pairs(root)}
    new = []
    for line in sys.stdin:
        if not line.strip():
            continue
        pid, a, b, why = line.strip().split(maxsplit=3)
        need(pid in paths and pid not in scores, "unknown or repeated pair " + pid)
        case, _, sha = pair(paths[pid])
        need(
            all(len(x) == 4 and set(x) <= set("01") for x in (a, b)),
            "expected four binary ratings",
        )
        diff = a.count("1") - b.count("1")
        winner = "A" if diff > 0 else "B" if diff < 0 else "tie"
        scores[pid] = True
        new.append([pid, case, a, b, winner, why, sha])
    need(new, "no judgments provided")
    header = not SCORES.exists()
    with SCORES.open("a", newline="") as f:
        w = csv.writer(f, delimiter="\t")
        if header:
            w.writerow(FIELDS)
        w.writerows(new)
    print("scored", len(new), "total", len(scores))


def seal(root, scores):
    need(scores and not SEAL.exists(), "no judgments or already sealed")
    paths = pairs(root)
    need({p.name for p in paths} == scores.keys(), "unscored or absent pairs")
    for path in paths:
        need(pair(path)[2] == scores[path.name]["sha256"], "input changed " + path.name)
    SEAL.write_text(digest(SCORES.read_bytes()) + "\n")
    print("sealed", len(scores), Counter(r["case"] for r in scores.values()))


def reveal(key, scores):
    need(SEAL.read_text().strip() == digest(SCORES.read_bytes()), "judgments changed")
    with key.open(newline="") as f:
        rows = list(csv.DictReader(f))
    labels = {row["pair_id"]: row for row in rows}
    need(len(rows) == len(labels) and labels.keys() == scores.keys(), "key mismatch")
    groups = defaultdict(Counter)
    strata = Counter()
    seen = set()
    with Path("decoded.csv").open("w", newline="") as f:
        w = csv.writer(f)
        w.writerow(
            ["pair_id", "case", "stratum", "repeat", "skill", "control", "outcome"]
        )
        for pid, r in scores.items():
            meta = labels[pid]
            side = meta["skill_side"].upper()
            need(side in ("A", "B"), "invalid label")
            group = (meta["stratum"], r["case"])
            cell = group + (meta["repeat"],)
            need(cell not in seen, "duplicate replicate")
            seen.add(cell)
            strata[group] += 1
            arm = "skill" if r["winner"] == side else "control"
            outcome = "tie" if r["winner"] == "tie" else arm
            skill = r[side.lower()]
            control = r["b" if side == "A" else "a"]
            w.writerow([pid, r["case"], *cell[::2], skill, control, outcome])
            for name in ["overall", "case/" + r["case"], "stratum/" + group[0]]:
                groups[name][outcome] += 1
                groups[name]["delta"] += skill.count("1") - control.count("1")
    print("replicates per stratum and case", sorted(strata.items()))
    for name, counts in sorted(groups.items()):
        print(name, dict(counts))


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("mode", choices=("pending", "score", "seal", "reveal"))
    cli.add_argument(
        "path", type=Path, help="opaque pair root, or label CSV for reveal"
    )
    cli.add_argument("--case", choices=sorted(LABELS.values()))
    cli.add_argument("--limit", type=int, default=3)
    args = cli.parse_args()
    scores = prior()
    if args.mode == "pending":
        show(args.path, scores, args.case, args.limit)
    elif args.mode == "score":
        score(args.path, scores)
    elif args.mode == "seal":
        seal(args.path, scores)
    else:
        reveal(args.path, scores)


if __name__ == "__main__":
    main()
