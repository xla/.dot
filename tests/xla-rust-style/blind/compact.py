"""Line locator for manual review. Never infer grades from snippet text."""

import sys
from pathlib import Path

from judge import digest, masked, pair, pairs, prior
from quarantine import leaks


def excerpt(case, name, body):
    for line_no, line in enumerate(masked(body).splitlines(), 1):
        if not line.strip():
            continue
        if case == "reserve" and line_no < 12:
            continue
        if (
            case == "shelf"
            and name == "src/shelf.rs"
            and not any(
                t in line
                for t in (
                    "pub ",
                    "impl ",
                    "len()",
                    "ascii_",
                    "Self::",
                    "assert",
                    "for ",
                    "parse",
                    "Invalid",
                    "Empty",
                    "try_from(",
                    "unwrap",
                    "check(",
                )
            )
        ):
            continue
        yield f"{line_no} {line.strip()}"


def compact(root, label, limit):
    seen = {}
    scores = prior()
    number = 0
    for path in pairs(root):
        if path.name not in scores:
            continue
        case, sides, _ = pair(path)
        if case == label:
            for side, files in zip("AB", sides):
                for name, body in files:
                    seen[(name, digest(body.encode()))] = path.name + side
    for path in pairs(root):
        if path.name in scores:
            continue
        case, sides, _ = pair(path)
        if case != label or leaks(sides):
            continue
        number += 1
        print(path.name, case)
        for side, files in zip("AB", sides):
            print(side)
            for name, body in files:
                key = name, digest(body.encode())
                if key in seen:
                    ref = seen[key]
                    verdict = scores.get(ref[:-1], {}).get(ref[-1].lower(), "")
                    print(name, "same", ref, "pair-side", verdict)
                    continue
                seen[key] = path.name + side
                print(name, " ".join(excerpt(case, name, body)))
        if number >= limit:
            break


if __name__ == "__main__":
    compact(Path(sys.argv[1]), sys.argv[2], int(sys.argv[3]))
