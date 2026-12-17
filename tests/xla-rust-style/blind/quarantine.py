import re
import sys
from pathlib import Path

from judge import pair, pairs, prior

markers = re.compile(
    r"(?i)\b(skill[s]?|gpt|standalone agent|model|control arm|without guidance|codex|installed|unavailable)\b"
)


def leaks(sides):
    return any(
        markers.search(body)
        for files in sides
        for name, body in files
        if name.endswith(".md")
    )


if __name__ == "__main__":
    root = Path(sys.argv[1])
    seen = prior()
    print("Leaking pairs")
    for p in pairs(root):
        case, sides, _ = pair(p)
        if leaks(sides):
            print(p.name, case, "scored" if p.name in seen else "not scored")
    print(
        "Missing or changed",
        [
            pid
            for pid, d in seen.items()
            if not (root / pid).exists() or pair(root / pid)[2] != d["sha256"]
        ],
    )
