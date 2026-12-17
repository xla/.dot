"""Matched parent-source trials, preserving actual Git objects and keeping original commits hidden."""

import argparse
import concurrent.futures
import json
import random
import shutil
import subprocess
import sys
import threading
from pathlib import Path

from matrix import FROZEN, ROOT, SKILL, execute, verify


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("work", type=Path)
    p.add_argument("--run", action="store_true")
    args = p.parse_args()
    root = args.work.resolve()
    frozen = FROZEN
    verify(frozen)
    jobs = [
        (c, i, arm)
        for c in ["route", "balance", "index"]
        for i in range(1, 4)
        for arm in ["on", "off"]
    ]
    random.Random(489).shuffle(jobs)
    if not args.run:
        print(jobs)
        return
    stop = threading.Event()

    def one(j):
        c, i, arm = j
        base = root / f"{c}-{i}-{arm}"
        if base.exists() or stop.is_set():
            return
        folder = base / "fixture"
        subprocess.run(
            [sys.executable, str(ROOT / "history/run.py"), "stage", c, str(folder)],
            check=True,
            stdout=subprocess.DEVNULL,
        )
        subprocess.run(["git", "init", "-q"], cwd=folder, check=True)
        if arm == "on":
            skill = folder / ".agents/skills" / SKILL
            shutil.copytree(frozen / "references", skill / "references")
            shutil.copy2(frozen / "SKILL.md", skill)
        prompt = "Read task.md in this fixture and do the work directly. Use the available project Rust skill if installed. Stay within this fixture, offline. Do not delegate or search other repositories. Summarize only."
        result = execute(base, "gpt-6.2-sol", "low", prompt, True)
        result.update(case=c, arm=arm, repeat=i)
        (base / "result.json").write_text(json.dumps(result))
        print(base.name, result["rc"], result["reads"], flush=True)
        if result["rc"]:
            stop.set()

    with concurrent.futures.ThreadPoolExecutor(2) as pool:
        list(pool.map(one, jobs))


if __name__ == "__main__":
    main()
