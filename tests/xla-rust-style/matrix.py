"""Launch isolated, resumable, bounded Codex trials. Keep raw events in a private scratch directory."""

import argparse
import concurrent.futures
import hashlib
import json
import os
import random
import re
import shutil
import subprocess
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent
MODELS = ["gpt-6.3-astra", "gpt-6.2-sol", "gpt-6.1-terra"]
CORE = ["shelf", "reserve", "scope", "layout", "boundaries", "review", "routing"]
EXTRA = ["parcel", "relay", "lookup", "derive", "narrow", "ledger"]
WRITES = {"shelf", "reserve", "scope", *EXTRA}
SKILL = "xla-rust-style"
FROZEN = ROOT / "frozen" / SKILL
if not FROZEN.is_dir():
    FROZEN = ROOT.parents[1] / ".agents/skills" / SKILL


def verify(folder):
    expected = {
        Path(x.split("  ", 1)[1])
        for x in (ROOT / "manifest.sha256").read_text().splitlines()
    }
    if {x.relative_to(folder) for x in folder.rglob("*") if x.is_file()} != expected:
        raise ValueError("Missing or extra package files")

    for line in (ROOT / "manifest.sha256").read_text().splitlines():
        digest, name = line.split("  ", 1)
        if hashlib.sha256((folder / name).read_bytes()).hexdigest() != digest:
            raise ValueError("Snapshot mismatch: " + name)


def plan(group):
    jobs = []
    for i in range(1, 4):
        current = []
        for model in MODELS:
            for effort in ("low", "high"):
                cases = (
                    CORE
                    if group == "core"
                    else EXTRA
                    if (model, effort) == (MODELS[1], "low")
                    else []
                )
                for case in cases:
                    for arm in ["on"] if case == "routing" else ["on", "off"]:
                        current.append(
                            {
                                "case": case,
                                "arm": arm,
                                "model": model,
                                "effort": effort,
                                "repeat": i,
                            }
                        )
        random.Random(937 + i).shuffle(current)
        jobs.extend(current)
    return jobs


def jobid(j):
    return ".".join(str(j[k]) for k in ("case", "model", "effort", "repeat", "arm"))


def stage(frozen, work, j):
    case, arm = j["case"], j["arm"]
    folder = work / "fixture"
    folder.mkdir(parents=True)
    subprocess.run(["git", "init", "-q"], cwd=folder, check=True)
    if arm == "on":
        skill = folder / ".agents/skills" / SKILL
        skill.mkdir(parents=True)
        shutil.copy2(frozen / "SKILL.md", skill)
        shutil.copytree(frozen / "references", skill / "references")
    if case in CORE:
        src = frozen / "evals" / case
        if (src / "src").exists():
            shutil.copytree(src / "src", folder / "src")
    else:
        src = ROOT / "generalisation/cases" / case / "starter"
        shutil.copytree(src, folder, dirs_exist_ok=True)
    task = (src / "task.md").read_text().strip()
    if (folder / "task.md").exists():
        (folder / "task.md").unlink()
    prompt = "Independent local task. Stay in this fixture. Do not delegate, use the network, inspect parent directories or change settings. "
    if case == "routing":
        prompt += "Decide from the installed skill metadata first. Use the entry point only for identifying references. No edits."
    else:
        prompt += "Apply the project’s Rust style skill if installed. "
        prompt += (
            "Work in place. Keep build artifacts outside the source tree. Report your checks concisely."
            if case in WRITES
            else "Answer directly. Do not edit files."
        )
    return prompt + "\n\n" + task


def read_events(path):
    items = []
    for line in path.read_text(errors="replace").splitlines():
        try:
            items.append(json.loads(line))
        except ValueError:
            pass
    return items


def opened(events):
    # Only count content actually returned to the model, never filenames in a search.
    markers = {
        "SKILL.md": "name: xla-rust-style",
        "report-section": "name: report-section",
    }
    for f in sorted((FROZEN / "references").glob("*.md")):
        markers[f.name] = f.read_text().splitlines()[0]
    seen = set()
    for e in events:
        a = e.get("item", {})
        if e.get("type") != "item.completed" or a.get("type") != "command_execution":
            continue
        output = a.get("aggregated_output", "")
        for file, marker in markers.items():
            if marker in output:
                seen.add(file)
    return seen


def summary(events):
    msgs = []
    cmd = []
    tool = []
    usage = {}
    failures = []
    for e in events:
        if e.get("type") == "turn.completed":
            usage = e.get("usage", {})
        if e.get("type") in ("turn.failed", "error"):
            failures.append(str(e.get("error", e.get("message", "")))[:240])
        if e.get("type") != "item.completed":
            continue
        a = e["item"]
        if a["type"] == "agent_message" and a.get("phase") != "commentary":
            msgs.append(a["text"])
        if a["type"] == "command_execution":
            cmd.append(a["command"])
        if a["type"] == "tool_call":
            tool.append(a.get("tool"))
    reads = opened(events)
    return {
        "answer": "\n".join(msgs),
        "calls": len(tool),
        "commands": len(cmd),
        "usage": usage,
        "reads": sorted(reads),
        "errors": failures[-1:],
    }


def execute(root, model, effort, prompt, write=False, timeout=210):
    cwd = root / "fixture"
    home = root / "home"
    home.mkdir(exist_ok=True)
    env = dict(
        os.environ,
        HOME=str(home),
        CODEX_HOME=os.environ.get("CODEX_HOME", str(Path.home() / ".codex")),
        RUSTUP_HOME=os.environ.get("RUSTUP_HOME", str(Path.home() / ".rustup")),
        CARGO_HOME=str(home / ".cargo"),
        CARGO_NET_OFFLINE="true",
        CARGO_TARGET_DIR=str(root / "target"),
        TMPDIR=str(root / "tmp"),
    )
    (root / "tmp").mkdir(exist_ok=True)
    args = [
        "codex",
        "exec",
        "--ignore-user-config",
        "--ephemeral",
        "--sandbox",
        "workspace-write" if write else "read-only",
        "--json",
        "-m",
        model,
        "-c",
        'model_reasoning_effort="' + effort + '"',
        "-",
    ]
    t = time.monotonic()
    with (root / "events.jsonl").open("w") as out, (root / "stderr").open("w") as err:
        try:
            rc = subprocess.run(
                args,
                input=prompt,
                stdout=out,
                stderr=err,
                text=True,
                check=False,
                cwd=cwd,
                env=env,
                timeout=timeout,
            ).returncode
        except subprocess.TimeoutExpired:
            rc = 124
    result = summary(read_events(root / "events.jsonl"))
    result.update(seconds=round(time.monotonic() - t, 2), rc=rc)
    return result


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("group", choices=["core", "extra"])
    cli.add_argument("work", type=Path)
    cli.add_argument("--skill", type=Path, default=FROZEN)
    cli.add_argument("--jobs", type=int, default=3, choices=range(1, 7))
    cli.add_argument("--run", action="store_true")
    a = cli.parse_args()
    verify(a.skill)
    jobs = plan(a.group)
    if not a.run:
        print(json.dumps(jobs, indent=2))
        return
    top = a.work.resolve() / a.group
    top.mkdir(parents=True, exist_ok=True)
    stop = threading.Event()

    def one(j):
        path = top / jobid(j)
        if stop.is_set() or path.exists():
            return
        prompt = stage(a.skill, path, j)
        (path / "prompt").write_text(prompt)
        result = execute(path, j["model"], j["effort"], prompt, j["case"] in WRITES)
        (path / "result.json").write_text(json.dumps({**j, **result}))
        print(path.name, result["rc"], result["seconds"], result["reads"], flush=True)
        if result["rc"] != 0 and re.search(
            "usage limit|rate.limit|quota|authenticat|429|401|insufficient",
            str(result["errors"]),
            re.IGNORECASE,
        ):
            stop.set()

    with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
        list(pool.map(one, jobs))
    if stop.is_set():
        raise SystemExit(
            "Provider limit or authentication failure. See private results."
        )


if __name__ == "__main__":
    main()
