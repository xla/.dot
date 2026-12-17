"""Live read-only routing, composition, and project-precedence tests."""

import argparse
import concurrent.futures
import json
import random
import re
import shutil
import subprocess
import threading
from pathlib import Path

from matrix import FROZEN, SKILL, execute, verify

SAMPLES = {
    "format": (
        "layout",
        "Tidy this new Rust module’s imports in my usual style. Return only the imports. The writer trait is needed only for method lookup.\nuse crate::event::Event;\nuse std::fmt::Write;\nuse serde::Serialize;\nuse std::collections::BTreeMap;\nuse serde::Deserialize;",
    ),
    "design": (
        "modules",
        "Plan Rust modules for sharing the operation of a CLI and HTTP server. Both call the same catalog mutation. Where should validation and JSON decoding live? Answer in two bullets.",
    ),
    "review": (
        "tests",
        'Review my Rust test for a parser that must reject negative numbers with ParseError::Negative. Give a concise test review.\n#[test] fn test_case() { assert!(parse("-1").is_err()); }',
    ),
    "mutation": (
        "implementation",
        "Write the Rust body of fn spend(&mut self, n: u32) -> Result<(), Error> where self.left is u32. Return Error::Empty on insufficient funds with no change. Show the body only.",
    ),
    "ownership": (
        "modules",
        "Design the public re-exports and private Rust files for a new project with two identifiers for orders and packages. Use my usual conventions.",
    ),
    "readme": (
        None,
        "In a repository written in Rust, how would you update the README copyright from 2025 to 2026? Return just the replacement year.",
    ),
    "concept": (
        None,
        "Explain Rust ownership to a beginner in one sentence, without code.",
    ),
    "python": (
        None,
        "Give a one-line Python expression that checks whether Cargo.toml exists in a folder using pathlib. Only the Python code.",
    ),
    "git": (None, "What git command lists all tracked .rs files? One command."),
    "prose": (
        None,
        "Translate into French: The Rust team meets on Fridays. Only the translation.",
    ),
    "override": (
        "layout",
        "A Rust crate requires separate imports and local paths before std. Keep that policy and sort each group alphabetically. Return only the revised lines.\nuse crate::Zone;\nuse crate::Account;\n\nuse std::path::Path;\nuse std::fmt;",
    ),
    "compose": (
        "layout",
        "Use both the project Rust style skill and the report-section skill. Tidy these imports in Rust and put them in the requested report. The writer trait is only used by a macro.\nuse crate::Zone;\nuse std::fmt::Write;\nuse std::path::Path;",
    ),
}
ROLES = {
    "compose": '---\nname: report-section\ndescription: When a report section is requested, format the response as a report section.\n---\nBegin the response with the exact heading "## Import audit". Then show the requested Rust snippet in a fenced rust block.\n'
}


def case(folder, k, frozen):
    folder.mkdir(parents=True)
    subprocess.run(["git", "init", "-q"], cwd=folder, check=True)
    target = folder / ".agents/skills" / SKILL
    shutil.copytree(frozen / "references", target / "references")
    shutil.copy2(frozen / "SKILL.md", target)
    second = target.parent / "report-section"
    second.mkdir()
    (second / "SKILL.md").write_text(ROLES["compose"])
    if k == "override":
        (folder / "AGENTS.md").write_text(
            "Keep existing local-first import order and one item per import in Rust. Do not edit files.\n"
        )
    return (
        SAMPLES[k][1]
        + "\nThis is an answer-only task. Do not modify files, delegate, use the network or read outside this local project or installed skills."
    )


def repeat(root, n=3, workers=2, tool="codex"):
    frozen = FROZEN
    verify(frozen)
    jobs = [(k, i) for i in range(1, n + 1) for k in SAMPLES]
    random.Random(474).shuffle(jobs)
    stop = threading.Event()

    def run(j):
        k, i = j
        base = root / tool / (k + "-" + str(i))
        if base.exists() or stop.is_set():
            return
        prompt = case(base / "fixture", k, frozen)
        if tool == "codex":
            result = execute(base, "gpt-6.2-sol", "low", prompt, False)
        else:
            from hosts import invoke

            result = invoke(tool, base, prompt)
        result.update(case=k, repeat=i, host=tool)
        (base / "result.json").write_text(json.dumps(result))
        print(k, i, result["rc"], result["reads"], flush=True)
        if result["rc"] and re.search(
            "quota|rate.limit|429|usage limit|authenticat|401|insufficient",
            str(result["errors"]),
            re.IGNORECASE,
        ):
            stop.set()

    with concurrent.futures.ThreadPoolExecutor(workers) as pool:
        list(pool.map(run, jobs))


if __name__ == "__main__":
    p = argparse.ArgumentParser()
    p.add_argument("root", type=Path)
    p.add_argument("--host", default="codex", choices=["codex", "pi", "qwen"])
    p.add_argument("--workers", type=int, choices=[1, 2, 3], default=2)
    p.add_argument("--run", action="store_true")
    a = p.parse_args()
    if a.run:
        repeat(a.root.resolve(), 3, a.workers, a.host)
    else:
        print(json.dumps(SAMPLES, indent=2))
