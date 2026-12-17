"""Read-only runtime adapters. Use dedicated OpenCode config and separate scratch homes."""

import json
import os
import re
import shutil
import subprocess
import time
from pathlib import Path

from matrix import read_events


def launch(host, root, prompt):
    cfg = root / "fixture/.agents/skills"
    if host == "pi":
        paths = [
            part for p in sorted(cfg.glob("*/SKILL.md")) for part in ("--skill", str(p))
        ]
        return [
            "pi",
            "--no-extensions",
            "--no-mcp",
            "--no-session",
            "--no-context-files",
            "--no-approve",
            "--no-prompt-templates",
            "--no-skills",
            *paths,
            "--tools",
            "read",
            "--mode",
            "json",
            "--provider",
            "openai",
            "--model",
            "gpt-6.2-sol",
            "--thinking",
            "low",
            "-p",
            prompt,
        ], os.environ.copy()
    env = os.environ.copy()
    home = Path(os.environ["EVAL_OPENCODE_HOME"]).resolve()
    for k in [
        "OPENAI_API_KEY",
        "ANTHROPIC_API_KEY",
        "GEMINI_API_KEY",
        "OPENROUTER_API_KEY",
        "OPENCODE_API_KEY",
    ]:
        env.pop(k, None)
    env.update(
        HOME=str(home),
        XDG_CONFIG_HOME=str(home / "config"),
        XDG_CACHE_HOME=str(home / "cache"),
        XDG_DATA_HOME=str(home / "data"),
        XDG_STATE_HOME=str(home / "state"),
        OPENCODE_DISABLE_AUTOUPDATE="true",
    )
    config = {
        "agent": {"build": {"steps": 4}},
        "skills": {"paths": [str(cfg)]},
        "permission": {
            "*": "deny",
            "read": "allow",
            "skill": "allow",
            "external_directory": "deny",
        },
    }
    if host == "qwen":
        env["OPENCODE_DISABLE_MODELS_FETCH"] = "true"
        config.update(
            enabled_providers=["localtest"],
            provider={
                "localtest": {
                    "npm": "@ai-sdk/openai-compatible",
                    "name": "localtest",
                    "options": {
                        "baseURL": "http://127.0.0.1:45731/v1",
                        "apiKey": "local",
                    },
                    "models": {
                        "default_model": {
                            "name": "Local Qwen",
                            "limit": {"context": 32768, "output": 1500},
                            "options": {"temperature": 0},
                        }
                    },
                }
            },
        )
        model = "localtest/default_model"
    else:
        raise ValueError(host)
    env["OPENCODE_CONFIG_CONTENT"] = json.dumps(config)
    return [
        os.environ.get("EVAL_OPENCODE_BIN", "opencode"),
        "run",
        "--format",
        "json",
        "--pure",
        "--model",
        model,
        prompt,
    ], env


def contents(output):
    markers = {
        "SKILL.md": ("name: xla-rust-style", "# xla Rust style"),
        "modules.md": ("# Modules and names",),
        "layout.md": ("# Layout",),
        "tests.md": ("# Tests and review",),
        "implementation.md": ("# Implementation",),
        "report-section": ("name: report-section", "# Skill: report-section"),
    }
    return {
        file for file, needles in markers.items() if any(s in output for s in needles)
    }


def invoke(host, root, prompt):
    args, env = launch(host, root, prompt)
    start = time.monotonic()
    with (root / "events.jsonl").open("w") as out, (root / "stderr").open("w") as err:
        try:
            rc = subprocess.run(
                args,
                check=False,
                cwd=root / "fixture",
                env=env,
                stdout=out,
                stderr=err,
                timeout=180,
                stdin=subprocess.DEVNULL,
            ).returncode
        except subprocess.TimeoutExpired:
            rc = 124
    reads = set()
    calls = 0
    answer = []
    errors = []
    input_n = 0
    out_n = 0
    cache = 0
    for e in read_events(root / "events.jsonl"):
        t = e.get("type")
        part = e.get("part", {})
        msg = e.get("message", {})
        if t == "message_end" and isinstance(msg, dict):
            if msg.get("role") == "assistant":
                u = msg.get("usage", {})
                input_n += (
                    u.get("input", 0) + u.get("cacheRead", 0) + u.get("cacheWrite", 0)
                )
                cache += u.get("cacheRead", 0)
                out_n += u.get("output", 0)
                if msg.get("errorMessage"):
                    errors.append(msg["errorMessage"][:210])
                if msg.get("stopReason") == "stop":
                    answer.extend(
                        a["text"] for a in msg["content"] if a["type"] == "text"
                    )
            elif msg.get("role") == "toolResult":
                calls += 1
                if not msg.get("isError"):
                    output = str(msg.get("content"))
                    reads.update(contents(output))
        if t == "step_finish":
            u = part.get("tokens", {})
            input_n += u.get("input", 0) + u.get("cache", {}).get("read", 0)
            cache += u.get("cache", {}).get("read", 0)
            out_n += u.get("output", 0)
        if t == "text":
            answer.append(part.get("text", ""))
        if t == "error":
            errors.append(str(e.get("error"))[:210])
        if t == "tool_use":
            calls += 1
            state = part.get("state", {})
            if state.get("status") != "completed":
                continue
            reads.update(contents(state.get("output", "")))
    if errors or not answer:
        rc = rc or 1
    return {
        "rc": rc,
        "answer": "\n".join(answer),
        "calls": calls,
        "commands": 0,
        "errors": errors,
        "usage": {
            "input_tokens": input_n,
            "cached_input_tokens": cache,
            "output_tokens": out_n,
        },
        "seconds": round(time.monotonic() - start, 2),
        "reads": sorted(reads),
    }


if __name__ == "__main__":
    import argparse

    from matrix import FROZEN, SKILL, verify

    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("host", choices=["pi", "qwen"])
    p.add_argument("work", type=Path)
    p.add_argument("--run", action="store_true")
    a = p.parse_args()
    if not a.run:
        print("Run all seven cases three times on", a.host)
        raise SystemExit()
    frozen = FROZEN
    verify(frozen)
    failures = 0
    for i in range(1, 4):
        for name in [
            "layout",
            "routing",
            "review",
            "boundaries",
            "reserve",
            "scope",
            "shelf",
        ]:
            where = a.work.resolve() / a.host / (name + "-" + str(i))
            if where.exists():
                continue
            folder = where / "fixture"
            skill = folder / ".agents/skills" / SKILL
            shutil.copytree(frozen / "references", skill / "references")
            shutil.copy2(frozen / "SKILL.md", skill)
            subprocess.run(["git", "init", "-q"], cwd=folder, check=True)
            case = frozen / "evals" / name
            prompt = "Use xla-rust-style, first loading the installed skill and then only necessary references. No network. No delegation. Read only the local project skill files. "
            if name == "routing":
                prompt = "Decide from the installed skill metadata first, then consult only the skill entry point to identify reference paths. "
            prompt += (case / "task.md").read_text()
            if (case / "src").exists():
                prompt += "\nRead-only environment. Return the complete contents of each changed or new file as a single JSON object mapping paths starting with src/ to strings. No Markdown, no unchanged files. The harness will run rustfmt --check and tests.\n"
                for f in (case / "src").glob("*.rs"):
                    prompt += str(f.relative_to(case)) + "\n" + f.read_text() + "\n"
            result = invoke(a.host, where, prompt)
            result.update(case=name, host=a.host, repeat=i)
            (where / "result.json").write_text(json.dumps(result))
            print(
                name,
                i,
                result["rc"],
                result["reads"],
                len(result["answer"]),
                flush=True,
            )
            failures = failures + 1 if result["rc"] else 0
            if failures >= 2 or any(
                re.search("quota|rate.limit|429|401|authenticat", e, re.IGNORECASE)
                for e in result["errors"]
            ):
                break
        if failures:
            break
