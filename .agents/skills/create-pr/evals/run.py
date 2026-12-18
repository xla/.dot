"""Print one JSONL record per case. Only --run invokes Pi."""

import argparse
import json
import re
import subprocess
import tempfile
from pathlib import Path


CASES = {
    "rollout": """Rewrite this draft. Our titles look like
    'sync: Keep the last cursor'. The diff moves the decoder to wire.rs and
    adds a compact encoding. The rollout decision is still open.
    Title: sync: Write compact records
    Body: The weekly importer is the last reader that rejects compact records.
    Should the team delay writes until the importer's next deployment or
    upgrade the importer early?""",
    "rewrite": """Rewrite 'Enhance job resilience' and 'This pivotal refactor
    moves the retry loop into worker.py, ensuring seamless recovery.' The outage
    report says the bank can accept a payout before the connection drops. Retrying
    used to pay twice. We now reuse the payout ID. The bank only deduplicates IDs
    for 24 hours. Use plain titles without a prefix.""",
    "mechanical": """The entire diff renames the private helper getRow to readRow
    and adjusts its callers. No other context or template. Plain titles here.
    Rewrite the draft. Its only body text is:
    Generated with Claude Code""",
    "template": """Title format: fix(cli): <lowercase imperative>. Required body
    headings: '## Impact' and '## Verification'. The patch swaps two parser calls
    and adds a fixture. Support says a blank final line stopped nightly imports
    for customers exporting from Calc. We want to accept those exports. The
    fixture covers this case but nobody has run the tests. Related to #42.
    The old draft ends with this line:
    🤖 Generated with [Claude Code](https://claude.com/claude-code)""",
    "migration": """Write a PR for moving the search index to a new directory.
    The indexer and the search service share the index. The search service
    returns no results if it reads an empty directory. If the indexer writes
    during the copy, the new index can miss updates. Operators must stop the indexer,
    copy the index to the new directory, set INDEX_DIR on both services,
    then restart both services, in that order. No template or title prefix.""",
}


FOOTER = re.compile(r"^[^\w\r\n]*Generated with \[?Claude Code\b", re.I | re.M)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--run", nargs=2, metavar=("PROVIDER/MODEL", "EFFORT"))
    args = parser.parse_args()
    skills = Path(__file__).resolve().parents[2]
    instructions = "\n\n".join(
        (skills / name / "SKILL.md").read_text() for name in ("create-pr", "unslop")
    )
    failures = []
    for case, facts in CASES.items():
        prompt = "\n\n".join((
            instructions,
            "Both skills are supplied above. This is the complete context. "
            "Draft only the PR title and body.",
            "\n".join(line.strip() for line in facts.splitlines()),
        ))
        row = {"case": case, "prompt": prompt}
        if args.run:
            model, effort = args.run
            cmd = [
                "pi", "--no-session", "--no-tools", "--no-mcp", "--no-extensions",
                "--no-skills", "--no-context-files", "--no-prompt-templates",
                "--model", model, "--thinking", effort, "-p", prompt,
            ]
            with tempfile.TemporaryDirectory() as cwd:
                answer = subprocess.check_output(cmd, cwd=cwd, text=True, timeout=180)
            if not answer.strip():
                raise SystemExit(f"No answer for {case}")
            row.update(model=model, effort=effort, answer=answer.strip())
            if FOOTER.search(answer):
                failures.append(case)
        print(json.dumps(row), flush=True)
    if failures:
        raise SystemExit("Claude Code footer in: " + ", ".join(failures))


if __name__ == "__main__":
    main()
