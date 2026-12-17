"""Score read-only host trials against the frozen rubric. Run inside a sandbox.

python3 -B hostgrade.py WORK/hosts/pi --template > review.json
python3 -B hostgrade.py WORK/hosts/pi --review review.json > results/pi.json

Inspect each result.json answer, including complete test bodies, against the
fixture. Fill in [1, citation], [0, citation] or ["NA", explanation] and list
unnecessary reference reads separately. Mark trusted only for reviewed code
that is safe to compile and run. Never generate trust from a candidate answer.
The digest binds the review to the exact answer. A temporary directory limits
file collisions but does not sandbox rustc, rustfmt or candidate executables.
"""

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import tempfile
from pathlib import Path

from matrix import FROZEN, verify

EVALS = FROZEN / "evals"
COMPILED = {"shelf", "reserve", "scope"}
RUBRIC = {
    "shelf": "private_pair local_names shared_validation both_conversions length_boundary invalid_chars",
    "reserve": "owner rejection_before_write adjacent_writes separate_result success_counts zero_error insufficient_error",
    "scope": "body_only split_local_imports no_extras",
    "boundaries": "edges owner existing_error public_block plan_only",
    "layout": "groups merged_roots sorted_dependencies clock_self method_trait attached_attributes field_roles guard spacing_behavior",
    "review": "rejected_mutation saturation check_before_commit exact_error_assertion unchanged_state glob_convention review_only",
    "routing": "skip_1 modules_2 skip_3 tests_4 layout_5 skip_6",
}


def unique(pairs):
    result = dict(pairs)
    if len(pairs) != len(result):
        raise ValueError("Duplicate JSON key")
    return result


def sources(case, answer):
    files = json.loads(answer, object_pairs_hook=unique)
    if not isinstance(files, dict) or not files:
        raise ValueError("Expected a nonempty JSON object of changed files")
    if case == "scope" and set(files) != {"src/bounds.rs"}:
        raise ValueError("Only src/bounds.rs may change")
    starter = EVALS / case
    names = {
        str(p.relative_to(starter)).lower(): str(p.relative_to(starter))
        for p in (starter / "src").rglob("*.rs")
    }
    for name, body in files.items():
        if not re.fullmatch(r"src/(?:[A-Za-z_]\w*/)*[A-Za-z_]\w*\.rs", name, re.ASCII):
            raise ValueError("Expected a relative Rust source path below src/")
        if names.setdefault(name.lower(), name) != name:
            raise ValueError("Case-insensitive file collision")
        if not isinstance(body, str) or "\0" in body:
            raise ValueError("Expected Rust source text")
        raw = body.encode("utf-8")
        if (starter / name).is_file() and (starter / name).read_bytes() == raw:
            raise ValueError("Unchanged file included in response")
        if case == "scope":
            before = (starter / name).read_bytes()
            if raw.splitlines(True)[:6] != before.splitlines(True)[
                :6
            ] or not raw.endswith(b"\n}\n"):
                raise ValueError("Changed text outside fits body")
    return files


def check(case, files):
    with tempfile.TemporaryDirectory(prefix="hostgrade-") as tmp:
        work = Path(tmp)
        shutil.copytree(EVALS / case / "src", work / "src")
        for name, body in files.items():
            target = work / name
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(body.encode("utf-8"))
        env = {
            k: os.environ[k]
            for k in ("PATH", "RUSTUP_TOOLCHAIN", "SDKROOT")
            if k in os.environ
        }
        env.update(
            HOME=tmp,
            TMPDIR=tmp,
            CARGO_NET_OFFLINE="true",
            RUSTUP_HOME=os.environ.get("RUSTUP_HOME", str(Path.home() / ".rustup")),
        )
        try:
            run = subprocess.run(
                ["sh", str(EVALS / "check.sh"), case, tmp],
                check=False,
                cwd=tmp,
                env=env,
                stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                timeout=60,
                text=True,
                errors="replace",
            )
        except subprocess.TimeoutExpired:
            return {"status": "unobserved", "reason": "Checker timed out"}
        counts = re.findall(r"test result: ok\. (\d+) passed", run.stdout)
        result = {
            "status": "pass" if run.returncode == 0 else "fail",
            "rc": run.returncode,
        }
        if counts:
            result["contract_passed"] = int(counts[0])
        if len(counts) > 1:
            result["unit_passed"] = int(counts[1])
        if run.returncode:
            result["diagnostic"] = run.stdout.replace(tmp, "<tmp>").replace(
                str(EVALS), "<evals>"
            )[:1200]
        return result


def trials(root):
    for path in sorted(root.iterdir()):
        file = path / "result.json"
        if path.is_symlink() or file.is_symlink():
            raise ValueError("Refusing symlink in host results")
        if not file.is_file():
            continue
        row = json.loads(file.read_bytes(), object_pairs_hook=unique)
        case = row["case"]
        if (
            case not in RUBRIC
            or row["repeat"] not in (1, 2, 3)
            or path.name != f"{case}-{row['repeat']}"
        ):
            raise ValueError("Invalid trial identifier")
        if row["host"] != root.name:
            raise ValueError("Unexpected host")
        yield path.name, row


def template(row):
    return {
        "sha256": hashlib.sha256(row["answer"].encode("utf-8")).hexdigest(),
        "trusted": False,
        "manual": {name: [None, ""] for name in RUBRIC[row["case"]].split()},
        "extra_reads": None,
    }


def grade(row, review):
    expected = template(row)
    manual = review["manual"]
    if review["sha256"] != expected["sha256"] or set(manual) != set(expected["manual"]):
        raise ValueError("Review does not match the response or rubric")
    for score, citation in manual.values():
        if (
            score not in (0, 1, "NA")
            or not isinstance(citation, str)
            or not citation.strip()
        ):
            raise ValueError("Each judgment needs a score and evidence")
    extra = review["extra_reads"]
    if extra is not None and (
        not isinstance(extra, list) or not set(extra) <= set(row["reads"])
    ):
        raise ValueError("Extra references must appear in observed reads")

    case = row["case"]
    checker = None
    scores = [v[0] for v in manual.values()]
    if row["rc"] or not row["answer"].strip():
        scores.append("NA")
    elif case in COMPILED:
        try:
            files = sources(case, row["answer"])
        except ValueError as error:
            checker = {"status": "fail", "protocol_error": str(error)}
        else:
            if review["trusted"] is True:
                checker = check(case, files)
            else:
                checker = {
                    "status": "unobserved",
                    "reason": "Execution not approved by reviewer",
                }
        scores.append({"pass": 1, "fail": 0, "unobserved": "NA"}[checker["status"]])

    result = {
        k: row.get(k)
        for k in ("host", "case", "repeat", "rc", "reads", "calls", "usage", "seconds")
    }
    result.update(
        expected,
        manual=manual,
        extra_reads=extra,
        checker=checker,
        trusted=review["trusted"] is True and case in COMPILED,
    )
    result["pass"] = False if 0 in scores else None if "NA" in scores else True
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    action = parser.add_mutually_exclusive_group(required=True)
    action.add_argument("--template", action="store_true")
    action.add_argument("--review", type=Path)
    args = parser.parse_args()
    verify(FROZEN)
    rows = dict(trials(args.root.resolve(strict=True)))
    if args.template:
        output = {key: template(row) for key, row in rows.items()}
    else:
        reviews = json.loads(args.review.read_bytes(), object_pairs_hook=unique)
        if set(rows) != set(reviews):
            raise ValueError("Review must cover exactly the available trials")
        output = {key: grade(row, reviews[key]) for key, row in rows.items()}
    print(json.dumps(output, indent=2))


if __name__ == "__main__":
    main()
