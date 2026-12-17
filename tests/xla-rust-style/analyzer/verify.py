"""Verify final writing-trial evidence without executing models or submissions."""
import argparse
from collections import Counter
import hashlib
import json
from pathlib import Path
import sys

from score import HERE, SKILL

sys.path.insert(0, str(HERE.parent))
import matrix


def require(condition, message):
    if not condition:
        raise ValueError(message)


def indexed(file):
    rows = {}
    for row in map(json.loads, file.read_text().splitlines()):
        key = row["id"]
        require(key not in rows, f"Duplicate result for {key}")
        rows[key] = row
    return rows


def check_records(trials, diagnostics, probes):
    expected = {
        matrix.jobid(job): group
        for group in ("core", "extra")
        for job in matrix.plan(group)
        if job["case"] in matrix.WRITES
    }
    mismatch = sorted(expected.keys() ^ trials.keys())
    require(not mismatch, f"Writing trial set differs from plan by {len(mismatch)}: {mismatch[:3]}")
    checks = set()
    derives = set()
    cases = {}
    for key, row in sorted(trials.items()):
        group = row["group"]
        case = row["case"]
        require(matrix.jobid(row) == key and expected[key] == group, f"Job mismatch for {key}")
        verdict = row["pass"]
        if verdict is None:
            require(row["checker_rc"] is None, f"Unexpected checker result for {key}")
        else:
            require(verdict is (row["checker_rc"] == 0), f"Verdict mismatch for {key}")
            require(row["ast_rc"] in (0, 1), f"Incomplete AST report for {key}")
            require(bool(row["ast_rc"]) == bool(row["ast"]["blocking"]),
                    f"AST status mismatch for {key}")
            if verdict:
                require(row["contract_tests"] > 0, f"Missing passing contract for {key}")
                if case == "lookup":
                    require(row["performance"]["allocations"] == 0, f"Allocation result for {key}")
                if case == "derive":
                    require(row["negative_derives"], f"Missing negative derives for {key}")
                    derives.add(key)
                    probe = probes[key]
                    require(probe["signature"] == row["signature"], f"Probe snapshot mismatch for {key}")
                    require(probe["control_passed"] and probe["checker_rc"] == 0,
                            f"Missing control or primary verdict for {key}")
                    require(probe["accepted"] == (probe["probe_rc"] == 0),
                            f"Derive probe status mismatch for {key}")
        if group == "core" and row.get("failure") == "rustfmt":
            checks.add(key)
            result = diagnostics[key]
            require(result["signature"] == row["signature"], f"Diagnostic snapshot mismatch for {key}")
            require(result["checker_rc"] == row["checker_rc"], f"Diagnostic verdict mismatch for {key}")
        counts = cases.setdefault(case, {}).setdefault(row["arm"], Counter())
        counts["trials"] += 1
        counts["checker_passed"] += verdict is True
        counts["unscored"] += verdict is None
        counts["ast_blocked"] += row.get("ast_rc") == 1
        counts["with_new_advisories"] += row.get("ast", {}).get("additional", 0) > 0
    require(diagnostics.keys() == checks, "Unexpected diagnostic rows")
    require(probes.keys() == derives, "Unexpected derive probe rows")
    return cases


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scores", type=Path, default=HERE / "trials.jsonl")
    parser.add_argument("--diagnostics", type=Path, default=HERE / "diagnostics.jsonl")
    parser.add_argument("--probe", type=Path, default=HERE / "derive-where.jsonl")
    opts = parser.parse_args()
    matrix.verify(SKILL)
    record = HERE / "test-results.json"
    if record.is_file():
        for name, expected in json.loads(record.read_text())["sha256"].items():
            require(hashlib.sha256((HERE / name).read_bytes()).hexdigest() == expected,
                    f"Analyzer changed since test record: {name}")
    rows = indexed(opts.scores)
    diagnoses = indexed(opts.diagnostics)
    probes = indexed(opts.probe)
    cases = check_records(rows, diagnoses, probes)
    print(json.dumps({
        "analyzer_hashes_verified": record.is_file(),
        "writing_trials": len(rows),
        "checker_passed": sum(r["pass"] is True for r in rows.values()),
        "diagnostic_contracts_passed": sum(r["contract_rc"] == 0 for r in diagnoses.values()),
        "supplemental_derive": {"accepted": sum(r["accepted"] for r in probes.values()),
                                "tested": len(probes)},
        "unscored": sum(r["pass"] is None for r in rows.values()),
        "cases": cases,
    }, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()
