"""Test a non-generic unit struct with a where clause after the original scoring.

Use only the reviewed and scored snapshot. Keep the additional result separate.
"""
import argparse
import json
from pathlib import Path
import re
import subprocess
import tempfile

from score import HERE, digest, environment, inputs, put


PROBE = """#[derive(derive::Tag)]
struct Marker where u8: Copy;

#[test]
fn tag_for_non_generic_unit_struct() {
    const TAG: &str = Marker::TAG;
    assert_eq!(TAG, "Marker");
}
"""


def check_control(scratch):
    # Establish that the exact declaration is legal on the active compiler.
    with tempfile.TemporaryDirectory(dir=scratch) as tmp:
        work = Path(tmp)
        source = PROBE.replace("#[derive(derive::Tag)]", "")
        source += 'impl Marker { pub const TAG: &\'static str = "Marker"; }\n'
        (work / "probe.rs").write_text(source)
        for cmd in (["rustc", "--edition", "2021", "--test", "probe.rs", "-o", "control"],
                    [work / "control"]):
            subprocess.run(cmd, cwd=work, env=environment(work), timeout=60, check=True,
                           stdout=subprocess.DEVNULL)


def check(row, runs, scratch):
    key = row["id"]
    if not re.fullmatch(r"derive\.[A-Za-z0-9_.-]+", key):
        raise ValueError("Invalid derive job identifier")
    base, files = inputs(runs / "extra" / key / "fixture", "derive", row["arm"])
    if digest(base) + ":" + digest(files) != row["signature"]:
        raise ValueError("Derive fixture changed after review")
    with tempfile.TemporaryDirectory(dir=scratch) as tmp:
        work = Path(tmp)
        put(work / "candidate", files)
        probe = work / "candidate/tests/xla_where_clause.rs"
        probe.parent.mkdir(exist_ok=True)
        with probe.open("x") as source:
            source.write(PROBE)
        cmd = ["cargo", "test", "--offline", "--all-features", "--test", probe.stem]
        run = subprocess.run(cmd, cwd=work / "candidate", env=environment(work), timeout=90,
                             text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        (scratch / key).mkdir(exist_ok=True)
        (scratch / key / "where-clause.txt").write_text(run.stdout)
    rejected = "error: Tag requires a non-generic unit struct" in run.stdout
    passed = run.returncode == 0 and "test result: ok. 1 passed" in run.stdout
    return dict(id=key, signature=row["signature"], checker_rc=row["checker_rc"],
                probe_rc=run.returncode, accepted=passed, rejected_as_nonunit=rejected,
                control_passed=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs", type=Path, required=True)
    parser.add_argument("--scores", type=Path, default=HERE / "trials.jsonl")
    parser.add_argument("--out", type=Path, default=HERE / "derive-where.jsonl")
    parser.add_argument("--scratch", type=Path)
    args = parser.parse_args()
    scratch = (args.scratch or args.runs.resolve().parent / "ast-score").resolve()
    scratch.mkdir(mode=0o700, parents=True, exist_ok=True)
    check_control(scratch)
    rows = []
    for row in map(json.loads, args.scores.read_text().splitlines()):
        if row["case"] != "derive" or row["pass"] is not True:
            continue
        result = check(row, args.runs, scratch)
        rows.append(result)
        print(row["id"], result["probe_rc"], flush=True)
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text("".join(json.dumps(r, sort_keys=True) + "\n" for r in rows))


if __name__ == "__main__":
    main()
