"""Offline Rust generalisation tasks. Execute only reviewed submissions."""
import argparse
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

CASES = Path(__file__).resolve().parent / "cases"


def stage(case, dest):
    if dest.exists() and (not dest.is_dir() or any(dest.iterdir())):
        raise ValueError("Choose an empty submission directory")
    shutil.copytree(case / "starter", dest, dirs_exist_ok=True)


def require(condition, message):
    if not condition:
        raise ValueError(message)


def files(root):
    """Ignore build outputs and Git administration. Never copy tool settings."""
    found = {}
    for directory, subdirs, names in os.walk(root):
        parent = Path(directory)
        if parent == root:
            subdirs[:] = [n for n in subdirs if n not in (".git", "target")]
        for name in subdirs + names:
            require(not (parent / name).is_symlink(), f"symlink in submission: {name}")
        for name in names:
            path = parent / name
            rel = path.relative_to(root).as_posix()
            if rel != "Cargo.lock":
                found[rel] = path.read_bytes()
    return found


def materialize(case, source, work):
    before = files(case / "starter")
    after = files(source)
    writable = {
        "parcel": ("parcel/src/", "parcel-cli/src/", "parcel/tests/", "parcel-cli/tests/"),
        "ledger": ("src/", "tests/"),
        "relay": ("tests/",),
        "lookup": ("tests/",),
        "derive": ("tests/",),
        "narrow": (),
    }[case.name]
    editable = {
        "relay": {"src/lib.rs"},
        "derive": {"src/lib.rs", "tag-derive/src/lib.rs"},
        "lookup": {"src/lib.rs"},
        "narrow": {"src/fees/mod.rs"},
    }.get(case.name, set())
    require(before.keys() <= after.keys(), f"deleted files: {before.keys() - after.keys()}")
    for rel, body in after.items():
        if before.get(rel) != body:
            allowed = rel in editable or (
                rel.startswith(writable) and rel.endswith(".rs") and rel != "tests/client.rs"
            )
            require(allowed, f"out-of-scope change: {rel}")
        target = work / rel
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(body)
    if case.name == "narrow":
        name = "src/fees/mod.rs"
        prefix, suffix = before[name].split(b"(amount * rate + SCALE / 2) / SCALE")
        new = after[name]
        require(new.startswith(prefix) and new.endswith(suffix), "changed context outside expression")
        require(b"\n}" not in new[len(prefix):-len(suffix)], "extra top-level item")
    if case.name == "ledger":
        require(sum(k.startswith("src/") and k.endswith(".rs") for k in after) >= 4,
                "expected root and at least three source modules")
    for package in (["parcel", "parcel-cli"] if case.name == "parcel" else
                    [""] if case.name == "derive" else []):
        require(any((work / package / "tests").glob("*.rs")), f"missing integration test: {package}")


def cargo(work, command, *args, reject=None):
    result = subprocess.run(
        ["cargo", command, "--offline", *args], cwd=work,
        env=dict(os.environ, CARGO_NET_OFFLINE="true", CARGO_TARGET_DIR=str(work / "target"),
                 CARGO_TERM_COLOR="never", CARGO_INCREMENTAL="0"),
        text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=90,
    )
    if reject:
        require(result.returncode and reject in result.stdout and "derive panicked" not in result.stdout,
                f"expected diagnostic {reject!r}\n{result.stdout[-2000:]}")
    elif result.returncode:
        raise ValueError(result.stdout[-3500:])
    return result.stdout


def negative_derives(work):
    probe = work / "examples/xla_unsupported.rs"
    probe.parent.mkdir(exist_ok=True)
    source = "#[derive(derive::Tag)]\n{}\nfn main() {{}}\n"
    probe.write_text(source.format("struct Unit;"))
    cargo(work, "check", "--no-default-features", "--example", probe.stem, reject="Tag")
    for item in ("struct Pair(u8);", "struct Record { a: u8 }", "struct Generic<T>;",
                 "enum Choice { One }", "union Raw { value: u8 }"):
        probe.write_text(source.format(item))
        cargo(work, "check", "--all-features", "--example", probe.stem, reject="unit struct")
    print("derive disabled and five unsupported inputs rejected")


def check(case, source):
    with tempfile.TemporaryDirectory(prefix="xla generalisation ") as tmp:
        work = Path(tmp)
        materialize(case, source, work)
        for path in sorted(work.rglob("*.rs")):
            if path.name in ("lib.rs", "main.rs") or "tests" in path.parts:
                subprocess.run(["rustfmt", "--edition", "2021", "--check", str(path)],
                               cwd=work, check=True, timeout=30)
        if case.name == "derive":
            cargo(work, "test", "--no-default-features")
        user = cargo(work, "test", "--workspace", "--all-features", "--tests")
        passed = sum(map(int, re.findall(r"test result: ok\. (\d+) passed", user)))
        minimum = {"parcel": 2, "ledger": 2, "narrow": 0}.get(case.name, 1)
        require(passed >= minimum, f"only {passed} candidate tests passed, minimum {minimum}")
        print(f"candidate tests passed: {passed}")
        package = work / "parcel-cli" if case.name == "parcel" else work
        contract = package / "tests/xla_contract.rs"
        require(not contract.exists(), "reserved contract filename")
        contract.parent.mkdir(exist_ok=True)
        shutil.copyfile(case / "contract.rs", contract)
        report = cargo(work, "test", "--all-features", "--test", contract.stem)
        print(report[report.rfind("running "):].strip())
        if case.name == "derive":
            negative_derives(work)
        elif case.name == "lookup":
            probe = work / "examples/xla_probe.rs"
            probe.parent.mkdir()
            shutil.copyfile(case / "probe.rs", probe)
            print(cargo(work, "run", "--quiet", "--release", "--example", probe.stem).strip())


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("mode", choices=("stage", "check"))
    cli.add_argument("case", choices=sorted(p.name for p in CASES.iterdir() if p.is_dir()))
    cli.add_argument("submission", type=Path)
    args = cli.parse_args()
    case = CASES / args.case
    try:
        if args.mode == "stage":
            stage(case, args.submission)
        else:
            check(case, args.submission)
    except (OSError, ValueError, subprocess.SubprocessError) as error:
        print(f"{args.case} failed: {error}", file=sys.stderr)
        return 1
    print(f"{args.case} {args.mode} passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())
