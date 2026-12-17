"""Replay only the three pinned Rust 2021 fixtures using a native compiler and linker."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile


HERE = Path(__file__).resolve().parent
SKILL = HERE.parent / "frozen/xla-rust-style"
if not SKILL.is_dir():
    SKILL = HERE.parents[2] / ".agents/skills/xla-rust-style"

MANIFEST = "f19d7b5361c1c8cd2beb0a9c13aef58f3b1bf5fc6e27318559bc83d2707f6280"
PATCHES = {
    "shelf": "e141d01b049ef3569bb3b5891e73f2eecff9fb7d612d83bd44849898e0eb0d54",
    "reserve": "b36cc6d7dabf903d01d35fe8a368987e7a3f4a711ff4f35f77105c481ddd33aa",
    "scope": "7d728b398381a7758e258695d8b0fdb8e13ddf38f9b45885d63138ff0be4397e",
}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def pinned(path, expected, crlf):
    require(path.is_file() and not path.is_symlink(), f"Missing or linked input: {path.name}")
    contents = path.read_bytes()
    data = contents.replace(b"\r\n", b"\n")
    if data != contents:
        require(data.replace(b"\n", b"\r\n") == contents, f"Mixed line endings: {path.name}")
        crlf.append(path.name)
    require(hashlib.sha256(data).hexdigest() == expected, f"Hash mismatch: {path.name}")
    return data


def load(skill):
    # Retain verified bytes in memory. Never compile files directly from the checkout.
    crlf = []
    manifest = pinned(HERE.parent / "manifest.sha256", MANIFEST, crlf)
    entries = {}
    for line in manifest.decode("utf-8").splitlines():
        digest, name = line.split("  ./", 1)
        entries[name] = pinned(skill / name, digest, crlf)
    actual = set()
    for path in skill.rglob("*"):
        require(not path.is_symlink(), "Linked skill entry")
        if not path.is_dir():
            actual.add(path.relative_to(skill).as_posix())
    require(actual == entries.keys(), "Unexpected skill files")
    patches = {case: pinned(HERE / "fixtures" / (case + ".diff"), sha, crlf)
               for case, sha in PATCHES.items()}
    return entries, patches, len(crlf)


def apply_patch(files, patch):
    """Apply the pinned one-hunk-per-file subset with exact line and context checks."""
    lines = patch.splitlines(keepends=True)
    while lines:
        match = re.fullmatch(rb"--- starter/(src/[a-z]+\.rs)\n", lines.pop(0))
        require(match is not None, "Unexpected patch header")
        name = match[1].decode("ascii")
        require(lines.pop(0) == f"+++ candidate/{name}\n".encode(), "Patch path mismatch")
        hunk = re.fullmatch(rb"@@ -(\d+),(\d+) \+(\d+),(\d+) @@\n", lines.pop(0))
        require(hunk is not None, "Unexpected hunk header")
        start, old_count, target, new_count = map(int, hunk.groups())
        source = files.get(name, b"").splitlines(keepends=True)
        index = max(start - 1, 0)
        require(index == target - 1 and index <= len(source), "Hunk position mismatch")
        require((name in files) == (start > 0), "Unexpected file creation")
        before, after = [], []
        while lines and not lines[0].startswith(b"--- "):
            line = lines.pop(0)
            require(line[:1] in (b" ", b"+", b"-"), "Unexpected hunk line")
            if line[:1] != b"+":
                before.append(line[1:])
            if line[:1] != b"-":
                after.append(line[1:])
        require((len(before), len(after)) == (old_count, new_count), "Hunk length mismatch")
        require(source[index:index + old_count] == before, "Hunk context mismatch")
        source[index:index + old_count] = after
        files[name] = b"".join(source)


def run(work, *args):
    result = subprocess.run(args, cwd=work, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                            stderr=subprocess.STDOUT, timeout=90)
    text = result.stdout.decode("utf-8", errors="replace")
    if result.returncode:
        raise ValueError(f"{Path(args[0]).name} exited {result.returncode}\n{text[-1800:]}")
    return text.strip()


def suite(work, rustc, name, source, expected, *extra):
    executable = work / (name + (".exe" if os.name == "nt" else ""))
    run(work, rustc, "--edition", "2021", "--test", source, *extra, "-o", executable)
    text = run(work, executable)
    require(f"test result: ok. {expected} passed; 0 failed;" in text, f"Unexpected {name} result")
    return expected


def check(root, rustc, rustfmt, case, entries, patch):
    prefix = f"evals/{case}/"
    files = {name[len(prefix):]: data for name, data in entries.items()
             if name.startswith(prefix + "src/")}
    apply_patch(files, patch)
    files["contract.rs"] = entries[prefix + "contract.rs"]
    work = root / case
    (work / "src").mkdir(parents=True)
    for name, data in files.items():
        (work / name).write_bytes(data)
    lib = work / "src/lib.rs"
    run(work, rustfmt, "--edition", "2021", "--check", lib)
    run(work, rustc, "--edition", "2021", "--crate-name", "candidate", "--crate-type", "lib",
        lib, "-o", "libcandidate.rlib")
    contracts = suite(work, rustc, "contracts", "contract.rs", 2, "--extern",
                      "candidate=libcandidate.rlib")
    units = 0 if case == "scope" else suite(work, rustc, "units", lib, 3)
    require(all((work / name).read_bytes() == data for name, data in files.items()),
            "Materialized sources changed")
    return dict(status="pass", rustfmt=True, contracts=contracts, units=units)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--skill", type=Path, default=SKILL)
    parser.add_argument("--out", type=Path)
    args = parser.parse_args()
    result = dict(platform=sys.platform, edition=2021, manifest_sha256=MANIFEST,
                  patch_sha256=PATCHES, cases={})
    try:
        entries, patches, crlf = load(args.skill)
        result.update(verified_files=len(entries), crlf_normalized=crlf)
        rustc, rustfmt = shutil.which("rustc"), shutil.which("rustfmt")
        if not rustc or not rustfmt:
            raise FileNotFoundError("Missing rustc or rustfmt on PATH")
        with tempfile.TemporaryDirectory(prefix="native Rust ") as tmp:
            root = Path(tmp).resolve()
            result["rustc"] = run(root, rustc, "--version")
            result["rustfmt"] = run(root, rustfmt, "--version")
            for case, patch in patches.items():
                try:
                    row = check(root, rustc, rustfmt, case, entries, patch)
                except (ValueError, OSError, subprocess.TimeoutExpired) as error:
                    row = dict(status="fail", error=str(error).replace(str(root), "<tmp>"))
                result["cases"][case] = row
        result["status"] = "pass" if all(r["status"] == "pass" for r in result["cases"].values()) else "fail"
    except (ValueError, OSError, subprocess.TimeoutExpired) as error:
        result.update(status="blocked", error=str(error))
    report = json.dumps(result, indent=2, sort_keys=True) + "\n"
    if args.out:
        args.out.write_bytes(report.encode("utf-8"))
    print(report, end="")
    return {"pass": 0, "fail": 1, "blocked": 2}[result["status"]]


if __name__ == "__main__":
    sys.exit(main())
