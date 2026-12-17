"""Exercise the syntax checks on frozen starters and archived model patches.

No subject code is built or executed. Artifacts contain relative paths and counts.
"""
import argparse
from collections import Counter
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import tempfile
from zipfile import ZipFile

from score import SKILL


ROOT = Path(__file__).resolve().parent
CASES = {
    "shelf": ["--allow", "src/lib.rs", "--allow", "src/shelf.rs"],
    "reserve": ["--allow", "src/lib.rs"],
    "scope": ["--allow-body", "src/bounds.rs::fits"],
}
SAMPLES = [
    ("filament-zone", "filament", "51b30875394e8927eab8a4142d0e00a6c60d01a5",
     "crates/modules/core/src/call.rs"),
    ("meka-dev", "dx", "95955e9d5569c2a625059e4e13c8a2d6c039fe82",
     "collector/src/ingester.rs"),
]


def analyze(binary, path, *opts):
    result = subprocess.run([binary, *opts, path], capture_output=True, check=True)
    return json.loads(result.stdout)


def sample(binary, checkout, sha, source):
    content = subprocess.check_output(["git", "-C", checkout, "show", f"{sha}:{source}"])
    with tempfile.TemporaryDirectory() as folder:
        path = Path(folder) / Path(source).name
        path.write_bytes(content)
        report = analyze(binary, path)
    return {
        "revision": sha,
        "sha256": hashlib.sha256(content).hexdigest(),
        "summary": report["summary"],
        "review_sites": Counter(f["rule"] for f in report["findings"]),
    }


def trial(binary, template, case, patch):
    with tempfile.TemporaryDirectory() as folder:
        shutil.copytree(template / "src", Path(folder) / "src")
        subprocess.run(["git", "apply", "-p1", "-"], cwd=folder, input=patch, check=True)
        with tempfile.TemporaryDirectory() as base:
            shutil.copytree(template / "src", Path(base) / "src")
            report = analyze(binary, folder, "--baseline", base, *CASES[case])
    return {
        "rules": Counter(f["rule"] for f in report["findings"]),
        "changed_files": report["summary"]["changed_files"],
        "additional_review_sites": sum(c["additional_review_sites"] for c in report["changes"]),
        "fewer_review_sites": sum(c["fewer_review_sites"] for c in report["changes"]),
        "blocking": report["summary"]["blocking"],
    }


def main():
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("binary", type=Path)
    args.add_argument("--frozen", type=Path, default=SKILL)
    args.add_argument("--archive", type=Path, default=ROOT.parents[1] / "gpt-6-evidence.zip")
    args.add_argument("--filament", type=Path)
    args.add_argument("--dx", type=Path)
    options = args.parse_args()
    binary = options.binary.resolve(strict=True)
    fixtures = options.frozen / "evals"
    starters = {c: analyze(binary, fixtures / c / "src") for c in CASES}
    reports = {}
    with ZipFile(options.archive) as archive:
        for filename in sorted(archive.namelist()):
            if not filename.endswith("/change.diff"):
                continue
            case = Path(filename).parent.name
            if case not in CASES:
                continue
            template = fixtures / case
            for item in (template / "src").glob("*.rs"):
                if item.read_bytes() != archive.read(f"evals/{case}/src/{item.name}"):
                    raise ValueError(f"The {case} starter differs from the archive")
            reports[Path(filename).parent.as_posix()] = trial(
                binary, template, case, archive.read(filename)
            )
    if not reports:
        raise ValueError("No archived Rust patches found")

    samples = {}
    for org, repo, sha, source in SAMPLES:
        checkout = getattr(options, repo)
        if checkout is not None:
            samples[f"{org}/{repo}"] = sample(binary, checkout, sha, source)

    data = {
        "starters": starters,
        "archive_sha256": hashlib.sha256(options.archive.read_bytes()).hexdigest(),
        "replayed": len(reports),
        "patches": reports,
        "public_samples": samples,
    }
    print(json.dumps(data, sort_keys=True, indent=2))


if __name__ == "__main__":
    main()
