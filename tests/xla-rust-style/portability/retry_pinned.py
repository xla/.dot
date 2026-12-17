"""Recheck only the missing 2026-04-13 macOS nightly formatter with an external archive."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import subprocess
import tempfile

import native
import run


NAME = "nightly-2026-04-13-aarch64-apple-darwin"
URL = "https://static.rust-lang.org/dist/2026-04-13/rustfmt-nightly-aarch64-apple-darwin.tar.xz"
SHA = "7d24afd40fe711d9e87417116e9454220217efd06301f3c35186dbb298af77a2"
MEMBER = "rustfmt-nightly-aarch64-apple-darwin/rustfmt-preview/bin/rustfmt"


def prepare(root, archive):
    compiler = Path(run.run("rustup", "which", "--toolchain", NAME, "rustc").stdout.strip())
    lib = compiler.parent.parent / "lib"
    manifest = (lib / "rustlib/multirust-channel-manifest.toml").read_text()
    stanza = manifest.split("[pkg.rustfmt-preview.target.aarch64-apple-darwin]", 1)[1].split("\n[", 1)[0]
    if f'xz_url = "{URL}"' not in stanza or f'xz_hash = "{SHA}"' not in stanza:
        raise ValueError("Installed distribution manifest mismatch")
    if run.sha(archive) != SHA:
        raise ValueError("Formatter archive checksum mismatch")
    bin_dir = root / "bin"
    bin_dir.mkdir()
    (root / "lib").symlink_to(lib, target_is_directory=True)
    (bin_dir / "rustc").symlink_to(compiler)
    formatter = bin_dir / "rustfmt"
    with formatter.open("xb") as dest:
        subprocess.run(["tar", "-xOf", archive, MEMBER], stdout=dest, check=True, timeout=60)
    formatter.chmod(0o500)
    versions = {name: run.run(bin_dir / name, "--version").stdout.strip()
                for name in ("rustc", "rustfmt")}
    if not all("14196dbfa" in version for version in versions.values()):
        raise ValueError("Compiler and formatter must match the pinned revision")
    return bin_dir, versions


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--archive", required=True, type=Path)
    parser.add_argument("--skill", type=Path, default=native.SKILL)
    parser.add_argument("--out", type=Path, default=Path("retry-pinned.json"))
    args = parser.parse_args()
    skill = args.skill.absolute()
    native.load(skill)
    expected = {name[2:]: digest for digest, name in
                (line.split("  ", 1) for line in (run.HERE.parent / "manifest.sha256").read_text().splitlines())}
    run.validate(skill, expected)
    with tempfile.TemporaryDirectory(prefix="pinned-nightly-") as tmp:
        root = Path(tmp)
        bin_dir, versions = prepare(root, args.archive.resolve(strict=True))
        env = dict(HOME=tmp, PATH=os.environ["PATH"], GIT_CONFIG_NOSYSTEM="1",
                   CARGO_NET_OFFLINE="true", LC_ALL="C")
        skills, jobs = {}, []
        try:
            for profile in run.PROFILES:
                installed = run.prepare(skill, root / profile, profile, env)
                skills[profile] = installed
                if profile == "read-only" and not run.freeze(installed):
                    raise ValueError("Write probe succeeded")
                run.validate(installed, expected)
                for case in run.CASES:
                    spec = dict(toolchain=NAME, profile=profile, case=case, edition="2021", probe="checker")
                    jobs.append((spec, bin_dir, versions, installed, root, env))
            with ThreadPoolExecutor(3) as pool:
                rows = list(pool.map(run.probe, jobs))
            for installed in skills.values():
                run.validate(installed, expected)
        finally:
            if "read-only" in skills:
                run.thaw(skills["read-only"])
        report = dict(official_url=URL, archive_sha256=SHA, manifest_sha256=native.MANIFEST,
                      versions=versions, results=rows, installed_globally=False,
                      network_disabled_by_host=os.getenv("CODEX_SANDBOX_NETWORK_DISABLED") == "1")
        args.out.write_text(json.dumps(report, indent=2).replace(tmp, "<workspace>") + "\n")
        passed = sum(r["status"] == "pass" for r in rows)
        print(versions, f"{passed}/{len(rows)} passed")
        return int(passed != 18)


if __name__ == "__main__":
    raise SystemExit(main())
