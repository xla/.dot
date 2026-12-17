#!/usr/bin/env python3
"""Replay the frozen skill and probe Rust editions. Only run trusted snapshots."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
CASES = ("shelf", "reserve", "scope")
PROMPTS = set(CASES) | {"layout", "routing", "boundaries", "review"}
PROFILES = ("copy", "spaces", "symlink", "checkout", "read-only", "allowlist")
TOOLS = ("sh", "cat", "awk", "diff", "head", "grep", "dirname", "mktemp", "rm", "cc", "ld",
         "xcrun", "as", "gcc", "clang", "rustc", "rustfmt")


def run(*args, cwd=None, env=None, ok=True):
    out = subprocess.run(args, cwd=cwd, env=env, stdout=subprocess.PIPE,
                         stderr=subprocess.STDOUT, text=True, timeout=75)
    if ok and out.returncode:
        raise RuntimeError(f"{args[0]} exited {out.returncode}: {out.stdout[:700]}")
    return out


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def fingerprint(root):
    return {str(f.relative_to(root).as_posix()): sha(f) for f in sorted(root.rglob("*"))
            if f.is_file() and ".git" not in f.relative_to(root).parts}


def validate(skill, expected):
    if fingerprint(skill) != expected:
        raise ValueError("The package differs from the supplied manifest")
    name = skill.name
    if name != "xla-rust-style" or not (skill / "SKILL.md").read_text().startswith(
            f"---\nname: {name}\n"):
        raise ValueError("Skill name and entry point must agree")
    prompts = {f.parent.name for f in (skill / "evals").glob("*/task.md") if f.read_text().strip()}
    if prompts != PROMPTS:
        raise ValueError("Unexpected or missing prompts")
    targets = set()
    for file in skill.rglob("*.md"):
        for item in re.findall(r"\[[^\]]*\]\(([^)]+)\)", file.read_text()):
            link = Path(item.split("#")[0])
            if link.is_absolute() or not (file.parent / link).is_file():
                raise ValueError(f"Broken or non-portable link in {file.name}: {item}")
            targets.add((file.parent / link).resolve().relative_to(skill.resolve()))
    if targets != {Path("evals", name, "task.md") for name in PROMPTS} | {
            p.relative_to(skill) for p in (skill / "references").glob("*.md")}:
        raise ValueError("The entry point or rubric omits a reference or prompt")
    return {"files": len(expected), "prompts": len(prompts), "linked_targets": len(targets)}


def prepare(package, root, profile, env):
    target = root / ("install with spaces" if profile == "spaces" else "skills") / package.name
    target.parent.mkdir(parents=True)
    if profile == "symlink":
        target.symlink_to(shutil.copytree(package, root / "source" / package.name),
                          target_is_directory=True)
    elif profile == "checkout":
        repo = root / "snapshot"
        shutil.copytree(package, repo / package.name)
        run("git", "init", "-q", cwd=repo, env=env)
        run("git", "add", "--", package.name, cwd=repo, env=env)
        run("git", "-c", "user.name=Offline check", "-c", "user.email=check@example.invalid",
            "commit", "-qm", "Freeze isolated skill", cwd=repo, env=env)
        run("git", "clone", "-q", "--no-hardlinks", repo, target.parent, env=env)
        if subprocess.run(["git", "status", "--porcelain"], cwd=target.parent, env=env,
                          capture_output=True, timeout=30, check=True).stdout:
            raise ValueError("Checkout is dirty")
    else:
        shutil.copytree(package, target)
    return target


def freeze(root):
    for path in [root, *root.rglob("*")]:
        path.chmod(path.stat().st_mode & ~0o222)
    try:
        with (root / ".write-probe").open("x"):
            pass
    except PermissionError:
        return True
    (root / ".write-probe").unlink()
    return False


def thaw(root):
    for path in [root, *root.rglob("*")]:
        path.chmod(path.stat().st_mode | 0o200)


def toolchain(name):
    compiler = Path(run("rustup", "which", "--toolchain", name, "rustc").stdout.strip())
    formatter = compiler.with_name("rustfmt" + compiler.suffix)
    return compiler.parent, {t.stem: run(t, "--version").stdout.strip() if t.is_file() else None
                             for t in (compiler, formatter)}


def paths(bin_dir, root, profile):
    if profile != "allowlist":
        return str(bin_dir) + os.pathsep + os.environ["PATH"]
    local = root / "commands"
    local.mkdir()
    for name in TOOLS:
        exe = bin_dir / name if name.startswith("rust") else shutil.which(name)
        if exe and Path(exe).is_file():
            (local / name).symlink_to(exe)
    return str(local)


def candidate(skill, case, parent, env):
    dst = parent / "candidate with spaces" if parent.name == "spaces" else parent / "candidate"
    shutil.copytree(skill / "evals" / case / "src", dst / "src", copy_function=shutil.copyfile)
    thaw(dst)  # copytree preserves directory modes from a read-only installation.
    run("patch", "-f", "-s", "-p1", "-i", HERE / "fixtures" / (case + ".diff"), cwd=dst, env=env)
    return dst


def edition_probe(skill, case, work, env, src, edition):
    contract = skill / "evals" / case / "contract.rs"
    status = {"probe": "edition", "edition": edition, "source_adapted": False}
    compiler = ["rustc", "--edition", edition, "--crate-name", "candidate", "--crate-type", "lib",
                src / "lib.rs", "-o", "libcandidate.rlib"]
    check = run(*compiler, cwd=work, env=env, ok=False)
    if check.returncode:
        status["unchanged_error"] = check.stdout[:350]
        if edition == "2024" and "edition" in check.stdout and ("unstable" in check.stdout or "latest edition supported" in check.stdout):
            return dict(status, status="unsupported")
        if edition != "2018" or case != "shelf" or "TryFrom" not in check.stdout:
            raise ValueError(check.stdout[:500])
        # Source and contract rely on TryFrom in the 2021 prelude.
        module = src / "shelf.rs"
        module.write_text("use std::convert::TryFrom;\n" + module.read_text().replace(
            "mod tests {", "mod tests {\n    use std::convert::TryFrom;"))
        copy = work / "contract.rs"
        copy.write_text("use std::convert::TryFrom;\n" + contract.read_text())
        contract = copy
        run(*compiler, cwd=work, env=env)
        status["source_adapted"] = True
    tests = [("api", contract, ["--extern", "candidate=libcandidate.rlib"])]
    if case != "scope":
        tests.append(("unit", src / "lib.rs", []))
    for name, file, extra in tests:
        exe = work / name
        run("rustc", "--edition", edition, "--test", file, *extra, "-o", exe, cwd=work, env=env)
        result = run(exe, cwd=work, env=env)
        status[name] = count_tests(result.stdout)[0]
    return dict(status, status="pass")


def count_tests(output):
    counts = [int(v) for v in re.findall(r"test result: ok\. (\d+) passed", output)]
    if not counts or not all(counts):
        raise ValueError("No passing tests reported")
    return counts


def probe(job):
    spec, bin_dir, versions, skill, parent, env = job
    with tempfile.TemporaryDirectory(dir=parent) as d:
        # Keep working area, HOME and compiler outputs outside the installed copy.
        work = Path(d) / spec["profile"]
        work.mkdir()
        home, tmp = work / "home", work / "scratch"
        home.mkdir()
        tmp.mkdir()
        env = dict(env, HOME=str(home), TMPDIR=str(tmp))
        case = spec["case"]
        dst = None
        try:
            dst = candidate(skill, case, work, env)
            env["PATH"] = paths(bin_dir, work, spec["profile"])
            if spec["probe"] == "edition":
                return {**spec, **edition_probe(skill, case, work, env, dst / "src", spec["edition"])}
            if spec["profile"] == "read-only" and not freeze(dst):
                return dict(spec, status="blocked", error="candidate write probe succeeded")
            if not versions["rustfmt"]:
                return dict(spec, status="blocked", error="rustfmt not installed in toolchain")
            before = fingerprint(dst)
            shell = ["sh"]
            script = skill / "evals/check.sh"
            cwd = home
            if spec["probe"] == "rbash":
                shell = ["bash", "--noprofile", "--norc", "-r"]
                cwd = script.parent
                script = "check.sh"
            result = run(*shell, script, case, dst, cwd=cwd, env=env, ok=False)
            if result.returncode:
                label = "unsupported" if spec["probe"] == "rbash" and "restricted" in result.stdout else "fail"
                return dict(spec, status=label, error=result.stdout[:500], exit=result.returncode)
            counts = count_tests(result.stdout)
            if counts[0] != 2 or len(counts) != (1 if case == "scope" else 2):
                raise ValueError("Unexpected number of test groups")
            if fingerprint(dst) != before or list(tmp.glob("xla-rust-style.*")):
                raise ValueError("Checker mutated the submission or leaked temporary files")
            return dict(spec, status="pass", api=counts[0], unit=counts[1] if len(counts) > 1 else 0)
        except (ValueError, OSError, RuntimeError, subprocess.TimeoutExpired) as e:
            return dict(spec, status="fail", error=str(e)[:650])
        finally:
            if dst and spec["profile"] == "read-only":
                thaw(dst)


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--skill", required=True, type=Path)
    ap.add_argument("--manifest", type=Path, default=HERE.parent / "manifest.sha256")
    ap.add_argument("--out", type=Path, default=Path("portability.json"))
    ap.add_argument("--toolchain", action="append", help="Installed toolchain, repeatable")
    ap.add_argument("--jobs", type=int, default=3)
    ap.add_argument("--strict", action="store_true", help="Require every declared probe")
    args = ap.parse_args()
    package = args.skill.absolute()
    expected = {path[2:]: digest for digest, path in
                (line.split("  ", 1) for line in args.manifest.read_text().splitlines())}
    if any(p.is_symlink() for p in package.rglob("*")):
        raise ValueError("Embedded symlinks are outside this isolated snapshot")
    report = {"host": [platform.system(), platform.machine(), platform.release()],
              "sandbox": os.getenv("CODEX_SANDBOX"),
              "network_disabled_by_host": os.getenv("CODEX_SANDBOX_NETWORK_DISABLED") == "1",
              "manifest_sha256": sha(args.manifest), "source": validate(package, expected),
              "installations": {}, "toolchains": {}, "results": []}
    names = args.toolchain or [line.split()[0] for line in
                               run("rustup", "toolchain", "list").stdout.splitlines()]
    if not names:
        raise SystemExit("No installed Rust toolchain")
    with tempfile.TemporaryDirectory(prefix="portable-") as tmp:
        root = Path(tmp)
        env = dict(HOME=tmp, PATH=os.environ["PATH"], GIT_CONFIG_NOSYSTEM="1",
                   CARGO_NET_OFFLINE="true", LC_ALL="C")
        skills, jobs = {}, []
        for profile in PROFILES:
            try:
                skill = prepare(package, root / profile, profile, env)
                if profile == "read-only" and not freeze(skill):
                    thaw(skill)
                    report["installations"][profile] = dict(status="blocked", error="write probe succeeded")
                    continue
                skills[profile] = skill
                report["installations"][profile] = dict(status="pass", **validate(skill, expected))
            except (OSError, RuntimeError, ValueError) as exc:
                report["installations"][profile] = dict(status="fail", error=str(exc))
        for name in names:
            bin_dir, versions = toolchain(name)
            report["toolchains"][name] = versions
            for profile, skill in skills.items():
                for case in CASES:
                    row = dict(toolchain=name, profile=profile, case=case, edition="2021", probe="checker")
                    jobs.append((row, bin_dir, versions, skill, root, env))
                    if profile == "copy":
                        for edition in ("2018", "2021", "2024"):
                            jobs.append((dict(row, probe="edition", edition=edition),
                                         bin_dir, versions, skill, root, env))
                        if name == names[0] and shutil.which("bash"):
                            jobs.append((dict(row, probe="rbash"), bin_dir, versions, skill, root, env))
        try:
            with ThreadPoolExecutor(args.jobs) as pool:
                report["results"] = list(pool.map(probe, jobs))
            for skill in skills.values():
                validate(skill, expected)
        finally:
            if "read-only" in skills:
                thaw(skills["read-only"])
        serialized = json.dumps(report, indent=2).replace(str(root), "<workspace>")
    args.out.write_text(serialized + "\n")
    rows = report["results"]
    for k in ("checker", "edition", "rbash"):
        print(k, dict(Counter(r["status"] for r in rows if r["probe"] == k)))
    all_rows = rows + list(report["installations"].values())
    failed = any(r["status"] == "fail" or
                 (args.strict and (r["status"] != "pass" or r.get("source_adapted")))
                 for r in all_rows)
    return int(failed or not any(r["probe"] == "checker" and r["status"] == "pass" for r in rows))


if __name__ == "__main__":
    sys.exit(main())
