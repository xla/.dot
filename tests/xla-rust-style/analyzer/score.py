"""Review and score completed writing trials. Keep staging and check logs outside the report."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from difflib import unified_diff
from functools import lru_cache
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import time


HERE = Path(__file__).resolve().parent
SKILL = HERE.parent / "frozen/xla-rust-style"
if not SKILL.is_dir():
    SKILL = HERE.parents[2] / ".agents/skills/xla-rust-style"
EXTRA = HERE.parent / "generalisation"
CORE = {
    "shelf": ["--allow", "src/lib.rs", "--allow", "src/shelf.rs"],
    "reserve": ["--allow", "src/lib.rs"],
    "scope": ["--allow-body", "src/bounds.rs::fits"],
}
EXTRAS = {"parcel", "lookup", "relay", "narrow", "derive", "ledger"}
KEYS = ("case", "model", "effort", "repeat", "arm")
IGNORED = {".git", "target", "Cargo.lock"}


def digest(files):
    h = hashlib.sha256()
    for name, content in sorted(files.items()):
        h.update(name.encode() + b"\0" + hashlib.sha256(content).digest())
    return h.hexdigest()


def tree(folder, skip=()):
    if folder.is_symlink() or not folder.is_dir():
        raise ValueError("unsupported directory")
    files = {}
    for directory, subdirs, names in os.walk(folder):
        parent = Path(directory)
        if parent == folder:
            subdirs[:] = [s for s in subdirs if s not in skip]
            names = [s for s in names if s not in skip]
        for name in names + subdirs:
            f = parent / name
            if f.is_symlink() or (not f.is_file() and not f.is_dir()):
                raise ValueError("unsupported link or special file")
        for name in names:
            f = parent / name
            if f.stat().st_size > 1_000_000:
                raise ValueError("non-source artifact or large submission")
            files[f.relative_to(folder).as_posix()] = f.read_bytes()
    return files


@lru_cache(maxsize=1)
def git_template():
    # matrix.py initializes an empty repository before provisioning the skill.
    with tempfile.TemporaryDirectory() as tmp:
        subprocess.run(["git", "init", "-q"], cwd=tmp, check=True)
        return tree(Path(tmp) / ".git")


def inputs(folder, case, arm):
    if folder.is_symlink() or tree(folder / ".git") != git_template():
        raise ValueError("Git administration files changed")
    if case in CORE:
        base = {"src/"+k:v for k,v in tree(SKILL/"evals"/case/"src").items()}
    else:
        base = tree(EXTRA/"cases"/case/"starter")
    files = tree(folder, IGNORED if case in EXTRAS else {".git"})
    skill = {}
    if arm == "on":
        directory = ".agents/skills/xla-rust-style/"
        skill[directory+"SKILL.md"] = (SKILL/"SKILL.md").read_bytes()
        skill.update({directory+"references/"+k:v for k,v in tree(SKILL/"references").items()})
    supplied = {k:v for k,v in files.items() if k == ".agents" or k.startswith(".agents/")}
    if skill != supplied:
        raise ValueError("skill files changed")
    for k in supplied:
        del files[k]
    if case in EXTRAS:
        if "task.md" in files:
            raise ValueError("unexpected task file")
        files["task.md"] = base["task.md"]
    return base, files


def diff(base, files):
    changes = []
    for name in sorted(set(base)|set(files)):
        if base.get(name) == files.get(name):
            continue
        lines = [f.get(name,b"").decode().splitlines() for f in (base,files)]
        changes.extend(unified_diff(*lines, "before/"+name, "after/"+name, n=1, lineterm=""))
    return "\n".join(changes)


def put(root, files):
    root.mkdir()
    for name, data in files.items():
        f=root/name
        f.parent.mkdir(parents=True, exist_ok=True)
        f.write_bytes(data)


def environment(work):
    """Give Cargo a clean home and target without inheriting user settings."""
    return {
        "PATH": os.environ["PATH"],
        "HOME": str(work),
        "TMPDIR": str(work),
        "RUSTUP_HOME": os.environ.get("RUSTUP_HOME", str(Path.home() / ".rustup")),
        "CARGO_HOME": str(work / "cargo"),
        "CARGO_TARGET_DIR": str(work / "target"),
        "CARGO_NET_OFFLINE": "true",
        "CARGO_TERM_COLOR": "never",
        "LANG": "C",
    }


def check_one(job, opts, scratch):
    row, base, files = job
    case = row["case"]
    row = dict(row)
    log = scratch / row["id"]
    log.mkdir(exist_ok=True)
    with tempfile.TemporaryDirectory(dir=scratch) as raw:
        work = Path(raw)
        before = work/"starter"
        after = work/"candidate"
        put(before,base)
        put(after,files)

        rules = CORE.get(case, [])
        if case == "narrow":
            rules = ["--allow-body", "src/fees/mod.rs::quote"]
        audit = subprocess.run([opts.binary, "--baseline", before, *rules, after],
                               cwd=work, capture_output=True, text=True, timeout=45)
        (log/"audit.txt").write_text(audit.stdout+audit.stderr)
        row["ast_rc"]=audit.returncode
        if audit.returncode in (0,1):
            report=json.loads(audit.stdout)
            row["ast"] = {
                **report["summary"],
                "rules": Counter(f["rule"] for f in report["findings"]),
                "additional": sum(c["additional_review_sites"] for c in report["changes"]),
                "removed": sum(c["fewer_review_sites"] for c in report["changes"]),
            }
            row["scope_ok"] = all(c["within_scope"] for c in report["changes"]) if rules else None

        env = environment(work)
        cmd = (["sh", SKILL/"evals/check.sh",case,after] if case in CORE else
               [sys.executable, EXTRA/"run.py","check",case,after])
        start=time.monotonic()
        try:
            result = subprocess.run(cmd,cwd=work,env=env,timeout=240,text=True,
                                    stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
            text = result.stdout
            row["checker_rc"] = result.returncode
        except subprocess.TimeoutExpired:
            text="checker timed out"
            row["checker_rc"] = 124
        row["seconds"] = round(time.monotonic()-start,3)
        (log/"checker.txt").write_text(text)

        passed = [int(n) for n in re.findall(r"test result: ok\. (\d+) passed", text)]
        if case in CORE:
            if passed:
                row["contract_tests"]=passed[0]
            if len(passed)>1:
                row["candidate_tests"]=passed[1]
        else:
            candidates=re.search(r"candidate tests passed: (\d+)", text)
            if candidates:
                row["candidate_tests"]=int(candidates[1])
            if passed:
                row["contract_tests"]=passed[-1]
            if case=="lookup":
                perf=re.search(r"median_ns reference=(\d+) candidate=(\d+) allocations=(\d+)", text)
                if perf:
                    row["performance"]=dict(zip(("reference_ns","candidate_ns","allocations"),
                                                map(int,perf.groups())))
            if case=="derive":
                row["negative_derives"]="five unsupported inputs rejected" in text
        row["pass"]=row["checker_rc"]==0
        if not row["pass"]:
            reasons = [(r"timed out", "timeout"), (r"Diff in |rustfmt", "rustfmt"),
                       (r"out-of-scope|deleted files|changed context|extra top-level|^diff ", "scope"),
                       (r"error\[E|error: could not compile|error: aborting", "compile"),
                       (r"test result: FAILED|panicked at", "behavior")]
            row["failure"]=next((v for pattern,v in reasons if re.search(pattern,text)), "check")
    return row


def main():
    cli=argparse.ArgumentParser(description=__doc__)
    cli.add_argument("--runs",required=True,type=Path)
    cli.add_argument("--binary",type=Path, default=HERE/"target/debug/xla-style-audit")
    cli.add_argument("--out",type=Path,default=HERE/"trials.jsonl")
    cli.add_argument("--scratch",type=Path)
    cli.add_argument("--reviewed",help="reviewed manifest SHA printed during inspection")
    cli.add_argument("--jobs",type=int,choices=range(1,5),default=2)
    opts=cli.parse_args()
    opts.binary=opts.binary.resolve(strict=True)
    opts.runs=opts.runs.resolve(strict=True)
    scratch=(opts.scratch or opts.runs.parent/"ast-score").resolve()
    scratch.mkdir(mode=0o700,parents=True,exist_ok=True)
    records={r["id"]:r for r in map(json.loads,opts.out.read_text().splitlines())} if opts.out.exists() else {}
    manifest={}
    ready={}
    snapshots={}
    reviewed=None
    if opts.reviewed:
        if not re.fullmatch("[0-9a-f]{64}",opts.reviewed):
            cli.error("Expected a SHA-256 review key")
        raw=(scratch/(opts.reviewed+".json")).read_bytes()
        if hashlib.sha256(raw).hexdigest()!=opts.reviewed:
            cli.error("Reviewed manifest was modified")
        reviewed=json.loads(raw)

    for path in sorted(opts.runs.glob("*/*/result.json")):
        group=path.parent.parent.name
        if group not in ("core","extra"):
            continue
        try:
            j=json.loads(path.read_text())
        except json.JSONDecodeError:
            continue  # generator is writing a result
        case=j["case"]
        if case not in (CORE if group=="core" else EXTRAS):
            continue
        key=path.parent.name
        if not re.fullmatch(r"[A-Za-z0-9_.-]+",key) or key!= ".".join(str(j[k]) for k in KEYS):
            raise ValueError("invalid job identifier")
        if reviewed is not None and key not in reviewed:
            continue
        row={k:j[k] for k in KEYS}
        row.update(id=key,group=group,host_rc=j["rc"])
        if j["rc"]!=0:
            records[key]=dict(row, checker_rc=None, failure="host", **{"pass":None})
            continue
        try:
            base,files=inputs(path.parent/"fixture",case,j["arm"])
            snapshot=digest(files)
            signature=digest(base)+":"+snapshot
            if records.get(key,{}).get("signature")==signature:
                continue
            changes=diff(base,files)
        except ValueError as error:
            records[key]=dict(row, checker_rc=None, failure="invalid submission", **{"pass":None})
            print(key, str(error))
            continue
        row.update(signature=signature)
        manifest[key]=signature
        ready[key]=(row,base,files)
        snapshots.setdefault(signature,(key,changes))

    if reviewed is None:
        raw=json.dumps(manifest,sort_keys=True).encode()
        stamp=hashlib.sha256(raw).hexdigest()
        (scratch/(stamp+".json")).write_bytes(raw)
        review=scratch/(stamp+".diff")
        with review.open("w") as f:
            for sig,(key,changes) in snapshots.items():
                print("###", key, sig, file=f)
                print(changes or "(no changes)", file=f)
        print(f"Review {len(snapshots)} unique diffs for {len(ready)} pending jobs in {review}")
        if ready:
            print("--reviewed",stamp)
    else:
        if manifest!=reviewed:
            cli.error("Pending snapshots no longer match. Regenerate review.")
        with ThreadPoolExecutor(opts.jobs) as pool:
            for row in pool.map(lambda j:check_one(j,opts,scratch),ready.values()):
                records[row["id"]]=row
                print(row["id"],row["checker_rc"],row.get("failure",""),flush=True)
    opts.out.parent.mkdir(parents=True,exist_ok=True)
    tmp=opts.out.with_suffix(".tmp")
    tmp.write_text("".join(json.dumps(records[k],sort_keys=True)+"\n" for k in sorted(records)))
    tmp.replace(opts.out)
    print("Total:",len(records),"verified passes:",sum(r.get("pass") is True for r in records.values()))


if __name__=="__main__":
    main()
