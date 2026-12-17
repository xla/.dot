"""Run immutable external contracts after a core-formatting failure.

This separate diagnostic does not alter trial results or format the candidate.
Only score.py-reviewed submissions of the identical recorded content are eligible.
"""
import argparse
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

from score import CORE, HERE, SKILL, digest, inputs, put


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--runs",type=Path,required=True)
    parser.add_argument("--scores",type=Path,default=HERE/"trials.jsonl")
    parser.add_argument("--out",type=Path,default=HERE/"diagnostics.jsonl")
    parser.add_argument("--scratch", type=Path)
    opts=parser.parse_args()
    scratch=(opts.scratch or opts.runs.resolve().parent/"ast-score").resolve()
    scratch.mkdir(mode=0o700,parents=True,exist_ok=True)
    results=[]
    for row in map(json.loads,opts.scores.read_text().splitlines()):
        if row["group"]!="core" or row.get("failure")!="rustfmt":
            continue
        key,case=row["id"],row["case"]
        if case not in CORE or not re.fullmatch(r"[A-Za-z0-9_.-]+", key) or key in (".", ".."):
            raise ValueError("Invalid reviewed job identifier")
        folder=opts.runs/"core"/key/"fixture"
        base,files=inputs(folder,case,row["arm"])
        if digest(base)+":"+digest(files)!=row["signature"]:
            raise ValueError("Fixture changed after review")
        with tempfile.TemporaryDirectory(dir=scratch) as tmp:
            work=Path(tmp)
            put(work/"candidate",files)
            env=dict(PATH=os.environ["PATH"], HOME=tmp, TMPDIR=tmp,
                     RUSTUP_HOME=os.environ.get("RUSTUP_HOME",str(Path.home()/".rustup")))
            prefix=["rustc","--edition","2021"]
            commands=[
                prefix+["--crate-name","candidate","--crate-type","lib",
                        "candidate/src/lib.rs","-o","libcandidate.rlib"],
                prefix+["--test",SKILL/"evals"/case/"contract.rs",
                        "--extern","candidate=libcandidate.rlib","-o","contract"],
                [work/"contract"],
            ]
            (scratch/key).mkdir(exist_ok=True)
            with (scratch/key/"diagnostic.txt").open("w") as log:
                for cmd in commands:
                    run=subprocess.run(cmd,cwd=work,timeout=60,env=env,text=True,
                                       stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
                    log.write(run.stdout)
                    if run.returncode:
                        break
            matches=re.search(r"test result: ok\. (\d+) passed",run.stdout)
            results.append(dict(id=key,signature=row["signature"],checker_rc=row["checker_rc"],
                                contract_rc=run.returncode,passed=int(matches[1]) if matches else 0))
            print(key,run.returncode)
    opts.out.parent.mkdir(parents=True, exist_ok=True)
    opts.out.write_text("".join(json.dumps(r,sort_keys=True)+"\n" for r in results))


if __name__=="__main__":
    main()
