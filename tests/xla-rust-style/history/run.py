#!/usr/bin/env python3
"""Blindly stage and compare pinned public Rust history. No external lookups."""
import argparse
from collections import Counter
from difflib import SequenceMatcher
from functools import lru_cache
import io
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tarfile
import tempfile

CASES = {
    "route": (
        "A",
        "a6525c075e0825e0aa605d2fb49058f9feae9d03",
        "fa00d8530d3ce84c58c9bff5ae8a259f4a24b171",
        "crates/modules/core",
        ("src/query.rs",),
        """The GET endpoint for the campaign collection fails when called without an
ID. Make it return the list of campaigns. Keep individual campaign lookup,
filters, RPC methods and all other endpoints unchanged."""),
    "balance": (
        "B",
        "b980674b8ab8ca0aa6fcddcfef4cbe3f2619dd77",
        "4675103c778288245d6f4ac304cecab1b5860277",
        "execution",
        ("src/treasurer.rs",),
        """Both account-balance gauges incorrectly report near-zero values. The
upstream balances already use the units advertised by the metrics. Fix
both gauges while preserving the missing-balance fallback, existing labels,
fetch concurrency, change detection and trade controls."""),
    "index": (
        "A",
        "f0cb11fc0cb78d490a10f4e275159ab2e5dca87b",
        "afc9ee1448fd494ebf39c8fb34a3050a6696538d",
        "crates/modules/core",
        ("src/call.rs", "src/segment.rs", "tests/integration.rs"),
        """Allow a campaign's creator to start indexing and post a segment, even
when no indexer has been assigned. Keep the registered indexer's existing
permissions. Reject other senders and preserve phase checks, duplicate
protection, state changes and events. Accept segments with or without a
proof. Keep the existing signed integration fixture working."""),
}
NOTE = """

This is a Rust 2021 source excerpt. Change only the supplied Rust files.
The full workspace and its dependencies are intentionally absent. Do not
create a project, fetch dependencies or modify this task file.
"""


def git(root, *args):
    result = subprocess.run(["git", "-C", str(root), *args], stdout=subprocess.PIPE,
                            stderr=subprocess.DEVNULL, timeout=20,
                            env={**os.environ, "GIT_NO_LAZY_FETCH": "1",
                                 "GIT_NO_REPLACE_OBJECTS": "1", "GIT_TERMINAL_PROMPT": "0"})
    if result.returncode:
        raise ValueError("Required Git object unavailable")
    return result.stdout


@lru_cache(maxsize=None)
def locate(alias, parent, target):
    key = "RUST_HISTORY_" + alias
    if key in os.environ:
        candidates = [Path(os.environ[key]).expanduser()]
    else:
        candidates = [p.parent for p in (Path.home() / "src/github.com").glob("*/*/.git")]
    for root in candidates:
        try:
            if git(root, "rev-parse", "--verify", target + "^").decode().strip() == parent:
                git(root, "cat-file", "-e", parent + "^{commit}")
                return root
        except ValueError:
            pass
    raise ValueError(f"Set {key} to a local checkout containing the pinned pair")


@lru_cache(maxsize=None)
def snapshot(case, after=False):
    alias, parent, target, prefix, paths, _ = CASES[case]
    repo = locate(alias, parent, target)
    commit = target if after else parent
    wanted = {prefix + "/" + name: name for name in paths}
    raw = git(repo, "archive", "--format=tar", commit, "--", *wanted)
    contents = {}
    with tarfile.open(mode="r:", fileobj=io.BytesIO(raw)) as archive:
        for member in archive:
            if member.name in wanted and member.isfile():
                blob = archive.extractfile(member).read()
                if git(repo, "cat-file", "blob", commit + ":" + member.name) != blob:
                    raise ValueError("Git archive altered an input file")
                contents[wanted[member.name]] = blob
    if set(contents) != set(paths):
        raise ValueError("Git archive missing required files")
    return contents


def task(case):
    return (CASES[case][-1] + NOTE).encode()


def stage(case, dest):
    files = snapshot(case)
    if dest.is_symlink() or (dest.exists() and (not dest.is_dir() or any(dest.iterdir()))):
        raise ValueError("Need an absent or empty destination")
    dest.mkdir(mode=0o700, parents=True, exist_ok=True)
    for name, blob in files.items():
        path = dest / name
        path.parent.mkdir(exist_ok=True)
        path.write_bytes(blob)
    (dest / "task.md").write_bytes(task(case))
    return {"case": case, "staged": len(files), "task": "task.md"}


def parse_rust(raw):
    # Parse without traversing modules, executing code or using repository settings.
    with tempfile.TemporaryDirectory() as work:
        result = subprocess.run(["rustfmt", "--edition", "2021", "--emit", "stdout",
                                 "--config", "skip_children=true"], cwd=work, input=raw,
                                stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=20)
    if result.returncode:
        raise ValueError("Rust 2021 parsing failed")
    return result.stdout.decode()


def compact(text):
    # Compare the known excerpts after formatting. Keep quoted strings intact.
    text = re.sub(r'(?m)^\s*//[^\n]*$', '', text)
    return re.sub(r'"(?:\\.|[^"\\])*"|\s+|,(?=\s*[})\]])',
                  lambda m: m[0] if m[0].startswith('"') else '', text)


def balance_key(text):
    # Lookup order is a style observation. Compare labels and uses after alpha-renaming.
    lookups = []
    text = re.sub(r"\((\w+\.0)\)(?=\.as_u64\()", r"\1", text)

    def save(m):
        lookups.append((m[1], compact(m[2])))
        return ''

    rest = re.sub(r'\blet\s+(\w+)\s*=\s*(\*?\s*\w+_balances\s*\.[^;]+);', save, text)
    if len(lookups) != 2 or len(set(name for name, _ in lookups)) != 2:
        return None
    by_name = dict(lookups)
    rest = re.sub(r'\b\w+\b', lambda m: by_name.get(m[0], m[0]), rest)
    return sorted(by_name.values()), compact(rest)


def index_key(text, parent):
    # Recognize the original guard and common borrowed alternatives. Everything
    # outside either predicate must still match the reference after normalization.
    pattern = re.compile(r'(fn(?:index_campaign|post_segment)\([^{}]+\{[^{}]*?(?:.*?;)?if)([^;{}]+)\{')

    def guards(s):
        found = []

        def save(m):
            found.append(m[2])
            return m[1] + '<guard>{'

        return pattern.sub(save, compact(s)), found

    _, before = guards(parent)
    rest, conditions = guards(text)
    if len(before) != 2 or len(conditions) != 2:
        return None
    for old, guard in zip(before, conditions):
        parts = guard.split('&&')
        if len(parts) != 2:
            return None

        def is_owner(term):
            sides = term.split('!=')
            return len(sides) == 2 and set(sides) in (
                {'*sender', 'campaign.campaigner'}, {'sender', '&campaign.campaigner'})

        def is_indexer(term):
            sides = term.split('!=')
            return term == '(' + old + ')' or (len(sides) == 2 and
                    set(sides) == {'campaign.indexer.as_ref()', 'Some(sender)'})

        if not any(is_owner(a) and is_indexer(b) for a, b in (parts, reversed(parts))):
            return None
    return rest


def compare(case, before, actual, ref):
    matches = {k: compact(actual[k]) == compact(ref[k]) for k in ref}
    if case == "balance":
        key = "src/treasurer.rs"
        lhs, rhs = balance_key(actual[key]), balance_key(ref[key])
        matches[key] |= lhs is not None and lhs == rhs
    if case == "index":
        key = "src/call.rs"
        lhs = index_key(actual[key], before[key])
        rhs = index_key(ref[key], before[key])
        matches[key] |= lhs is not None and lhs == rhs
    return list(matches.values())


def delta(before, after):
    edits, touched, inserts = Counter(), set(), []
    for name, raw in before.items():
        left = raw.decode().splitlines()
        right = after[name].decode().splitlines()
        for op, i, j, k, end in SequenceMatcher(None, left, right, autojunk=False).get_opcodes():
            if op == 'equal':
                continue
            touched.update((name, line) for line in range(i, max(i+1, j)))
            for kind, lines in [('-', left[i:j]), ('+', right[k:end])]:
                edits.update((name, kind, line) for line in lines)
            inserts.extend(right[k:end])
    features = dict(inserted=len(inserts), deleted=sum(edits.values())-len(inserts),
                    blank=sum(not s.strip() for s in inserts),
                    comments=sum(s.lstrip().startswith('//') for s in inserts),
                    unwraps=sum(s.count('.unwrap(') for s in inserts),
                    long_lines=sum(len(s) > 100 for s in inserts))
    return edits, touched, features


def check(case, directory):
    before, ref = snapshot(case), snapshot(case, True)
    scope = set(before) | {"task.md"}
    files = list(directory.rglob("*"))
    allowed_dirs = {p for name in scope for p in Path(name).parents}
    if (directory.is_symlink() or any(f.is_symlink() or not (f.is_file() or f.is_dir())
                                      or (f.is_dir() and f.relative_to(directory) not in allowed_dirs)
                                      for f in files)
            or {f.relative_to(directory).as_posix() for f in files if f.is_file()} != scope
            or (directory / "task.md").read_bytes() != task(case)):
        return dict(case=case, status='fail', reason='scope')
    result = {name: (directory / name).read_bytes() for name in before}
    expected_files = {k for k in before if before[k] != ref[k]}
    changed = {k for k in before if before[k] != result[k]}
    summary = dict(case=case, expected_files=len(expected_files), changed_files=len(changed),
                   exact=result == ref, compiled=False)
    if changed != expected_files:
        return dict(summary, status='fail', reason='missing_change')
    try:
        parsed = [{name: parse_rust(raw) for name, raw in data.items()}
                  for data in (before, result, ref)]
    except ValueError:
        return dict(summary, status='fail', reason='syntax')
    checks = compare(case, *parsed)
    target, original, reference_style = delta(before, ref)
    submitted, actual, style = delta(before, result)
    summary.update(reference_style=reference_style, observed_style=style,
                   changed_line_f1=round(2*sum((target & submitted).values()) /
                                         (sum(target.values())+sum(submitted.values())), 4),
                   edit_site_iou=round(len(original & actual)/len(original | actual), 4),
                   normalized_files_matched=sum(checks))
    if case == 'balance':
        for group, data in [(reference_style, ref), (style, result)]:
            text = next(iter(data.values())).decode()
            locations = [m.start() for m in re.finditer(r'\*\w+_balances\b', text)]
            group["paired_lookups"] = len(locations) == 2 and text[locations[0]:locations[1]].count(';') == 1
    if any(compact(parsed[0][k]) == compact(parsed[1][k]) for k in changed):
        return dict(summary, status="fail", reason="no_effective_change")
    return dict(summary, status="pass" if all(checks) else "review")


def selftest():
    results = {}
    for case in CASES:
        with tempfile.TemporaryDirectory() as temp:
            dest = Path(temp)
            stage(case, dest)
            controls = {"unchanged_rejected": check(case, dest)["status"] == "fail"}
            ref = snapshot(case, True)
            for key, value in ref.items():
                (dest / key).write_bytes(value)
            verified = check(case, dest)
            controls["exact_accepted"] = (verified['status'] == 'pass' and verified['exact']
                                           and verified["changed_line_f1"] == verified["edit_site_iou"] == 1)
            example = dest / next(iter(ref))
            example.write_bytes(b"\n" + ref[next(iter(ref))])
            varied = check(case, dest)
            controls["nonexact_accepted"] = varied["status"] == "pass" and not varied["exact"]
            example.write_bytes(ref[next(iter(ref))] + b"\nfn extra() {}\n")
            controls["unrelated_edit_flagged"] = check(case, dest)["status"] == "review"
            if case == "balance":
                # Keep the earlier lookup ordering while fixing both metric expressions.
                original = next(iter(snapshot(case).values())).decode()
                varied = re.sub(r"\([ ]*(\w+\.0) / [^;]+?\)\)\.", r"\1.", original)
                example.write_text(varied)
                metric = check(case, dest)
                controls["alternate_order_accepted"] = (
                    metric["status"] == "pass" and not metric["observed_style"]["paired_lookups"])
            if case == "index":
                # Exercise reversed guard order and borrowed options.
                code = next(iter(ref.values())).decode()
                varied = re.sub(r"if \(campaign\.indexer[^{}]+?\n[ ]*\{",
                                "if &campaign.campaigner != sender && "
                                "campaign.indexer.as_ref() != Some(sender) {", code)
                example.write_text(varied)
                auth = check(case, dest)
                controls["borrowed_guard_accepted"] = (
                    auth["status"] == "pass" and auth["observed_style"]["unwraps"] == 0)
                example.write_text(varied.replace("!= Some(sender)", "== Some(sender)"))
                controls["wrong_guard_flagged"] = check(case, dest)["status"] == "review"
            example.write_text("fn broken(\n")
            controls["syntax_rejected"] = check(case, dest).get("reason") == "syntax"
            example.write_bytes(ref[next(iter(ref))])
            (dest / "unrelated.rs").touch()
            controls["extra_file_rejected"] = check(case, dest).get("reason") == "scope"
            results[case] = controls
    passed = all(all(val.values()) for val in results.values())
    return {"status": "pass" if passed else "fail", "controls": results}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    ops = parser.add_subparsers(dest="op", required=True)
    for op in ["stage", "check"]:
        p = ops.add_parser(op)
        p.add_argument("case", choices=sorted(CASES))
        p.add_argument("directory", type=Path)
    ops.add_parser("selftest")
    args = parser.parse_args()
    try:
        if args.op == "stage":
            result = stage(args.case, args.directory)
        elif args.op == "check":
            result = check(args.case, args.directory)
        else:
            result = selftest()
    except (OSError, subprocess.SubprocessError, ValueError, tarfile.TarError) as error:
        print(json.dumps({"error": str(error) if type(error) is ValueError else type(error).__name__}))
        return 2
    print(json.dumps(result, sort_keys=True))
    return 1 if result.get("status") == "fail" else 0


if __name__ == "__main__":
    sys.exit(main())
