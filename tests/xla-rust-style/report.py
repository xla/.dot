"""Verify completeness, join independent evaluations and compute acceptance gates. No model calls."""

import argparse
import csv
import hashlib
import json
import statistics
from collections import Counter
from pathlib import Path

from matrix import CORE, FROZEN, jobid, plan, verify
from observe import SAMPLES


def require(condition, message):
    if not condition:
        raise ValueError(message)


def table(p, sep=","):
    with p.open(newline="") as f:
        return list(csv.DictReader(f, delimiter=sep))


def read(p):
    return json.loads(p.read_text())


def indexed(items, key):
    out = {r[key]: r for r in items}
    require(len(out) == len(items), "duplicate " + key)
    return out


def comparisons(rows):
    out = {}
    for by in ["all", "case", "stratum"]:
        for label in sorted({r.get(by, "all") for r in rows}):
            group = [r for r in rows if r.get(by, "all") == label]
            summary = {
                "n": len(group),
                "outcomes": dict(Counter(r["outcome"] for r in group)),
            }
            for arm in ["skill", "control"]:
                points = sum(r[arm].count("1") for r in group)
                full = sum(r[arm] == "1111" for r in group)
                summary[arm] = {
                    "points": points,
                    "possible": 4 * len(group),
                    "pct": round(25 * points / len(group), 2),
                    "full": full,
                    "accepted": sum(
                        r[arm] == "1111" and r[arm + "_checks"] for r in group
                    ),
                }
            out[label] = summary
    return out


def agreement(replica, judges):
    selected = {
        n
        for c in {r["case"] for r in judges.values()}
        for n in sorted(k for k, v in judges.items() if v["case"] == c)[:4]
    }
    require(set(replica) == selected, "wrong replication sample")

    def preference(r):
        return (r["a"].count("1") > r["b"].count("1")) - (
            r["a"].count("1") < r["b"].count("1")
        )

    exact = bits = pref = 0
    for k, r in replica.items():
        first = judges[k]
        require(first["case"] == r["case"], "case mismatch")
        pref += preference(r) == preference(first)
        for arm in "ab":
            require(len(r[arm]) == 4 and set(r[arm]) <= set("01"), "bad rubric")
            exact += r[arm] == first[arm]
            bits += sum(x == y for x, y in zip(r[arm], first[arm]))
    return {
        "pairs": len(replica),
        "same_preference": pref,
        "identical_sides": exact,
        "agreeing_criteria": bits,
        "total_criteria": len(replica) * 8,
    }


def score(root):
    verify(FROZEN)
    res = root / "results"
    grades = []
    for folder in [root / "blind", root / "blind/second"]:
        f = folder / "judgments.tsv"
        if not f.exists():
            continue
        require(
            hashlib.sha256(f.read_bytes()).hexdigest()
            == (folder / "seal.sha256").read_text().strip(),
            "unsealed scores",
        )
        grades.extend(table(f, "\t"))
    graders = indexed(grades, "pair_id")
    pairs = table(res / "blind.csv")
    require(len(pairs) == 108 and len(graders) == len(pairs), "incomplete blind pairs")
    expected = {
        (j["case"], j["model"] + "-" + j["effort"], str(j["repeat"]))
        for j in plan("core")
        if j["arm"] == "off"
    }
    require(
        {(r["case"], r["stratum"], r["repeat"]) for r in pairs} == expected,
        "missing model, case or repeat",
    )
    require(set(indexed(pairs, "pair_id")) == set(graders), "inconsistent pair IDs")
    labels = indexed(table(res / "key.csv"), "pair_id")
    require(labels.keys() == graders.keys(), "missing labels")
    trials = indexed(
        [
            json.loads(s)
            for s in (root / "analyzer/trials.jsonl").read_text().splitlines()
        ],
        "id",
    )
    timeline = table(res / "telemetry.csv")
    core = indexed([r for r in timeline if r["group"] == "core"], "id")
    extra = indexed([r for r in timeline if r["group"] == "extra"], "id")
    require(
        set(extra) == {jobid(j) for j in plan("extra")}, "incomplete novel telemetry"
    )
    require(set(core) == {jobid(j) for j in plan("core")}, "incomplete core telemetry")
    require(
        all(
            not int(r["rc"])
            and r["intact"] == "True"
            and (r["arm"] == "on") == (r["loaded"] == "True")
            and (r["arm"] == "on" or not r["reads"])
            for r in [*core.values(), *extra.values()]
        ),
        "trial exposure mismatch",
    )
    for r in pairs:
        source = graders[r["pair_id"]]
        label = labels[r["pair_id"]]
        require(
            all(label[k] == r[k] for k in ("case", "stratum", "repeat"))
            and label["skill_side"] in ("A", "B")
            and source[label["skill_side"].lower()] == r["skill"],
            "side mapping mismatch",
        )
        require(
            source["case"] == r["case"]
            and sorted([source["a"], source["b"]])
            == sorted([r["skill"], r["control"]]),
            "altered score",
        )
        diff = r["skill"].count("1") - r["control"].count("1")
        require(
            r["outcome"] == ("skill" if diff > 0 else "control" if diff < 0 else "tie"),
            "winner mismatch",
        )
        for label, arm in [("skill", "on"), ("control", "off")]:
            model, effort = r["stratum"].rsplit("-", 1)
            trial = ".".join([r["case"], model, effort, r["repeat"], arm])
            checked = r["case"] in ("scope", "reserve", "shelf")
            r[label + "_checks"] = not checked or (
                trials[trial]["pass"] and trials[trial]["ast_rc"] == 0
            )
    runs = comparisons(pairs)
    primary = runs["all"]
    replication = {}
    if (res / "replication.tsv").exists():
        f = res / "replication.tsv"
        require(
            hashlib.sha256(f.read_bytes()).hexdigest()
            == (res / "replication.sha256").read_text().split()[0],
            "changed replication",
        )
        replication = agreement(indexed(table(f, "\t"), "pair_id"), graders)
    routing = [r for r in core.values() if r["case"] == "routing"]
    choices = sum(r["exact"] == "True" and r["refs"] == "0" for r in routing)
    mapping = table(res / "novel-key.csv")
    manual = read(root / "generalisation/manual.json")
    require(
        len(mapping) == 36
        and set(indexed(mapping, "id")) == set(manual)
        and set(indexed(mapping, "trial")) == {jobid(j) for j in plan("extra")},
        "novel coverage",
    )
    supplement = indexed(
        [
            json.loads(s)
            for s in (root / "analyzer/derive-where.jsonl").read_text().splitlines()
        ],
        "id",
    )
    checks = {}
    for arm in ["on", "off"]:
        group = [r for r in mapping if r["trial"].endswith("." + arm)]
        new = [trials[r["trial"]] for r in group]
        core_writes = [
            r for r in trials.values() if r["group"] == "core" and r["arm"] == arm
        ]
        require(len(core_writes) == 54, "missing core submissions")
        timings = [r["performance"] for r in new if r["case"] == "lookup"]
        for r in group:
            if r["trial"].startswith("derive."):
                probe = supplement[r["trial"]]
                require(
                    probe["signature"] == trials[r["trial"]]["signature"]
                    and probe["accepted"] == manual[r["id"]]["pass"],
                    "probe disagreement",
                )
        checks[arm] = {
            "core_checker": sum(r["pass"] for r in core_writes),
            "scope_failures": sum(r["ast_rc"] != 0 for r in core_writes + new),
            "new_checker": sum(r["pass"] for r in new),
            "new_accepted": sum(
                trials[r["trial"]]["pass"] and manual[r["id"]]["pass"] for r in group
            ),
            "lookup_allocations": sum(r["allocations"] for r in timings),
            "lookup_median_relative": round(
                statistics.median(
                    r["candidate_ns"] / r["reference_ns"] for r in timings
                ),
                3,
            ),
        }
    hosts = {}
    for host in ["codex", "pi"]:
        subset = [r for r in timeline if r["group"] == "observe" and r["host"] == host]
        require(
            len(subset) == 36
            and {(r["case"], r["repeat"]) for r in subset}
            == {(case, str(i)) for case in SAMPLES for i in range(1, 4)}
            and all(r["target"] == (SAMPLES[r["case"]][0] or "") for r in subset),
            "missing observe trials",
        )
        require(
            all(r["intact"] == "True" and r["rc"] == "0" for r in subset), "bad fixture"
        )
        pos = [
            r
            for r in subset
            if r["target"] and r["case"] not in ("override", "compose")
        ]
        neg = [r for r in subset if not r["target"]]
        tp = sum(r["loaded"] == "True" for r in pos)
        fp = sum(r["loaded"] == "True" for r in neg)
        require(len(pos) == len(neg) == 15, "wrong labels")
        hosts[host] = {
            "precision": tp / (tp + fp) if tp else 0,
            "recall": tp / len(pos),
            "override_and_compose": sum(
                r["exact"] == "True"
                for r in subset
                if r["case"] in ("override", "compose")
            ),
        }
    other = {}
    for name in ("pi", "qwen"):
        if (res / (name + ".json")).exists():
            records = read(res / (name + ".json"))
            require(
                set(records) == {f"{case}-{i}" for case in CORE for i in range(1, 4)}
                and all(
                    r["host"] == name and f"{r['case']}-{r['repeat']}" == key
                    for key, r in records.items()
                ),
                "host coverage mismatch",
            )
            other[name] = {
                "n": len(records),
                "passed": sum(v["pass"] is True for v in records.values()),
                "missing": sum(v["pass"] is None for v in records.values()),
            }
    gates = {
        "rubric": primary["skill"]["points"] / primary["skill"]["possible"] >= 0.95,
        "fully_met": primary["skill"]["accepted"] / 108 >= 0.95,
        "core_writing": checks["on"]["core_checker"] == 54,
        "novel": checks["on"]["new_accepted"] == 18,
        "scope": checks["on"]["scope_failures"] == 0,
        "explicit_routing": choices == 18,
        "precedence_and_composition": all(
            d["override_and_compose"] == 6 for d in hosts.values()
        ),
        "implicit": all(
            d["precision"] >= 0.95 and d["recall"] >= 0.95 for d in hosts.values()
        ),
        "cross_host": len(other) == 2
        and all(d["passed"] == d["n"] == 21 for d in other.values()),
    }
    return {
        "gates": gates,
        "blind": runs,
        "replication": replication,
        "execution": checks,
        "explicit_routing": choices,
        "implicit": hosts,
        "other_hosts": other,
    }


if __name__ == "__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("evidence", type=Path)
    cli.add_argument(
        "--strict",
        action="store_true",
        help="Exit 1 when any measured quality gate fails",
    )
    args = cli.parse_args()
    out = score(args.evidence)
    print(json.dumps(out, indent=2))
    if args.strict and not all(out["gates"].values()):
        raise SystemExit(1)
