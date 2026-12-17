# Historical replay

Use Python 3.9+, Git and a local Rust 2021 rustfmt. Supply two public checkouts containing the pinned parent and child commits as `RUST_HISTORY_A` and `RUST_HISTORY_B`. If unspecified, the runner probes existing checkouts under `~/src/github.com/*/*` by commit identity. No remote is needed. No paths, patches, account details or repository names are emitted by the comparison.

| Case | Alias | Pinned change | Input | Task |
| --- | --- | --- | --- | --- |
| route | A | `fa00d85` | 1 file | Restore collection lookup without touching adjacent routes |
| balance | B | `4675103` | 1 file | Report both gauges in their original units without changing controls |
| index | A | `afc9ee1` | 3 files | Extend two authorization boundaries, change proof optionality and preserve a signed test fixture |

Each case pins the full revision pair. The runner verifies the first parent, runs `git archive` with an explicit allowlist, and compares each regular member with its blob. It writes a neutral prompt and the necessary Rust parent files into an empty destination. A fresh stage contains no history or target version. Prompts are retrospective task reconstructions. The repositories were present in the original corpus, so these are historical comparisons with possible prior exposure.

## Reproduction

Run the following from this directory. The same runner works under `tests/xla-rust-style/history` without the rest of the validation project.

```sh
python3 run.py selftest
case_name=index
dir=$(mktemp -d)
python3 run.py stage "$case_name" "$dir"
```

Give a fresh candidate only the staged directory. For the treatment condition provide the skill and references as well. Keep the harness, Git checkout, archive, logs, prior submissions and historical change out of the candidate's view. Leave the prompt untouched. Keep candidate answers and traces outside this directory. After the edit, run the following.

```sh
python3 run.py check "$case_name" "$dir"
```

Only share aggregate JSON. Treat the staged files as temporary source code and remove them after grading. The harness itself never modifies a checkout.

## Interpretation

- `pass` requires the expected file set and a normalized source match or a recognized alternative. The balance check accepts separate lookup ordering. The index check recognizes reversed conjunctions and selected borrowed comparisons. The route check compares the complete normalized excerpt.
- `review` means the edit parsed and changed all target files but is outside the recognized forms. Inspect the diff blind for behavioral equivalence, extra changes and consistency. This state does not award a pass.
- `fail` covers incorrect scope, missing edits, no effective textual change or unparsable Rust. Exit 1 indicates a hard failure, 2 a runner error. Exit 0 includes manual-review cases, so consume the JSON status for release decisions.
- `changed_line_f1` compares multisets of exact inserted and deleted lines, including file identity. `edit_site_iou` compares the union and intersection of touched parent line positions, mapping an insertion to its start position. Both describe similarity, never correctness thresholds. `reference_style` and `observed_style` summarize inserted lines and lookup placement. Counts use text heuristics and can include moved code.
- Parsing uses rustfmt on stdin in an isolated directory. The normalization removes formatting whitespace, full-line comments and optional trailing commas in these known excerpts. No candidate code runs. `compiled: false` is deliberate. Dependencies, workspace compilation and runtime semantics are outside this comparison. Equivalent changes can differ from a past implementation.

Control results in `controls.json` cover exact reference, whitespace variation, unchanged source, invalid syntax, extra files and unrelated edits in all three cases. Additional controls verify alternative lookup order, borrowed authorization guards and inverted logic.

## Matched host runs

From this directory, set `runs` to the directory of all 18 trial folders and `skill` to the frozen package. The default manifest is `../manifest.sha256`. Supply `--manifest PATH` when the comparison runs separately.

```sh
python3 -B grade.py "$runs" --skill "$skill" --blind
python3 -B grade.py "$runs" --skill "$skill" --out /tmp/replay-grades.json
```

The expected layout is `{route,balance,index}-{1,2,3}-{on,off}/` with `fixture/` and `result.json` from the matched host launcher. Grading verifies all 18 completion records. The entire package must match the supplied manifest. Each fixture's Git files, subdirectories and permissions must match a fresh empty Git initialization on the grading machine. Every enabled fixture must contain the precise entry point and reference subtree, compared against the frozen copy. Any links, extra files or differences under these host paths abort grading. Controls must lack the skill directory. Only then does the grader omit host files. Unrelated changes elsewhere remain visible to the scope check.

The blind pass groups byte-identical submissions by a truncated SHA-256 of sorted file paths and hashes plus the case. It emits no arm or trial identifier. During the recorded review, the reviewer inspected each distinct non-exact change in memory by content ID before seeing the arm mapping. Review notes in `assessments.json` cover only the eight reviewed variants. Pass a different notes file with `--assessments PATH` for later work. A new signature without an assessment remains unassessed. Keep raw fixtures local and separate from the results.

Trial summaries in `trials.json` report static recognition separately from manual inspection. A consistent review means the visible edits agreed with the task on inspection. No build or runtime claim follows. The mean changed-line F1 was 0.6704 with the skill and 0.5923 without. Six matched pairs tied byte for byte, comprising all route and balance attempts. All three index pairs were closer to the reference with the skill. One control changed the rejection diagnostic without changing the matching assertion. Another added an integration scenario alongside unrelated import churn. These differences come from one task, so they cannot establish an overall model effect.
