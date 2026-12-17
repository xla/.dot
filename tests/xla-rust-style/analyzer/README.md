# Rust style analyzer

This optional validator reads ordinary Rust source files with `syn` and retains source locations. It does not compile or execute the submitted code. It runs independently of the skill and model host.

## Run

Run these commands in this directory with dependencies cached, or run `cargo fetch --locked` before working offline.

```sh
cargo build --locked --offline
cargo test --locked --offline
cargo fmt --check
cargo clippy --locked --offline --all-targets -- -D warnings

skill=../frozen/xla-rust-style
test -d "$skill" || skill=../../../.agents/skills/xla-rust-style
target/debug/xla-style-audit "$skill/evals/scope/src"
target/debug/xla-style-audit --baseline "$skill/evals/scope/src" \
    --allow-body bounds.rs::fits /path/to/candidate/src
target/debug/xla-style-audit --baseline "$skill/evals/shelf/src" \
    --allow lib.rs --allow shelf.rs /path/to/candidate/src
```

Use the executable under `$CARGO_TARGET_DIR/debug` when building to a separate target directory. Each input can be a source tree or a single file. Use slash-separated paths relative to the input root with the allowlist options. When comparing two single files, the candidate filename identifies the pair.

- Exit 0 means analysis completed without a blocking finding. Review suggestions are allowed.
- Exit 1 indicates a parse failure in the candidate or a change outside an explicit allowlist. The report is written as JSON to stdout in either case.
- Exit 2 indicates invalid arguments or an unreadable or unsupported input. Inspect the JSON error on stderr.

When either allowlist option is present, every changed file must be allowed. A body exception requires exactly one matching function or method in each file. The bytes before and after its body, including its signature and braces, must be identical. A changed signature, appended item, or second matching function fails. The checker compares regular-file contents for Rust **and** other files. It excludes directories named `.git`, `target` and `node_modules`, rejects symlinks and special files, and ignores filesystem metadata. Stage only the intended project files. It cannot prove that a requested change was made.

## Read the report

`summary` aggregates totals. `files` provides per-source measurements. `findings` provides the family, rule, severity, path and applicable 1-based line. `changes` records changed files and byte sizes. Reports omit code snippets and full input roots. Relative filenames can still contain private information.

| Family | Signal | Interpretation |
| --- | --- | --- |
| Imports | Band order and empty lines, dependency ordering, repeated roots | Applies to contiguous private module-scope imports with a single leading root. Comments and conditional imports split runs. |
| Spacing | Extra blank lines between statements, success touching a mutation | The tail check recognizes `Ok` after an assignment or a short list of mutating method names. Comments between statements suppress the check. |
| Exports | Paired or grouped exports, separated declarations, conditional gates | Both paired and grouped forms occur in the corpus. Confirm feature semantics with a build. |
| Names | Module prefix repeated in a type or function | A public protocol may intentionally use that spelling. |
| Visibility | Public module plus re-export, changes to syntactically public names, fields, methods and use trees | Compare intended API boundaries. This approximation cannot establish effective reachability, signature compatibility or semver compatibility. |
| Tests | Placement of inline test modules and redundant test-name prefixes | Existing harnesses may establish a different style. |
| Cleanup | Immediate binding return, repeated conversions or clones, `Ok(value?)` | Verify ownership, lifetime and error-conversion requirements with type-aware tools and human review. |
| Churn | Added, modified and deleted files, optional exact body scope | Only an explicit scope restriction makes churn blocking. |

With a baseline, `additional_review_sites` and `fewer_review_sites` compare per-rule counts within each changed file. A change that fixes one site and introduces another of the same kind can cancel. Public-name changes are reported separately. A missing metric is zero. Parse failures do not provide usable style measurements. The parser cannot resolve imports, expand macros or select active conditional branches. Treat all `review` findings as candidates for inspection, with the local project taking precedence. Compilation, linting, behavioral contracts and the human rubric remain separate checks.

## Calibration

The separate evidence directory includes `replay.json` for the three frozen starters, 43 archived Rust submissions and two small public source samples. These are separate from new model trials. To reproduce the archive portion, use Python 3.9+, Git and the external archive.

```sh
python3 -B replay.py target/debug/xla-style-audit --archive /path/to/gpt-6-evidence.zip
```

Pass `--filament /path/to/filament` and `--dx /path/to/dx` for the two optional local Git samples. The script uses pinned revisions and retains only hashes, counts and rule names. It checks each starter against the archived inputs before applying the corresponding diff in a disposable directory.

All 43 historical submissions parsed and satisfied the file or function scope restrictions. Among 18 reservation samples the checker found one missing blank line before the success expression, the previously documented second-round Terra high miss. All 13 narrow fixes retained the four existing import observations and introduced none. The 12 shelf changes and 18 reservations changed public names by design. Two historical rustfmt failures were outside the AST checks. A naming observation on the Filament sample illustrates why these measurements should not decide acceptance by themselves.

The evidence file `test-results.json` captures 16 integration checks on four installed Rust toolchains. Tests cover deliberately changed scope, invalid syntax, alias changes, comments, non-ASCII input, nested modules and project-specific conventions. Stable Cargo used its existing cache. The other Cargo versions used a temporary directory source created from the same lockfile with `cargo vendor --locked --offline`, because Cargo 1.81 could not use the newer registry index cache directly.

## Score writing trials

[score.py](score.py) accepts the `core` and `extra` directories created under a single runs root by [matrix.py](../matrix.py). It skips answer-only tasks. Run on the host that created the fixtures so the empty Git template matches. First run the six staging tests, then preview the pending changes.

```sh
python3 -B -m unittest -v test_score
python3 -B score.py --runs /private/work/runs --binary target/debug/xla-style-audit \
    --out /private/work/trials.jsonl
```

Read the printed diff before executing anything. The scoring and diagnostic commands below compile and execute submitted Rust, including procedural macros and tests. Use trusted inputs and an isolated environment. The checker creates disposable directories and sets Cargo offline but does not provide a security sandbox.

```sh
key=REVIEWED_SHA256
python3 -B score.py --runs /private/work/runs --binary target/debug/xla-style-audit \
    --out /private/work/trials.jsonl --reviewed "$key" --jobs 3
python3 -B diagnose.py --runs /private/work/runs --scores /private/work/trials.jsonl \
    --out /private/work/diagnostics.jsonl
python3 -B probe_derive.py --runs /private/work/runs --scores /private/work/trials.jsonl \
    --out /private/work/derive-where.jsonl
python3 -B verify.py --scores /private/work/trials.jsonl \
    --diagnostics /private/work/diagnostics.jsonl --probe /private/work/derive-where.jsonl
```

The review key binds each job ID to the starter and submitted file contents. Matching submissions share a diff but run independently. The scorer checks the provisioned skill and Git files byte for byte before excluding them. For the six additional tasks it restores the omitted task description in the temporary copy and ignores top-level build output and the generated Cargo lockfile. A changed snapshot invalidates a pending review. Repeat the two scoring steps to process newly completed trials. Keep one scoring process per results file. Use a fresh results file after changing checkers, toolchains or the analyzer.

Raw diffs, manifests, logs and temporary builds stay under a sibling `ast-score` directory beside the runs root by default. A separate `--scratch` directory can be supplied to the scorer. Keep it private. Trial evidence in `trials.jsonl` contains only job metadata, content digests, measurements and verdicts.

- `pass` tracks the unchanged skill checker `evals/check.sh` or [additional checker](../generalisation/run.py) exit code. A null verdict means a host failure or invalid staging. `failure` is a best-effort label.
- `ast_rc` and `ast` are independent of that verdict. `scope_ok` applies to the three core tasks and the narrow edit. The remaining tasks use their checker’s own file constraints. `ast.additional` counts net new review sites per file and rule, excluding changes to public names.
- `performance` records lookup probe timings in nanoseconds and measured allocations. Timings reflect the host and concurrent workload. `negative_derives` records completion of the unsupported-input checks.
- `diagnose.py` records the immutable external contract on unchanged, previously reviewed core submissions blocked by formatting. It preserves the original failing verdict in `trials.jsonl`.
- `probe_derive.py` separately tests the valid non-generic declaration `struct Marker where u8: Copy;` in submissions that passed the original derive checker. A hand-written implementation establishes that the declaration and assertion work on the active compiler. The post-hoc probe preserves the original verdict.
- `verify.py` checks complete coverage against the planned writing trials, unique IDs, unchanged skill files, checker and AST status consistency, and matching diagnostic and probe snapshots. This step reads only recorded evidence and local source files. Run it once all jobs finish.
