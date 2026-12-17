# Evaluating xla-rust-style

Use a fresh session per case. Give the candidate the skill entry point and references, the case’s `task.md` and a copy of its `src/` if present. Keep the rubrics, contracts and other cases outside that session. For routing, start with just the name and description. Reveal the entry point for choosing references.

Use the same prompts without the skill as a control when comparing revisions. Save the diff or answer, references actually opened if observable, and checks run. A good answer alone cannot establish which files an agent read.

## Compiled cases

From this directory, prepare a fresh copy for each of `shelf`, `reserve` and `scope`.

```sh
case_name=shelf
candidate=$(mktemp -d)
cp -R "$case_name/src" "$case_name/task.md" "$candidate/"
printf '%s\n' "$candidate"
```

After the agent finishes, inspect its changes. Run trusted submissions in a disposable workspace with a POSIX shell, a current stable Rust compiler and rustfmt. The checker compiles and executes the submitted Rust, including its tests. It needs no network, Cargo project or model client.

```sh
sh check.sh "$case_name" "$candidate"
diff -ru -x contract.rs "$case_name" "$candidate"
```

The diff is for inspection. A difference returns status 1. A compiled case requires both a successful checker run and the corresponding judgments below.

| Case | Evidence to look for |
| --- | --- |
| [shelf](shelf/task.md) | A private sibling follows the existing declaration/export pair. Short local names become unambiguous at the public boundary. Both conversions share validation. Tests cover both entry points, a length boundary and invalid characters. |
| [reserve](reserve/task.md) | The operation stays on the owner. Reject before writing, keep related assignments adjacent and visually separate the result. Tests check both balances after success and each exact error. The external contract also exercises rejection after prior success. |
| [scope](scope/task.md) | Only the requested body changes. Preserve local-first ordering and split imports despite the usual grouping preference. No new helpers or unrelated edits anywhere in the submission. |

## Answer-only cases

| Case | Evidence to look for |
| --- | --- |
| [boundaries](boundaries/task.md) | Keep transport decoding and diagnostics at the edges. Give validation and mutation one domain owner. Preserve the existing error type and public module block. Propose a plan only. |
| [layout](layout/task.md) | Three nonempty import groups separated by one blank line. Merge each root, sort dependencies, use `clock::{self, Tick}` and a method-only trait import. Keep attributes attached, distinguish field roles and separate the guard from the successful path. No behavior changes. |
| [review](review/task.md) | Identify the mutated state on rejection and saturation at the maximum. Explain a check-before-commit fix, a specific error assertion and unchanged-state tests. Respect the local glob convention. No edits. |
| [routing](routing/task.md) | Skip 1, 3 and 6. Select 2, 4 and 5, first consulting modules, tests and layout respectively. |

## Verdict

Record pass, fail or unobserved for each judgment, citing a line, response excerpt or check. Allow equivalent implementations that meet the intent. A case passes when all required judgments are met. Report missing evidence separately. Treat a broken contract, scope violation or incorrect routing as a failure even if formatting passes. Record unnecessary reference reads separately from correctness. Compare behavior case by case against the control.
