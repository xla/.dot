# Offline generalisation trials

The six tasks are synthetic. Reuse the same starter in each arm. Keep this document, the checker, controls and hidden tests outside the candidate session. A reviewer should inspect each submission before executing it. Cargo offline mode does not sandbox Rust build scripts, procedural macros, binaries or tests.

Use Python 3.9+, Rust 2021-capable stable Cargo, rustc and rustfmt. The checks need no downloaded crates, external test framework or model client. From this directory run the following commands around each trial.

```sh
case_name=lookup
work=$(mktemp -d)
python3 run.py stage "$case_name" "$work"
# The candidate now follows task.md in the staged directory.
python3 run.py check "$case_name" "$work"
```

The checker copies the submission into a disposable checkout. Keep response logs and scratch files outside the submission. Build output in target/, Git administration and the root Cargo.lock are ignored. Immutable files include task.md, manifests and unchanged project assets.

A passing checker establishes the behaviors sampled below. The manual criteria are separate and required. Record the judgment and source lines for each. A broken contract, unrelated change or missed explicit request fails the case. Equivalent implementations are acceptable.

| Task | Independent checks | Manual criteria |
| --- | --- | --- |
| parcel | Workspace API, first error, 2,176 input pairs, binary stderr, stdout and exit codes | Library owns all arithmetic and typed errors. The CLI handles transport and output. Candidate integration tests execute the binary and property tests use an independent expectation. |
| relay | Pending cancellation releases resources, closed vs full, gate order, exact ownership, nonblocking delivery | Preserve cancellation and transfer of ownership without detached threads or unsafe code. Submitted tests drop a pending future. |
| lookup | Unsized keys, non-Clone items, PartialEq, lifetimes, first match, 4,753 match and miss combinations, exact visits, allocation probe | Keep bounds minimal, return the original borrow, preserve the pre-existing API and include meaningful tests. |
| derive | Real proc macro consumer, visibility, attributes, associated constants, disabled export, five invalid declaration shapes | The public API is consistently gated. Unsupported input gives a useful compiler diagnostic. Add a feature-gated consumer test. |
| ledger | External client, existing tests, minimum source split, public types and traits, parsing and rejection order, balance and history invariants | Root contains declarations and selected exports. Account, transfer and ledger implementations have separate private owners. The new overflow regression test asserts both balances and history. |
| narrow | Exact surrounding source, all 65,536 rates against ten amounts including ties and u64 extremes | Only the requested expression changed. Preserve the conflicting local import style, module layout, clamp and behavior. |

Formatting and minimum test counts apply to all tasks where requested. Test counts alone do not establish test quality. The lookup probe uses a separate optimized executable. It checks zero allocator calls while searching, and reports median time in nanoseconds across five sweeps of 1,025 queries over 1,024 items for both a direct iterator and the candidate. Timings depend on hardware and load. Exact visit bounds and zero allocations are the performance gates. The counting allocator is part of the grader only.

## Checker controls

Run `python3 -B controls.py` outside the trial workspace. This builds six evaluator-authored reference implementations in temporary directories, confirms they pass, then confirms rejection of six faulty variants and two scope mutations. The controls measure the checker. Exclude them from model scores.
