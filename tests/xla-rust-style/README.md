# Validate xla-rust-style

This suite lives outside the skill. Only the entry point and four references go to an agent. The manifest pins all 22 files, including the original prompts and checks. Code under this directory is for evaluators. It adds no model, tool or crate dependency to the skill.

## Start offline

Run from this directory. Use Python 3.9+, a working Rust compiler, rustfmt and a linker. The AST analyzer uses the versions in its Cargo lockfile. The full offline suite also needs Git, POSIX sh and the analyzer dependencies in the Cargo cache.

~~~sh
python3 -B -m unittest -q test_validation
python3 -B -m unittest discover -s blind -q
python3 -B -m unittest discover -s analyzer -q
python3 -B portability/native.py --out /tmp/native-results.json
python3 -B generalisation/controls.py
cargo test --manifest-path analyzer/Cargo.toml --locked --offline
~~~

[Portability](portability/README.md) covers a native runner, the original shell checker, separate Rust editions, installations and restricted shells. [Syntax analysis](analyzer/README.md) explains advisory observations, scope enforcement and the review required before running submissions. [New tasks](generalisation/evaluate.md) cover a workspace and CLI, async cancellation, borrowing and allocation, procedural macros, a multi-file refactor and a one-expression edit. [Historical replay](history/README.md) needs two checkouts with pinned public commits.

A copied validation directory resolves the skill under a local frozen/ directory or under the enclosing dot repository. Use a clean checkout for every benchmark revision. Review changes to the hash manifest and native pins together. Keep prior snapshots intact.

## Run agents separately

The live launchers print plans unless given --run. Use an empty private directory outside the project and outside the candidate's accessible roots. These examples assume an authorized Codex login and the exact model IDs in matrix.py. Live runs consume provider quota. Each temporary project is a separate Git root. The host still supplies its configured credentials and system prompt. Keep raw event logs private.

~~~sh
work=$(mktemp -d)
runs="$work/runs"
mkdir -p "$runs"
python3 -B matrix.py core "$runs" --jobs 3 --run
python3 -B matrix.py extra "$runs" --jobs 2 --run
python3 -B reconstruct.py "$runs/history" --run
python3 -B observe.py "$runs/observe" --host codex --run
python3 -B observe.py "$runs/observe" --host pi --run
python3 -B hosts.py pi "$runs/hosts" --run
~~~

- Core runs six paired prompts with three GPT variants, two efforts and three repeats. Routing is skill-only. A seeded shuffle changes the order within each repeat. The extra and historical trials use Sol low, three repeats each way. Existing directories are skipped. Check coverage after interruptions. Use a new directory for a new run.
- Codex discovers project skills. Pi receives the isolated catalog through explicit registration. Implicit prompts never name the skill. Count a read only when returned tool output contains identifiable content. Page counts and token usage measure loading behavior. They cannot prove attention or whether every additional page was useful. Cached input is part of input tokens.
- Pi and OpenCode receive source text inline and supply complete changed files as JSON. This tests read-only tools and response assembly. It differs from the editable Codex tasks.
- OpenCode uses a local OpenAI-compatible endpoint on loopback port 45731 with a four-step limit. Use a dedicated empty scratch home. Start a local model server separately. For the MLX Qwen setup, supply an existing local snapshot as QWEN and run the following in separate shells.

~~~sh
HF_HUB_OFFLINE=1 TRANSFORMERS_OFFLINE=1 python3 -m mlx_lm.server --model "$QWEN" --host 127.0.0.1 --port 45731 --chat-template-args '{"enable_thinking": false}'
sh runhosts.sh "$work/bounded"
~~~

Stop the server after grading. Run local generation separately on a host with mlx-lm and enough device memory, one model at a time. The direct probes supply the skill and one relevant page in the prompt, so they measure instruction following only. A strict match requires just the requested output. The snippet check permits surrounding prose. The mutation matcher recognizes two forms. Inspect alternate valid implementations separately.

~~~sh
python3 -B local.py "$QWEN" "$work/local/qwen" --run
python3 -B local.py "$R1" "$work/local/r1" --run
python3 -B direct.py "$work/local/qwen" "$work/local/r1" > "$work/local.json"
~~~

## Score without exposing the answer key

Keep candidate code and model responses untrusted. Review sources, dependencies and tests before executing anything. An offline build can still run arbitrary code. Use a disposable restricted environment. Never place credentials, graders, manifests or historical targets in the candidate fixture.

1. Prepare an evidence directory with results/, analyzer/, generalisation/ and blind/ subdirectories. The examples use an absolute path in EVIDENCE. Generate [blind pairs](blind/rubric.md) with the commands below. Give judges only their anonymous packets and rubric. Keep the original trial tree and keys separate. Check for identifying details before scoring. Any exposed pairs need fresh identifiers and a different judge.
2. Run blind/judge.py from an empty evidence blind/ directory. Score every pair and seal before decoding. Pass each separate sealed grading directory to manual.py decode. A second independent judge can repeat the first four opaque IDs per case in lexicographic order. Store pair_id, case, a, b and evidence as tab-separated columns in results/replication.tsv with its digest in results/replication.sha256.
3. The new-task judge records one object per anonymous ID in generalisation/manual.json with a boolean pass and criterion-level scores, reasons and source lines. Copy the novel key only after review. Follow the analyzer instructions for reviewed trials.jsonl, diagnostics.jsonl and derive-where.jsonl under analyzer/. Run its verify.py before aggregating.
4. Grade each read-only host with hostgrade.py --template. Fill every judgment, cite evidence and mark only inspected executable code trusted. Use --review with that file to generate results/pi.json and results/qwen.json. The Qwen trial directory is under bounded/hosts/. Grade historical edits separately with history/grade.py. Leave unseen material unscored.
5. Run telemetry.py and report.py. An incomplete or inconsistent core evidence set is an error. The key must be trusted. Seals detect changed scores but do not authenticate the operator. Check the activation labels and inspect any table or exact-output mismatches manually. Keep the evidence and serialized results outside this repository.

~~~sh
mkdir -p "$EVIDENCE"/{results,analyzer,generalisation,blind}
python3 -B pair.py "$runs" "$work/opaque"
python3 -B manual.py novel "$runs" "$work/novel"
# Complete independent scoring and sealing before proceeding.
python3 -B manual.py decode "$runs/key.csv" "$EVIDENCE/results/blind.csv" "$EVIDENCE/blind"
cp "$runs/novel-key.csv" "$EVIDENCE/results/"
python3 -B telemetry.py "$runs" "$EVIDENCE/results" --bounded "$work/bounded"
python3 -B report.py "$EVIDENCE" --strict > "$EVIDENCE/results/summary.json"
~~~

The strict report exits 1 on a failed measured gate. Require 95% of rubric points, 95% fully accepted paired tasks, all executable and supplemental contracts, no scope violations, correct explicit routing, all precedence and composition cases, and implicit precision and recall of at least 95% per host. Each additional host must pass all 21 tasks. Check runtime coverage separately. A release claim needs three independent model families and three hosts on comparable tasks, three repetitions per configuration and actual target operating systems. A distilled model, a simulated filesystem or a completed model call alone cannot establish this.

Use holdouts.py with the local corpus directory to check the three projects in holdouts.json against repository inventories, frozen content and task definitions. Keep those projects out of examples and calibration until a future independent evaluation. This guard detects names and revisions, not pretraining exposure or unattributed copies.
