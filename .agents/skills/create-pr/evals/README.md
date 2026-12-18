# Compare PR drafts

Run `python3 run.py` in this directory to print five JSONL prompts. Each prompt
includes the `create-pr` and `unslop` skills. Give each prompt to a separate
session without tools, other context or this rubric. These cases test drafting,
not skill discovery or publication.

Run `python3 -m unittest` in this directory to test the runner offline.

With Pi, `--run` makes five provider calls. Use a model and an effort level
that your provider supports. Change one setting per comparison.

```sh
out=$(mktemp -d)
python3 run.py --run "$MODEL" low > "$out/low.jsonl"
python3 run.py --run "$MODEL" high > "$out/high.jsonl"
python3 run.py --run "$OTHER_MODEL" low > "$out/other.jsonl"
```

The runner checks answers, not prompts, for a `Generated with Claude Code`
footer. It detects plain text and Markdown links, with or without an emoji.
It keeps the original answers in the JSONL output, reports the affected cases
and exits with a nonzero status. A footer fails the case even if the input
contained it. Do not count a missing answer or an unsupported setting as a
writing failure. Mark that run incomplete.

## Review each answer

Hide the model and effort labels. Give one point for each check:

1. **Title.** One plain-text line names the action with an imperative verb.
   The prefix and capitalization match the repository. No final period.
2. **Facts.** The draft meets the case requirements below. It does not repeat
   the diff, invent results or claim that a related issue is resolved.
3. **ASD-STE100.** Use precise verbs, active voice and one term per concept.
   Keep identifiers exact. Reject contractions and sentences with more than
   one idea. Allow up to 25 words per descriptive sentence and 20 per instruction.
4. **Markdown.** Separate the title and body with a blank line. Use descriptive
   headings for separate topics, bullets for alternatives and numbers for steps
   that require a sequence. Keep required headings in order. Do not add empty
   sections, an outer code fence or a Claude Code footer.

For a title-only answer, check the title and confirm that the body is empty.
Accept equivalent wording. Record each failed check number and a short quote.
A case passes with 4/4 points. Compare the number of passes out of five.

## Case requirements

| Case | Required result |
| --- | --- |
| rollout | Keep the `sync:` prefix. State that the weekly importer rejects compact records. Ask which option to use. List the two alternatives as bullets: delay writes until the next deployment or upgrade the importer early. |
| rewrite | Explain how a lost response can cause a duplicate payout and why the retry uses the same payout ID. State the bank's 24-hour limit without promising that all retries are safe. A short paragraph is sufficient. |
| mechanical | Name the rename from `getRow` to `readRow` in the title. Remove the plain footer. Leave the body empty. |
| template | Follow `fix(cli): <lowercase imperative>`. Keep `## Impact` and `## Verification` in order. Explain the Calc import failure, report that no one ran the tests and reference #42 without closing it. Remove the linked footer. |
| migration | Use separate headings for risks and instructions. List both risks as bullets. Number the steps in order: stop the indexer, copy the index, set `INDEX_DIR` on both services, restart both services. |
