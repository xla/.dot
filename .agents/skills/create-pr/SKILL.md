---
name: create-pr
description: Use when opening a pull request or drafting, rewriting or editing a PR title or description. Use ASD-STE100 Simplified Technical English and Markdown. Skip code reviews and commit messages.
---

# Write a pull request

## Check the facts

Follow the request, the repository's contribution rules and its PR template.
Check recent merged PRs in the same area for formatting conventions only.
For a branch, compare the full change with the intended base. Read the request,
linked issues and discussion for context. Use the diff to check facts, not as
an outline for the description.

## Use ASD-STE100 Simplified Technical English

Apply these rules to the title and description:

- Use words from the ASD-STE100 dictionary in their approved meanings and
  parts of speech. Keep technical names and identifiers exact.
- Use one term for each concept. If the component is a worker, do not also
  call it a runner.
- Use a precise verb. Write "Retry the request" instead of "Perform a retry
  of the request".
- Use the active voice. Name the component that does the work.
- Express one idea per sentence. Use a maximum of 25 words for a descriptive
  sentence and 20 words for an instruction. Do not use contractions.
- In the description, put a condition before the action or result. For
  example, "If the request times out, the client sends it again."

## Write the title

Write one short line of plain text. Follow the repository's prefix and
capitalization rules. After any prefix, start with an imperative verb that
names the change. Capitalize the verb unless the repository requires another
format. Include the condition if it distinguishes the change. Omit the final
period.

## Write the description

Start with the information that a reviewer cannot get from the diff. State
when the problem occurs, who it affects and what happens. For a follow-up,
explain what the earlier change left unresolved.

Include a constraint, alternative or risk only if it affects review or release.
Explain the consequence. If reviewers must make a decision, ask a specific
question. If missing context changes a claim, ask the user before you draft it.
Do not invent risks or results.

Link an issue or earlier PR if it explains a decision. Use a closing reference
only if the change resolves the issue. Keep all required template fields.
Report only known verification results.

Do not repeat the title. Omit lists of files, implementation steps and added
tests unless the template requires them. If the title is sufficient and the
repository permits it, leave the body empty.

### Structure the body with Markdown

Keep the template's headings and order. Within that format, use only the
structure that helps a reviewer find information:

- Use a short paragraph without a heading for a single point.
- Use descriptive `##` headings in sentence case for separate topics. Use
  `###` for a subsection. Do not repeat the PR title as a heading.
- Use bullets for independent conditions, effects or alternatives.
- Use a numbered list when order matters. Give one instruction per step.
- Use backticks for identifiers, commands and literal values.

### Example

```markdown
Read jobs in the v2 format

## Worker compatibility

If a worker cannot read a job, the job stays in the queue.

- Existing workers can read only `v1` jobs.
- Updated workers can read both `v1` and `v2` jobs.

## Upgrade order

1. Update all workers.
2. Configure the producer to send `v2` jobs.
```

## Check and submit

Read [unslop](../unslop/SKILL.md) and apply it to the title and body. Check
the action in the title and each claim in the body against the source material.
Check the terminology, sentence lengths and Markdown against the rules above.

Never add a `Generated with Claude Code` footer. Remove it from existing drafts,
including versions with an emoji or a Markdown link. If the footer was the
only content, leave the body empty unless the template requires a body.

For a draft, return the title on its own line. If there is a body, add a blank
line and the body. Do not include labels or an outer code fence.

Publish only when asked. Check the base, head and any existing PR before you
submit through the repository's usual tool. Read back the published title and
body. If the tool added the footer, remove it and verify the body again.
Return the URL after verification.
