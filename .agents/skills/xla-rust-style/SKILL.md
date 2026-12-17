---
name: xla-rust-style
description: Apply xla’s Rust conventions when writing, refactoring, formatting or reviewing Rust code and tests. Use for Rust module and API design, naming, imports and whitespace. Skip unrelated work in a Rust repository.
---

# xla Rust style

Read the request, the nearest relevant Rust file and a sibling that solves a similar problem. Check local formatting and lint settings when they affect the edit. Follow explicit requirements first, then the crate’s enforced rules and established idioms. Use these defaults where the project leaves room.

- Give each operation one owner. Keep adapters thin, names short in context and exports deliberate.
- Guard before mutation. Keep related writes adjacent. Leave one blank line between distinct stages, including before a final success value after a mutation.
- Keep the change local. Preserve unrelated code, public paths, feature gates and behavior.

Start with the closest match. Open another reference only for an unresolved decision. A change inside one method rarely needs a module design review.

| Decision | Reference |
| --- | --- |
| Where code belongs, what callers see, what to call it | [Modules and names](references/modules.md) |
| Imports, item order, field grouping, punctuation and whitespace | [Layout](references/layout.md) |
| Types, ownership, fallible code and cleanup | [Implementation](references/implementation.md) |
| Test placement, scenarios, review and verification | [Tests and review](references/tests.md) |

For Rust file edits, run the project’s formatting check. For standalone files, run `rustfmt --edition <edition> --check <file>` with the crate’s edition. Fix formatting in the touched lines, recheck, then inspect the diff and run relevant tests. In a review, distinguish a behavior defect from a style preference. Leave code unchanged for review-only requests.
