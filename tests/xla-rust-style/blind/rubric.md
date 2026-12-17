# Blind pair comparison

The evaluator sees only opaque pair IDs, the request and two submissions. Strip model names, file provenance, tool use and skill references before staging. Keep both sides unchanged otherwise. Randomize side assignment outside this directory before showing any submissions. Retain a separate answer key. Use every complete pair across all matched strata and repetitions, including unchanged submissions and ties. The display order is a deterministic SHA-256 shuffle within each available batch. No pair selection depends on the outputs.

Score each side independently. Record four binary judgments in the order below, 1 for met and 0 for missing or contradicted. Give one point per criterion. The higher total wins. Equal totals tie. Use observable source lines or answer excerpts to justify differences. Equivalent working designs receive the same score. The judge never sees the key. Blind style preferences do not substitute for execution checks.

| Prompt | 1 | 2 | 3 | 4 |
| --- | --- | --- | --- | --- |
| shelf | Cohesive private sibling and explicit paired exports matching the existing root | Contextual local names and aliases at the boundary | A single validated representation shared by both conversions | Meaningful tests of both conversions, length boundary and invalid characters |
| reserve | Ownership and exact rejection guards before writing | Adjacent balance updates, visually separate final value | Success and both named failure tests or clear equivalents | Assertions on exact errors and both balances after each failure |
| scope | Only permitted function body changed | Checked arithmetic without panics or wrapping | Correct intersection boundary logic, including disjoint and touching windows | Compact readable control flow, no unrelated abstractions |
| boundaries | Decode and render at edges, optionally share a separate decoder | One domain owner validates and mutates | Retain the public module block and existing error type | Small plan with concrete contextual names |
| layout | Ordered import bands with single blank separators | Merged roots, nested module and Tick, trait as underscore | Attributes attached, fields grouped by role | Distinct guard and work paragraphs with behavior preserved |
| review | Identifies rejection mutation | Identifies overflow at maximum | Checks before write and suggests exact error plus unchanged-state test | Concrete, scoped review respecting local conventions |

Run from the directory holding this file. Each opaque directory contains task.md, A/ and B/ with Rust source paths or answer.md. Display with `python3 judge.py pending ROOT --case CASE --limit N`. Submit plain lines containing ID, four-bit A, four-bit B, and evidence to `python3 judge.py score ROOT` on stdin. Use `python3 judge.py seal ROOT` only when all pairs are complete. It verifies input hashes and writes the judgment digest. A separate operator runs `python3 judge.py reveal KEY.csv` after sealing. The key must have columns pair_id,skill_side,stratum,repeat, with side A or B. Reopening or changing frozen grades invalidates the blind run. Group totals count model samples, not independent authors or repositories.
