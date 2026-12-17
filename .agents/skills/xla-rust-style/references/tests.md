# Tests and review

## Choose the test boundary

- Put private behavior near the implementation in a final `#[cfg(test)]` module. Match the nearby `test` or `tests` spelling. Default to named `super` imports. Preserve a local `super::*` convention.
- Exercise public workflows through the crate’s integration tests. Use an existing CLI, HTTP or event harness when the boundary itself matters. Give shared setup a small helper once multiple tests need it. Keep the scenario easy to see above the mechanics.
- Name tests by operation or outcome, such as `publish` or `publish_rejects_duplicate`. Skip a redundant `test_` prefix. Use separate tests for independent outcomes. Short inner scopes work for successive stages that share state.

## Assert consequences

For a mutation, check the returned value and observable change. For a rejection, check the specific error and what must stay unchanged. If an event or response is part of the contract, check its payload, status or absence. For conversions, cover meaningful boundaries and round trips. A regression test should distinguish the old behavior from the fix.

Keep fixture setup together, break before the action and group related assertions. Existing suites sometimes pair `have` and `want` for actual and expected values. Use the local vocabulary when it makes a comparison clearer. Test-only `unwrap`, `expect` and tests returning `Result` all occur. Follow the harness. Avoid masking which failure was expected.

## Check the patch

Use the project’s formatter, focused tests and lint commands for the touched crate and features. Inspect the diff for unrelated reorderings, leaked implementation details and changes to error semantics. If a check cannot run, state the gap.

For review, locate the affected code, explain the observable consequence and identify the smallest correction. Give correctness and scope priority. An alternate layout already accepted by the project is weak evidence for a finding.
