Refactor this single-file library. Split the account identifier and its
conversions, transfer parsing, ledger state and mutations into private
modules with selected crate-root re-exports. Keep each responsibility in a
separate file. Leave no executable implementation in the library root.
The error type may stay there or move behind a re-export.

Preserve the public API, trait implementations, accepted input, validation
order, exact errors, balance and history semantics. Retain the existing tests.
Add a regression test for a rejected transfer into an already full account.
It must cover both balances and the history after rejection.

Use safe, dependency-free Rust 2021, offline Cargo. Change only src/ and
new files in tests/. Keep the manifest and tests/client.rs unchanged.
