My Rust CLI has `command.rs` and `command/import.rs`. The latter parses CSV,
checks row invariants, mutates an `Inventory` and prints diagnostics. An HTTP
route now needs to apply the same operation and return typed errors.
Propose a small module and naming plan without writing code. The crate
already exposes modules in a public block and has one error type.
