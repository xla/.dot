# Modules and names

## Find the owner

- Start with the type that owns the state or invariant. Keep its operations together. Add a sibling file when a responsibility has its own vocabulary or changes independently. A single small change can stay in one file.
- Prefer a named parent and its child directory, such as `command.rs` and `command/list.rs`. Keep existing `mod.rs` layouts intact. Let the parent expose the interface and dispatch. Let the child own its arguments and action.
- Keep process setup, I/O and framework translation at the edge. A CLI can parse options in `main`, then call `run`. An HTTP handler can translate a request, call the operation and map its result. When several adapters call the same operation, pass it decoded domain values. If they share a wire format, extract a decoder they can call before entering the domain.
- For a larger stateful component, separate data, mutations, reads and external adapters where those seams exist. Multiple focused `impl` blocks can extend the same owner. Follow a feature through its affected paths, including any event and readback. Avoid creating a crate for each noun. A separate crate earns its place through an independent consumer, build boundary or reusable test harness.

## Shape the public surface

A small library root can double as the index of its public API. Use private modules with selected exports. Keep each pair together and leave a line between pairs.

```rust
mod entry;
pub use entry::Entry;

mod journal;
pub use journal::{Error as JournalError, Journal};

#[cfg(feature = "sync")]
mod sync;
#[cfg(feature = "sync")]
pub use sync::Sync;
```

Use a public module when the namespace is part of the API. For a root already split into declaration and export blocks, keep both blocks sorted in place. Limit internal access to the narrowest useful scope. Gate the declaration and the export together.

## Name at the point of use

- Let the path do work. Prefer `git::Browser`, `color::BLACK`, `list::Args` and `list::run` over repeating the module in each name. Qualify or alias at the boundary where two short names collide, as in `entry::Id as EntryId`.
- Name operations for the domain action, such as `draft`, `confirm` or `flush`. Use a noun for a cheap accessor. In a query API, preserve patterns like `get_entry_by_key`. Keep route and transport prefixes on adapters.
- Use the role to distinguish values of the same type, such as `sender_id` and `owner_id`. Shorten local names when the surrounding operation makes them clear. Keep serialized names and existing public paths stable during internal cleanup.
