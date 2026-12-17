Add a public `ShelfId` to this Rust 2021 library. Keep `LabelId` working.
Both `TryFrom<&str>` and `FromStr` must accept one to eight ASCII uppercase
letters or digits, preserving the exact spelling via `as_str(&self) -> &str`.
Return `ShelfError::Empty` for empty input and `ShelfError::Invalid` for all
other failures. Expose both types at the crate root. Add unit tests.

Use only the standard library. The crate root is `src/lib.rs`.
