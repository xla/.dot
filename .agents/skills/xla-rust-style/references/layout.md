# Layout

## Imports

After file attributes and module docs, group imports at module scope. Use one blank line between nonempty groups and none inside a group.

1. Standard library roots such as `std`, `core`, `alloc`.
2. Dependencies, including other workspace crates.
3. Local paths rooted at `crate`, `self` or `super`.

Sort within groups using the project formatter. Prefer one tree per root, nesting common paths. Keep a short tree on one line. When it wraps, put outer siblings on separate lines with a trailing comma. Keep short inner groups compact.

```rust
use std::{
    collections::{btree_map::Entry, BTreeMap},
    fmt::Write as _,
    time::Duration,
};

use serde::{Deserialize, Serialize};
use tracing::debug;

use crate::{
    clock::{self, Tick},
    journal::Record,
    Config,
};
```

Use `self` inside braces when calling the module as well as naming its types. Use `as _` for a trait needed only for method resolution. Name the trait when it appears in a bound or implementation. Prefer explicit imports. Keep narrowly scoped variant globs, established preludes and test conventions where they aid reading.

Some crates split trees per module or give workspace crates a separate band. Match those neighbors. Avoid changing the toolchain or formatter configuration to impose a preference.

## Vertical rhythm

Keep things that must be read together adjacent. Leave one empty line at a change of purpose.

- Keep attributes and docs attached to their item. Separate substantial items, methods and tests. Keep short related declarations together. Avoid doubled blank lines.
- When fields have distinct roles, group them by purpose, such as identity, mutable state and limits. Keep a cohesive record compact. Repeat that order and spacing in a multiline initializer. Group related enum variants the same way. Use a short section comment only when it clarifies a longer group.
- Keep a binding beside its immediate use. Separate setup, independent guards, work, outward effects and the final value when each forms a distinct step. Short accessors and direct delegations need no padding.
- Use four spaces. Aim for 100 columns where unspecified. Wrap long calls, chains, bounds and derives at structural boundaries. Prefer trailing commas on vertical lists and block match arms where the project formatter supports them. Let the active formatter settle mechanical differences.

```rust
struct Cursor {
    stream: String,

    position: usize,
    pending: usize,

    limit: usize,
}

impl Cursor {
    fn new(stream: String, limit: usize) -> Self {
        Self {
            stream,

            position: 0,
            pending: 0,

            limit,
        }
    }
}
```
