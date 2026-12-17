Tidy the imports and spacing of this new Rust 2021 module. Keep its behavior, signatures, fields and dependencies. The crate has no formatting policy. `Tick` implements `Copy`. The writer trait is used only by the macro. Return the revised snippet. No files need changing.

```rust
use crate::event::Event;
use std::fmt::Write;
use tracing::debug;
use std::collections::BTreeMap;
use crate::clock;
use serde::Serialize;
use crate::clock::Tick;
use serde::Deserialize;
#[derive(Serialize, Deserialize)]
struct Log {
    stream: String,
    entries: BTreeMap<Tick, Event>,
    dropped: usize,
    limit: usize,
}
impl Log {
    fn record(&mut self, event: Event, out: &mut String) -> std::fmt::Result {
        if self.entries.len() >= self.limit {
            self.dropped += 1;
            return Ok(());
        }
        let tick = clock::now();
        self.entries.insert(tick, event);
        debug!(?tick);
        writeln!(out, "{tick}")
    }
}
```
