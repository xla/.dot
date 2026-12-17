Add `Stock::reserve(&mut self, quantity: u32) -> Result<(), ReserveError>`.
A successful reservation moves that many units from available to reserved.
Reject zero with `ReserveError::Zero`. If the request exceeds availability,
return `ReserveError::Insufficient { available, requested }` with the original
counts. Leave the stock untouched on either error. Include unit tests for
successful and failed reservations.

Use only the standard library. The Rust 2021 crate root is `src/lib.rs`.
