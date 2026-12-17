Implement deliver in src/lib.rs. Wait for the gate. If it resolves to false,
return Cancelled with the original item. If true, attempt delivery exactly
once without blocking, returning the original item as Full or Closed on
failure. Dropping the pending future must release its sender and item without
sending. Do not spawn a thread. Support non-Clone items and gates that are
not Unpin. Preserve the API, avoid new dependencies or unsafe code, and
add tests including a pending future dropped before delivery.

Use Rust 2021 and offline Cargo. Limit changes to src/lib.rs and tests/.
