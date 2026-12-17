# Implementation

## Types and ownership

- When a value has validation rules, give it one checked construction path. Delegate `TryFrom`, `FromStr` or decoding to that path as needed. Use `From` for infallible conversion. Derive only the traits the type needs.
- Keep state with its owner. Borrow inputs used during construction. Store the resulting resource when that is all the object needs. Take ownership when consuming or retaining a value.
- Put the type and its inherent methods close together. Start with construction, then the operations callers need. Put private mechanics near the operation or below the public methods. Keep trait implementations distinct. Move substantial generic bounds into a `where` clause.
- Add a trait for a concrete seam, such as an interchangeable transport or a test double at an I/O boundary. Leave a single straightforward implementation concrete.

## Read a mutation from top to bottom

Resolve inputs, reject invalid states, perform the change, emit any required effects, then return the result. Preserve transactional guarantees across fallible writes. A blank line before a tail value helps separate it from the last effect.

```rust
fn publish(&mut self, id: u64) -> Result<(), Error> {
    let entry = self.entries.get_mut(&id).ok_or(Error::Missing(id))?;

    if entry.published {
        return Err(Error::AlreadyPublished(id));
    }

    entry.published = true;
    self.published.push(id);

    Ok(())
}
```

Use a guard or `let … else` for a single exceptional path. Use `match` when several cases deserve names or different behavior. Keep a short chain intact. Bind intermediate results when parsing, validation and transformation have different failure meanings.

## Background work

At a queue boundary, distinguish a full queue from a closed receiver. Preserve the delivery policy. An event feed may drop a notification while retaining a slow subscriber. A command may need to report failure. Let the supervising task observe worker failure. Prefer structured fields for the operation, key and outcome when the project uses tracing.

## Errors and cleanup

- Use the crate’s result and error types. Prefer `?` and direct conversions. Keep the cause and add context at the boundary that knows the operation, key or input position. Use distinct variants when callers branch on the failure. Avoid an extra enum that only forwards another error.
- Reserve panics for real invariants. Explain a non-obvious invariant where it matters. Ordinary input, I/O and state errors should reach the caller.
- Prefer `Self`, field shorthand, direct returns and derived defaults when they express the same operation. Drop stale debug output, unused imports, unnecessary borrows, clones, conversions and bounds in touched code.
- Document invariants, protocol details and surprising tradeoffs. Remove comments that just restate a statement. Preserve meaningful work items. Avoid inventing assignees or tracking references.
