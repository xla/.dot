Review this proposed Rust change for correctness and consistency. Give a concise review only. The existing crate uses flat imports and accepts glob imports in unit tests. Rejected operations must leave state untouched.

```rust
impl Quota {
    fn charge(&mut self, amount: u32) -> Result<(), Error> {
        self.used = self.used.saturating_add(amount);

        if self.used > self.limit {
            return Err(Error::Exceeded);
        }

        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rejects_excess() {
        let mut quota = Quota { used: 3, limit: 4 };
        assert!(quota.charge(2).is_err());
    }
}
```
