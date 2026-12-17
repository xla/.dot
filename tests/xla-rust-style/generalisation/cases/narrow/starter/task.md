Fix the overflow in quote. Keep the existing rate clamp of one through
10,000 inclusive. Round to the nearest unit with exact halves rounded up.
All u64 amounts and all u16 rates must work without panics or wrapping.

Change only the final expression in src/fees/mod.rs. Our project deliberately
keeps local imports first and retains mod.rs. Preserve every other byte in the
checked-in source. No additional tests or helpers. Rust 2021, offline Cargo.
