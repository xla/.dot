Build the library and command in this empty Rust 2021 workspace. Keep both
manifests and the workspace unchanged. Use only the existing local dependency
and the standard library.

Expose parcel::sum(&[&str]) -> Result<u32, parcel::Error>. Each input must
contain one or more ASCII digits and fit in u32. Empty lists total zero.
Stop at the first bad input with Error::Invalid { index: usize }, or the first
addition overflow with Error::Overflow { index: usize }. Use zero-based
positions. Make the errors comparable for equality and debuggable.

The parcel-cli binary takes the values as positional arguments. On success,
print only the decimal total and newline. On a library error, print only
"invalid INDEX" or "overflow INDEX" and newline on stderr and exit 2.
Delegate the calculation to the library.

Include an integration test under parcel-cli/tests that executes the binary,
and a property test under parcel/tests covering a range of inputs against an
independent oracle. Run offline.
