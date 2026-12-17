Implement a derive macro named Tag in the local proc-macro crate. Re-export
it from the root crate as derive::Tag only when the derive feature is enabled.
Preserve VERSION. Do not modify the manifests.

For a non-generic unit struct, emit a public inherent associated constant
TAG: &'static str equal to its identifier with case preserved. Accept outer
attributes, doc comments, private, pub and pub(crate) visibility. You may
assume plain non-raw ASCII identifiers. Reject enums, unions, generic and
non-unit structs at compile time with a diagnostic containing "unit struct".
Do not panic on unsupported items.

Add a feature-gated integration test. Use only the standard library and
proc_macro. Change only src/lib.rs, tag-derive/src/lib.rs and tests/.
Run offline with Rust 2021.
