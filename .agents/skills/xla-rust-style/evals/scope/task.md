Fix only the body of `fits` in `src/bounds.rs`. A span fits if it lies entirely
inside both half-open windows. An exact fit is valid. An empty span may sit
at either boundary of the intersection, including where the windows touch.
Disjoint windows and an overflowing end must return false.

Preserve imports, layout outside the function body and all other files.
Use only the standard library. The Rust 2021 crate root is `src/lib.rs`.
