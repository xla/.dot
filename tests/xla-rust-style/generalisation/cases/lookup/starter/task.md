Add a public function lookup::pick in src/lib.rs. It takes a slice of items,
a borrowed key and a stateful key projection by value. Return the first
matching item by reference, or None. Support any item type, including
non-Clone types, and unsized keys such as str.

The projection implements FnMut(&T) -> &K with its returned borrow tied to
the item. Require only PartialEq for the key. The result must be tied to the
slice, independent of the search key and projection. Allocate nothing and
call the projection once per visited item, stopping on the first match.

Keep the existing public API. Add tests. Use safe standard-library Rust 2021
and offline Cargo. Limit changes to src/lib.rs and tests/.
