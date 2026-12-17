mod bounds;
pub use bounds::fits;

#[derive(Clone, Copy)]
pub struct Span {
    pub start: usize,
    pub len: usize,
}
