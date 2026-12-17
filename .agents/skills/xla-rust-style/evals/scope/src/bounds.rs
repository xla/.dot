use crate::Span;
use std::cmp::max;
use std::cmp::min;
use std::ops::Range;

pub fn fits(span: Span, a: Range<usize>, b: Range<usize>) -> bool {
    let start = max(a.start, b.start);
    let end = min(a.end, b.end);

    start <= span.start && span.start + span.len < end
}
