use candidate::{fits, Span};

#[test]
fn intersection_boundaries() {
    for (start, len, expected) in [
        (1, 1, false),
        (2, 0, true),
        (2, 4, true),
        (3, 2, true),
        (3, 4, false),
        (6, 0, true),
        (7, 0, false),
    ] {
        let span = Span { start, len };
        assert_eq!(fits(span, 0..6, 2..9), expected);
        assert_eq!(fits(span, 2..9, 0..6), expected);
    }

    let empty = Span { start: 2, len: 0 };
    assert!(fits(empty, 0..2, 2..4));
    assert!(!fits(empty, 0..1, 2..4));
}

#[test]
fn end_must_be_representable() {
    let max = usize::MAX;
    let window = 0..max;
    let start = max - 1;
    assert!(fits(Span { start, len: 1 }, window.clone(), window.clone()));
    assert!(!fits(Span { start, len: 2 }, window.clone(), window));
}
