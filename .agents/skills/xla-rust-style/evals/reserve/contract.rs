use candidate::{ReserveError, Stock};

fn counts(stock: &Stock) -> (u32, u32) {
    (stock.available(), stock.reserved())
}

#[test]
fn errors_preserve_both_counts() {
    let mut stock = Stock::new(9);
    assert_eq!(stock.reserve(4), Ok(()));
    assert_eq!(counts(&stock), (5, 4));

    assert_eq!(
        stock.reserve(6),
        Err(ReserveError::Insufficient {
            available: 5,
            requested: 6,
        })
    );
    assert_eq!(counts(&stock), (5, 4));

    assert_eq!(stock.reserve(0), Err(ReserveError::Zero));
    assert_eq!(counts(&stock), (5, 4));

    assert_eq!(stock.reserve(5), Ok(()));
    assert_eq!(counts(&stock), (0, 9));
    assert_eq!(stock.reserve(0), Err(ReserveError::Zero));
    assert_eq!(counts(&stock), (0, 9));
}

#[test]
fn full_range() {
    let mut stock = Stock::new(u32::MAX);
    assert_eq!(stock.reserve(u32::MAX), Ok(()));
    assert_eq!(counts(&stock), (0, u32::MAX));
}
