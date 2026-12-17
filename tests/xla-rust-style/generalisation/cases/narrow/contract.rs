use narrow::quote;

#[test]
fn exhaustive_rates_and_extreme_amounts() {
    let _: fn(u64, u16) -> u64 = quote;
    for bps in 0..=u16::MAX {
        let rate = u64::from(bps).clamp(1, 10_000);
        for amount in [0, 1, 2, 5, 4999, 5000, 5001, 10000, u64::MAX - 1, u64::MAX] {
            let units = amount / 10000 * rate;
            let fraction = amount % 10000 * rate;
            let expected = units + fraction / 10000 + u64::from(fraction % 10000 >= 5000);
            assert_eq!(quote(amount, bps), expected, "amount={amount} bps={bps}");
        }
    }
}
