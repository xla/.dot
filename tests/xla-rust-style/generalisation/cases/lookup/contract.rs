use lookup::{pick, version};

struct Item(String);

#[test]
fn projection_short_circuits_and_the_result_outlives_the_key() {
    let items = [Item("a".into()), Item("b".into()), Item("b".into())];
    let mut count = 0;
    let result = {
        let query = String::from("b");
        pick(&items, query.as_str(), |item| {
            count += 1;
            item.0.as_str()
        })
    };
    assert_eq!(count, 2);
    assert!(std::ptr::eq(&items[1], result.unwrap()));
    assert_eq!(version(), 1);
}

#[test]
fn requires_only_partial_eq() {
    let items = [0.0, 2.5, f32::NAN];
    assert_eq!(pick(&items, &2.5, |value| value), Some(&2.5));
    assert_eq!(pick(&items, &f32::NAN, |value| value), None);
}

#[test]
fn visit_counts_for_every_match_position_and_misses() {
    let entries: Vec<_> = (0_u32..96).collect();
    for end in 0..=entries.len() {
        for target in 0..=end {
            let mut visits = 0;
            let actual = pick(&entries[..end], &(target as u32), |item| {
                visits += 1;
                item
            });
            assert_eq!(actual, entries[..end].get(target));
            assert_eq!(visits, (target + 1).min(end));
        }
    }
}
