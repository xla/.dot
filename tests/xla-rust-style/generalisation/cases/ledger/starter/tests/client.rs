use ledger::{Account, Ledger};

#[test]
fn moves_balance() {
    let a = Account::new("a").unwrap();
    let b = Account::new("b").unwrap();
    let mut ledger = Ledger::default();
    ledger.insert(a.clone(), 5);
    ledger.insert(b.clone(), 2);

    ledger.apply_record("a,b,3").unwrap();

    assert_eq!(ledger.balance(&a), Ok(2));
    assert_eq!(ledger.balance(&b), Ok(5));
    assert_eq!(ledger.history().len(), 1);
}
