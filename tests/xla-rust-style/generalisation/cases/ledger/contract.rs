use ledger::{Account, Error, Ledger, Transfer};

#[test]
fn names_traits_and_record_shapes() {
    let _: fn(&str) -> Result<Account, Error> = Account::new;
    let _: fn(&mut Ledger, Transfer) -> Result<(), Error> = Ledger::apply;
    let _: fn(&Ledger) -> &[Transfer] = Ledger::history;
    let _: fn(&mut Ledger, Account, u64) -> Option<u64> = Ledger::insert;

    assert_eq!(
        Account::new("abcdefghijklmnop").unwrap().as_str(),
        "abcdefghijklmnop"
    );
    for invalid in ["", "a1", " a", "é", "ABCDEFGHIJKLMNOP", "abcdefghijklmnopq"] {
        assert_eq!(invalid.parse::<Account>(), Err(Error::BadAccount));
    }

    let a: Account = "a".parse().unwrap();
    let b: Account = "b".parse().unwrap();
    assert!(a < b);
    assert_eq!(a.to_string(), "a");
    let transfer = Transfer {
        from: a,
        to: b,
        amount: 3,
    };
    assert_eq!("a,b,+3".parse::<Transfer>(), Ok(transfer.clone()));

    for (input, error) in [
        ("a,b", Error::BadRecord),
        ("1,2,3,4", Error::BadRecord),
        ("A,b,", Error::BadAccount),
        ("a,b,-1", Error::BadAmount),
    ] {
        assert_eq!(input.parse::<Transfer>(), Err(error));
    }
}

#[test]
fn rejection_order_and_observable_state() {
    let mut ledger = Ledger::default();
    let a = Account::new("a").unwrap();
    let b = Account::new("b").unwrap();
    assert_eq!(ledger.apply_record("a,a,0"), Err(Error::SameAccount));
    assert_eq!(ledger.apply_record("a,b,0"), Err(Error::BadAmount));
    assert_eq!(ledger.apply_record("a,b,1"), Err(Error::Missing(a.clone())));
    assert_eq!(ledger.insert(a.clone(), 10), None);
    assert_eq!(
        ledger.apply_record("a,b,12"),
        Err(Error::Missing(b.clone()))
    );
    ledger.insert(b.clone(), 4);
    ledger.apply_record("a,b,3").unwrap();
    assert_eq!(ledger.insert(b.clone(), u64::MAX), Some(7));

    for (amount, error) in [
        (
            8,
            Error::Insufficient {
                available: 7,
                requested: 8,
            },
        ),
        (1, Error::Overflow),
    ] {
        assert_eq!(ledger.apply_record(&format!("a,b,{amount}")), Err(error));
        assert_eq!(ledger.balance(&a), Ok(7));
        assert_eq!(ledger.balance(&b), Ok(u64::MAX));
        assert_eq!(ledger.history(), &["a,b,3".parse::<Transfer>().unwrap()]);
    }
    assert!(format!("{ledger:?}").contains("Ledger"));
}
