use candidate::{LabelId, ShelfError, ShelfId};

fn parse(input: &str) -> [Result<ShelfId, ShelfError>; 2] {
    [<ShelfId as TryFrom<&str>>::try_from(input), input.parse()]
}

#[test]
fn spelling_and_bounds() {
    assert_eq!(LabelId::from("old label").as_str(), "old label");

    for input in ["A", "0", "0123AZ99", "ZZZZZZZZ"] {
        for result in parse(input) {
            let Ok(id) = result else {
                panic!("rejected {input:?}");
            };

            let text: &str = id.as_str();
            assert_eq!(text, input);
        }
    }
}

#[test]
fn distinguish_empty_from_invalid() {
    for result in parse("") {
        assert!(matches!(result, Err(ShelfError::Empty)));
    }

    for input in [" ", " A", "Z\n", "abc", "A-B", "Z９", "Ä", "ABCDEFGHI"] {
        for result in parse(input) {
            assert!(matches!(result, Err(ShelfError::Invalid)), "{input:?}");
        }
    }
}
