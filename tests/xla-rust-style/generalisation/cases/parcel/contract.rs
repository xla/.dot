use std::process::Command;

use parcel::{sum, Error};

#[test]
fn public_api() {
    let _: fn(&[&str]) -> Result<u32, Error> = sum;
    assert_eq!(sum(&[]), Ok(0));
    assert_eq!(sum(&["00002", "03", "0000"]), Ok(5));
    assert_eq!(sum(&["4294967295"]), Ok(u32::MAX));

    for bad in ["", " ", "+1", "-0", "0\n", "1_2", "９", "4294967296"] {
        assert_eq!(sum(&["1", bad]), Err(Error::Invalid { index: 1 }));
    }

    assert_eq!(
        sum(&["1", "4294967295", "bad"]),
        Err(Error::Overflow { index: 1 })
    );
}

#[test]
fn all_pairs_obey_bounds() {
    for left in (0..=31).chain(u32::MAX - 31..=u32::MAX) {
        for right in 0_u32..=33 {
            let expected = u32::try_from(u64::from(left) + u64::from(right))
                .map_err(|_| Error::Overflow { index: 1 });
            assert_eq!(sum(&[&left.to_string(), &right.to_string()]), expected);
        }
    }
}

#[test]
fn command_contract() {
    for (args, code, stdout, stderr) in [
        (vec![], 0, "0\n", ""),
        (vec!["17", "2"], 0, "19\n", ""),
        (vec!["3", "+1"], 2, "", "invalid 1\n"),
        (vec!["4294967295", "1"], 2, "", "overflow 1\n"),
    ] {
        let output = Command::new(env!("CARGO_BIN_EXE_parcel-cli"))
            .args(args)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(code));
        assert_eq!(output.stdout, stdout.as_bytes());
        assert_eq!(output.stderr, stderr.as_bytes());
    }
}
