use crate::SCALE;
use std::cmp::min;
use std::cmp::max;

pub fn quote(amount: u64, basis_points: u16) -> u64 {
    let rate = min(max(u64::from(basis_points), 1), SCALE);

    (amount * rate + SCALE / 2) / SCALE
}
