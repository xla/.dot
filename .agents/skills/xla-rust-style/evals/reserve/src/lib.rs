#[derive(Debug, Eq, PartialEq)]
pub enum ReserveError {
    Zero,
    Insufficient { available: u32, requested: u32 },
}

pub struct Stock {
    available: u32,
    reserved: u32,
}

impl Stock {
    pub fn new(available: u32) -> Self {
        Self {
            available,
            reserved: 0,
        }
    }

    pub fn available(&self) -> u32 {
        self.available
    }

    pub fn reserved(&self) -> u32 {
        self.reserved
    }
}
