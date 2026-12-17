use std::{collections::BTreeMap, fmt, str::FromStr};

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Error {
    BadAccount,
    BadAmount,
    BadRecord,
    SameAccount,
    Missing(Account),
    Insufficient { available: u64, requested: u64 },
    Overflow,
}

#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct Account(String);

impl Account {
    pub fn new(value: &str) -> Result<Self, Error> {
        if value.is_empty() || value.len() > 16 {
            return Err(Error::BadAccount);
        }

        if !value.bytes().all(|byte| byte.is_ascii_lowercase()) {
            return Err(Error::BadAccount);
        }

        Ok(Self(value.to_owned()))
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl FromStr for Account {
    type Err = Error;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        Self::new(input)
    }
}

impl fmt::Display for Account {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Transfer {
    pub from: Account,
    pub to: Account,
    pub amount: u64,
}

impl FromStr for Transfer {
    type Err = Error;

    fn from_str(record: &str) -> Result<Self, Error> {
        let mut fields = record.split(',');
        let from = fields.next().ok_or(Error::BadRecord)?;
        let to = fields.next().ok_or(Error::BadRecord)?;
        let amount = fields.next().ok_or(Error::BadRecord)?;

        if fields.next().is_some() {
            return Err(Error::BadRecord);
        }

        Ok(Self {
            from: from.parse()?,
            to: to.parse()?,
            amount: amount.parse().map_err(|_| Error::BadAmount)?,
        })
    }
}

#[derive(Debug, Default)]
pub struct Ledger {
    balances: BTreeMap<Account, u64>,

    history: Vec<Transfer>,
}

impl Ledger {
    pub fn insert(&mut self, account: Account, amount: u64) -> Option<u64> {
        self.balances.insert(account, amount)
    }

    pub fn balance(&self, account: &Account) -> Result<u64, Error> {
        self.balances
            .get(account)
            .copied()
            .ok_or_else(|| Error::Missing(account.clone()))
    }

    pub fn history(&self) -> &[Transfer] {
        &self.history
    }

    pub fn apply(&mut self, transfer: Transfer) -> Result<(), Error> {
        if transfer.from == transfer.to {
            return Err(Error::SameAccount);
        }

        if transfer.amount == 0 {
            return Err(Error::BadAmount);
        }

        let available = self.balance(&transfer.from)?;
        let previous = self.balance(&transfer.to)?;

        let debit = available
            .checked_sub(transfer.amount)
            .ok_or(Error::Insufficient {
                available,
                requested: transfer.amount,
            })?;
        let credit = previous
            .checked_add(transfer.amount)
            .ok_or(Error::Overflow)?;

        self.balances.insert(transfer.from.clone(), debit);
        self.balances.insert(transfer.to.clone(), credit);
        self.history.push(transfer);

        Ok(())
    }

    pub fn apply_record(&mut self, record: &str) -> Result<(), Error> {
        self.apply(record.parse()?)
    }
}
