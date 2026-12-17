#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Id(String);

impl From<&str> for Id {
    fn from(value: &str) -> Self {
        Self(value.to_owned())
    }
}

impl Id {
    pub fn as_str(&self) -> &str {
        &self.0
    }
}
