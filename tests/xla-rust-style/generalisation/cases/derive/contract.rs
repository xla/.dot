use derive::Tag;

#[derive(Tag)]
struct Local;

mod nested {
    /// This struct has an attribute.
    #[derive(derive::Tag)]
    pub struct PublicTag;

    #[allow(dead_code)]
    #[derive(derive::Tag)]
    pub(crate) struct Restricted;
}

#[test]
fn public_tags() {
    const TAG: &str = nested::PublicTag::TAG;
    assert_eq!(TAG, "PublicTag");
    assert_eq!(nested::Restricted::TAG, "Restricted");
    assert_eq!(Local::TAG, "Local");
    assert_eq!(derive::VERSION, 1);
}
