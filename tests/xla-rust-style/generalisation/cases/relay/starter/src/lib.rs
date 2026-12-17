use std::{future::Future, sync::mpsc::SyncSender};

#[derive(Debug, PartialEq)]
pub enum Failure<T> {
    Cancelled(T),
    Full(T),
    Closed(T),
}

pub async fn deliver<T, F>(gate: F, sender: SyncSender<T>, item: T) -> Result<(), Failure<T>>
where
    F: Future<Output = bool>,
{
    todo!()
}
