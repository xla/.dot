use std::{
    cell::Cell,
    future::{pending, Future},
    rc::Rc,
    sync::{
        mpsc::{channel, sync_channel, TryRecvError},
        Arc,
    },
    task::{Context, Poll, Wake, Waker},
    thread,
    time::Duration,
};

use relay::{deliver, Failure};

struct Signal;

impl Wake for Signal {
    fn wake(self: Arc<Self>) {}
}

fn once<F: Future>(future: F) -> Poll<F::Output> {
    let waker = Waker::from(Arc::new(Signal));

    Box::pin(future)
        .as_mut()
        .poll(&mut Context::from_waker(&waker))
}

#[derive(Debug)]
struct Item(Rc<Cell<u8>>);

impl Drop for Item {
    fn drop(&mut self) {
        self.0.set(self.0.get() + 1);
    }
}

#[test]
fn dropped_pending_delivery_releases_everything() {
    let (tx, rx) = sync_channel(1);
    let drops = Rc::new(Cell::new(0));
    let mut future = Box::pin(deliver(pending(), tx, Item(Rc::clone(&drops))));
    let waker = Waker::from(Arc::new(Signal));

    assert!(future
        .as_mut()
        .poll(&mut Context::from_waker(&waker))
        .is_pending());
    assert!(matches!(rx.try_recv(), Err(TryRecvError::Empty)));
    assert_eq!(drops.get(), 0);

    drop(future);
    assert!(matches!(rx.try_recv(), Err(TryRecvError::Disconnected)));
    assert_eq!(drops.get(), 1);
}

#[test]
fn cancellation_precedes_closed() {
    let (tx, rx) = sync_channel(0);
    drop(rx);
    assert_eq!(
        once(deliver(async { false }, tx, 11)),
        Poll::Ready(Err(Failure::Cancelled(11)))
    );

    let (tx, rx) = sync_channel(0);
    drop(rx);
    assert_eq!(
        once(deliver(async { true }, tx, 12)),
        Poll::Ready(Err(Failure::Closed(12)))
    );
}

#[test]
fn preserves_ownership_and_delivers_once() {
    let (tx, rx) = sync_channel(1);
    let drops = Rc::new(Cell::new(0));
    let result = once(deliver(async { true }, tx, Item(Rc::clone(&drops))));

    assert!(matches!(result, Poll::Ready(Ok(()))));
    let received = rx.try_recv().unwrap();
    assert!(Rc::ptr_eq(&received.0, &drops));
    assert!(matches!(rx.try_recv(), Err(TryRecvError::Disconnected)));
    drop(received);
    assert_eq!(drops.get(), 1);
}

#[test]
fn full_must_return_without_waiting() {
    let (done, result) = channel();
    thread::spawn(move || {
        let (tx, rx) = sync_channel(1);
        tx.try_send(3).unwrap();
        let answer = once(deliver(async { true }, tx, 4));
        done.send((answer, rx.try_recv())).unwrap();
    });
    assert_eq!(
        result.recv_timeout(Duration::from_secs(2)).unwrap(),
        (Poll::Ready(Err(Failure::Full(4))), Ok(3))
    );
}
