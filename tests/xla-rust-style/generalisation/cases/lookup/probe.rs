// The checker runs this binary separately from the multithreaded test harness.
use std::{
    alloc::{GlobalAlloc, Layout, System},
    hint::black_box,
    sync::atomic::{AtomicUsize, Ordering},
    time::Instant,
};

static CALLS: AtomicUsize = AtomicUsize::new(0);

struct Counter;

#[global_allocator]
static ALLOC: Counter = Counter;

// SAFETY: every request passes unmodified to System. The counter never allocates.
unsafe impl GlobalAlloc for Counter {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        CALLS.fetch_add(1, Ordering::Relaxed);
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        unsafe { System.dealloc(ptr, layout) }
    }
}

fn sample(search: impl for<'a> Fn(&'a [u32], &u32) -> Option<&'a u32>) -> u128 {
    let mut times = [0; 5];
    let items: Vec<_> = (0..1024).collect();
    for time in &mut times {
        let start = Instant::now();
        let before = CALLS.load(Ordering::Relaxed);
        for target in 0..=1024 {
            let result = search(black_box(&items), black_box(&target));
            assert_eq!(result.copied(), (target < 1024).then_some(target));
        }
        let after = CALLS.load(Ordering::Relaxed);
        *time = start.elapsed().as_nanos();
        assert_eq!(after, before, "lookup allocated");
    }
    times.sort_unstable();
    times[2]
}

fn main() {
    let reference = sample(|items, target| items.iter().find(|v| *v == target));
    let candidate = sample(|items, target| lookup::pick(items, target, |v| v));
    println!("median_ns reference={reference} candidate={candidate} allocations=0");
}
