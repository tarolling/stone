use std::sync::atomic::{AtomicUsize, Ordering};
use std::thread;

const PARTS: usize = 64;

fn chain(mut n: u64) -> u64 {
    let mut steps = 0;
    while n != 1 {
        n = if n % 2 == 0 { n / 2 } else { 3 * n + 1 };
        steps += 1;
    }
    steps
}

/// The longest chain of the starts from `lo` up to `hi`, and its first start.
fn longest(lo: u64, hi: u64) -> (u64, u64) {
    let mut best = (0, 0);
    for start in lo..hi {
        let steps = chain(start);
        if steps > best.0 {
            best = (steps, start);
        }
    }
    best
}

fn main() {
    let limit: u64 = std::env::args().nth(1).unwrap().parse().unwrap();
    let size = limit.div_ceil(PARTS as u64);
    let threads = thread::available_parallelism().map_or(1, |n| n.get());
    let next = AtomicUsize::new(0);
    // each thread takes the next part until none is left
    let found: Vec<(usize, (u64, u64))> = thread::scope(|scope| {
        let handles: Vec<_> = (0..threads)
            .map(|_| {
                scope.spawn(|| {
                    let mut mine = Vec::new();
                    loop {
                        let p = next.fetch_add(1, Ordering::Relaxed);
                        if p >= PARTS {
                            break mine;
                        }
                        let lo = (p as u64 * size).max(1);
                        let hi = ((p as u64 + 1) * size).min(limit);
                        mine.push((p, longest(lo, hi)));
                    }
                })
            })
            .collect();
        handles
            .into_iter()
            .flat_map(|handle| handle.join().unwrap())
            .collect()
    });
    let mut parts = vec![(0, 0); PARTS];
    for (p, best) in found {
        parts[p] = best;
    }
    let mut best = (0, 0);
    for part in parts {
        if part.0 > best.0 {
            best = part;
        }
    }
    println!("{}", best.1);
}
