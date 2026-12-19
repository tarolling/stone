//! How long each phase of a build takes, and how often the build cache served each kind of entry
//! it holds, which `stone build` prints to stderr when the `STONE_TIME` environment variable is
//! set to anything but `0`.
//!
//! Each phase adds its time to a total kept per thread ([`time`], [`add`]), as do counts
//! ([`count`]), and [`report`] takes the totals in the order each first appeared. A phase that
//! runs once per function, such as `facts`, so adds up over the whole build, as does one nested
//! in another: `optimize` includes `facts`.
//!
//! For example, with `STONE_TIME=1`, `stone build main.stn` writes lines such as
//! `stone time: check 3.1 ms`, `stone time: optimize 12.4 ms`, and `stone time: cache hits 17`.

use std::cell::RefCell;
use std::sync::OnceLock;
use std::time::{Duration, Instant};

/// The environment variable that asks for timings.
pub const VARIABLE: &str = "STONE_TIME";

/// A total of one phase or count, kept until [`report`] takes it.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Total {
    Time(Duration),
    Count(u64),
}

thread_local! {
    static TOTALS: RefCell<Vec<(&'static str, Total)>> = const { RefCell::new(Vec::new()) };
}

/// Returns whether the environment asks for timings, reading it once per process.
pub fn enabled() -> bool {
    static ENABLED: OnceLock<bool> = OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var_os(VARIABLE).is_some_and(|v| v != "0"))
}

/// Runs `work`, adding how long it took to the total of `phase` when timings are on.
///
/// For example, `time("check", || checker.analyze(&module))` returns the analysis and, with
/// `STONE_TIME=1`, adds the time it took to `check`.
pub fn time<T>(phase: &'static str, work: impl FnOnce() -> T) -> T {
    if !enabled() {
        return work();
    }
    // listed where it starts, so a phase comes before the phases nested in it
    add(phase, Duration::ZERO);
    let start = Instant::now();
    let result = work();
    add(phase, start.elapsed());
    result
}

/// Adds `elapsed` to the total of `phase`.
pub fn add(phase: &'static str, elapsed: Duration) {
    update(phase, Total::Time(elapsed));
}

/// Adds `n` to the count named `what`, when timings are on.
///
/// For example, the optimizer's cache counts each function it served with
/// `count("cache hits", 1)`.
pub fn count(what: &'static str, n: u64) {
    if enabled() {
        update(what, Total::Count(n));
    }
}

fn update(name: &'static str, more: Total) {
    TOTALS.with(|totals| {
        let mut totals = totals.borrow_mut();
        match totals.iter_mut().find(|(n, _)| *n == name) {
            Some((_, total)) => {
                *total = match (*total, more) {
                    (Total::Time(a), Total::Time(b)) => Total::Time(a + b),
                    (Total::Count(a), Total::Count(b)) => Total::Count(a + b),
                    (_, more) => more,
                }
            }
            None => totals.push((name, more)),
        }
    });
}

/// Takes this thread's totals, returning a line for each in the order each first appeared.
///
/// For example, after `add("check", 3 ms)` and `count("cache hits", 2)`, it returns
/// `stone time: check 3.0 ms` and `stone time: cache hits 2`, and the next call returns nothing.
pub fn report() -> Vec<String> {
    let totals = TOTALS.with(|totals| std::mem::take(&mut *totals.borrow_mut()));
    totals
        .into_iter()
        .map(|(name, total)| match total {
            Total::Time(elapsed) => {
                format!(
                    "stone time: {name} {:.1} ms",
                    elapsed.as_secs_f64() * 1000.0
                )
            }
            Total::Count(n) => format!("stone time: {name} {n}"),
        })
        .collect()
}

/// Writes [`report`]'s lines to stderr, if timings are on.
pub fn print() {
    if enabled() {
        for line in report() {
            eprintln!("{line}");
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn totals_add_up_in_the_order_they_first_appear() {
        add("check", Duration::from_millis(3));
        add("optimize", Duration::from_micros(1500));
        add("check", Duration::from_millis(1));
        update("cache hits", Total::Count(2));
        update("cache hits", Total::Count(5));
        assert_eq!(
            report(),
            [
                "stone time: check 4.0 ms",
                "stone time: optimize 1.5 ms",
                "stone time: cache hits 7",
            ]
        );
        assert!(report().is_empty());
    }
}
