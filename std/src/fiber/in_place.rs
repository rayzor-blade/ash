//! A wait that holds its OS thread: for a thread the runtime did not create,
//! and for one whose fiber cannot be suspended.

use super::{WaitStatus, Waiter, claim_timeout, finish_wait, wait_status};
use std::time::{Duration, Instant};

/// Wait until `waiter` is notified (true) or `deadline` passes (false),
/// stopping for a collection between looks. The pause between looks doubles
/// from 50us up to `longest_pause`.
pub(super) fn wait_in_place(
    waiter: Waiter,
    deadline: Option<Instant>,
    longest_pause: Duration,
) -> bool {
    let mut pause = Duration::from_micros(50);
    loop {
        // A registered mutator that never reaches a safepoint holds up every
        // world stop for as long as it waits.
        crate::rt::gc_safepoint();
        match wait_status(waiter.token) {
            Some(WaitStatus::Notified) => {
                finish_wait(waiter.token);
                return true;
            }
            Some(WaitStatus::TimedOut) | None => {
                finish_wait(waiter.token);
                return false;
            }
            Some(WaitStatus::Waiting) => {}
        }
        if deadline.is_some_and(|limit| Instant::now() >= limit) {
            let _ = claim_timeout(waiter.token);
            return finish_wait(waiter.token) == Some(WaitStatus::Notified);
        }
        std::thread::sleep(pause);
        pause = (pause * 2).min(longest_pause);
    }
}
