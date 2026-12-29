//! Orders the top-tier compiles that ash proposes.
//!
//! The promoter runs its jobs in the order it receives them, and one compile
//! holds the LLVM module for its whole length. A loop owner proposed when its
//! baseline installed, with several re-tier entries to build, kept every later
//! proposal waiting behind it, including the loops that compiled code had
//! counted hot. Proposals wait here instead and the promoter is handed one job
//! at a time. A proposal a compiled loop earned runs before one made without
//! evidence, a job whose loops have stopped counting runs last, and arrival
//! order decides the rest: the loop that reached its threshold first is the
//! hotter one.
use super::{TieredSharedCtx, tiered_compile_tier};
use beadie::TieredBound;
use std::sync::{Arc, Mutex, PoisonError};

#[derive(Default)]
pub(crate) struct PromotionQueue {
    state: Mutex<State>,
}

#[derive(Default)]
struct State {
    pending: Vec<Job>,
    /// A job handed to the promoter has not finished.
    busy: bool,
    next_seq: u64,
}

struct Job {
    findex: usize,
    bound: TieredBound,
    calls: u32,
    /// Compiled loops, or the loops of a function that reached the top tier,
    /// counted the heat behind this proposal.
    counted: bool,
    /// Iterations the function's compiled loops had counted when it was
    /// queued, if it has any.
    iterations: Option<u64>,
    seq: u64,
}

/// Smaller runs first. A job whose compiled loops have not counted an
/// iteration since it was queued has probably finished; it goes last, and is
/// still compiled.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Rank {
    idle: bool,
    uncounted: bool,
    seq: u64,
}

/// Whether compiled loops that counted `then` iterations when a job was
/// queued have counted nothing since. A function with no compiled loop has
/// no count to compare, and is never idle.
fn counted_nothing(then: Option<u64>, now: Option<u64>) -> bool {
    then.is_some() && then == now
}

fn rank(job: &Job, iterations_now: Option<u64>) -> Rank {
    Rank {
        idle: counted_nothing(job.iterations, iterations_now),
        uncounted: !job.counted,
        seq: job.seq,
    }
}

/// Releases the promoter's slot when its job ends, however it ends: the job
/// ran, was found stale, or was dropped without running.
struct Turn(Arc<TieredSharedCtx>);

impl Drop for Turn {
    fn drop(&mut self) {
        self.0
            .promotions
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .busy = false;
        pump(&self.0);
    }
}

fn iterations_of(ctx: &TieredSharedCtx, findex: usize) -> Option<u64> {
    let slot = ctx.cranelift.lock().unwrap_or_else(PoisonError::into_inner);
    slot.as_ref()?.as_ref()?.ctx.loop_iterations(findex)
}

/// Queue the top-tier compile of `findex`. `calls` is what the compile is told
/// about the function's interpreted entries. `counted` says the proposal rests
/// on iterations that compiled code counted.
pub(crate) fn submit(
    ctx: &Arc<TieredSharedCtx>,
    bound: TieredBound,
    findex: usize,
    calls: u32,
    counted: bool,
) {
    if super::direct_promotions() {
        if let Some(adapter) = ctx.adapter.upgrade() {
            let job_ctx = Arc::clone(ctx);
            adapter.force_promote(&bound, 1, move |bead| {
                tiered_compile_tier(&job_ctx, 1, findex, bead, true, calls)
            });
        }
        return;
    }
    let iterations = iterations_of(ctx, findex);
    {
        let mut state = ctx
            .promotions
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if state.pending.iter().any(|j| j.findex == findex) {
            return;
        }
        let seq = state.next_seq;
        state.next_seq += 1;
        state.pending.push(Job {
            findex,
            bound,
            calls,
            counted,
            iterations,
            seq,
        });
    }
    pump(ctx);
}

/// Hand the promoter the best waiting job, if it is free.
fn pump(ctx: &Arc<TieredSharedCtx>) {
    let job = {
        let mut state = ctx
            .promotions
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if state.busy || state.pending.is_empty() {
            return;
        }
        let best = (0..state.pending.len())
            .min_by_key(|&i| {
                let job = &state.pending[i];
                rank(job, iterations_of(ctx, job.findex))
            })
            .expect("pending is not empty");
        state.busy = true;
        state.pending.swap_remove(best)
    };
    let Some(adapter) = ctx.adapter.upgrade() else {
        // The runtime is going away; nothing will run what is left.
        ctx.promotions
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .busy = false;
        return;
    };
    let turn = Turn(Arc::clone(ctx));
    let job_ctx = Arc::clone(ctx);
    let (findex, calls) = (job.findex, job.calls);
    // A refusal drops the closure, and its turn with it, which hands the
    // promoter to the next job.
    adapter.force_promote(&job.bound, 1, move |bead| {
        let _turn = turn;
        tiered_compile_tier(&job_ctx, 1, findex, bead, true, calls)
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    fn r(idle: bool, uncounted: bool, seq: u64) -> Rank {
        Rank {
            idle,
            uncounted,
            seq,
        }
    }

    #[test]
    fn a_proposal_with_counted_loops_runs_before_one_without() {
        assert!(r(false, false, 9) < r(false, true, 1));
    }

    #[test]
    fn the_same_evidence_keeps_its_arrival_order() {
        assert!(r(false, false, 1) < r(false, false, 2));
        assert!(r(false, true, 1) < r(false, true, 2));
    }

    #[test]
    fn a_job_that_stopped_counting_goes_last_whatever_its_evidence() {
        assert!(r(false, true, 9) < r(true, false, 1));
    }

    #[test]
    fn a_count_that_did_not_move_is_idle() {
        assert!(counted_nothing(Some(40), Some(40)));
        assert!(counted_nothing(Some(0), Some(0)));
    }

    #[test]
    fn a_count_that_moved_or_reset_is_running() {
        assert!(!counted_nothing(Some(40), Some(300)));
        assert!(!counted_nothing(Some(9000), Some(12)));
    }

    #[test]
    fn a_function_with_no_compiled_loop_is_never_idle() {
        assert!(!counted_nothing(None, None));
        assert!(!counted_nothing(None, Some(5)));
    }
}
