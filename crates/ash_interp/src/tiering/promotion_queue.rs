//! Orders the top-tier compiles that ash proposes.
//!
//! The promoter runs its jobs in the order it receives them, and one compile
//! holds the LLVM module for its whole length. A loop owner proposed when its
//! baseline installed, with several re-tier entries to build, kept every later
//! proposal waiting behind it, including the loops that compiled code had
//! counted hot. Proposals wait here instead and the promoter is handed one job
//! at a time. A proposal that rests on loop iterations somebody counted, in the
//! interpreter or in compiled code, runs before one made when a baseline
//! installed, a job whose loops have stopped counting runs last, and arrival
//! order decides the rest: the loop that reached its threshold first is the
//! hotter one. A second proposal for a function already waiting adds its
//! evidence to the job, and the calls of a function that has landed take the
//! place in line the function had.
use super::{TieredSharedCtx, tiered_compile_tier};
use beadie::TieredBound;
use std::collections::HashMap;
use std::sync::{Arc, Mutex, PoisonError};

#[derive(Default)]
pub(crate) struct PromotionQueue {
    state: Mutex<Queue<TieredBound>>,
}

/// Where a job stands in arrival order: its own arrival, or the arrival of the
/// function it follows and then its own.
type Seq = (u64, u64);

struct Job<B> {
    findex: usize,
    bound: B,
    calls: u32,
    /// Loop iterations, counted in the interpreter or in compiled code, or the
    /// loops of a function that reached the top tier, are the evidence behind
    /// this proposal.
    counted: bool,
    /// Iterations the function's compiled loops had counted when it was
    /// queued, if it has any.
    iterations: Option<u64>,
    seq: Seq,
}

struct Queue<B> {
    pending: Vec<Job<B>>,
    /// A job handed to the promoter has not finished.
    busy: bool,
    arrivals: u64,
    /// Where each function that was handed to the promoter stood.
    landed: HashMap<usize, u64>,
}

impl<B> Default for Queue<B> {
    fn default() -> Self {
        Queue {
            pending: Vec::new(),
            busy: false,
            arrivals: 0,
            landed: HashMap::new(),
        }
    }
}

/// Smaller runs first. A job whose compiled loops have not counted an
/// iteration since it was queued has probably finished; it goes last, and is
/// still compiled.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Rank {
    idle: bool,
    uncounted: bool,
    seq: Seq,
}

/// Whether compiled loops that counted `then` iterations when a job was
/// queued have counted nothing since. A function with no compiled loop has
/// no count to compare, and is never idle.
fn counted_nothing(then: Option<u64>, now: Option<u64>) -> bool {
    then.is_some() && then == now
}

impl<B> Queue<B> {
    /// Queue a proposal. `parent` is the function whose loops make it, if any.
    fn push(
        &mut self,
        findex: usize,
        bound: B,
        calls: u32,
        counted: bool,
        iterations: Option<u64>,
        parent: Option<usize>,
    ) {
        if let Some(job) = self.pending.iter_mut().find(|j| j.findex == findex) {
            job.counted |= counted;
            return;
        }
        let arrival = self.arrivals;
        self.arrivals += 1;
        let seq = match parent.and_then(|p| self.landed.get(&p)) {
            Some(&at) => (at, arrival),
            None => (arrival, 0),
        };
        self.pending.push(Job {
            findex,
            bound,
            calls,
            counted,
            iterations,
            seq,
        });
    }

    /// The job the promoter runs next, if it is free. `iterations` reads the
    /// count of a function's compiled loops now.
    fn take(&mut self, iterations: impl Fn(usize) -> Option<u64>) -> Option<Job<B>> {
        if self.busy {
            return None;
        }
        let best = (0..self.pending.len()).min_by_key(|&i| {
            let job = &self.pending[i];
            Rank {
                idle: counted_nothing(job.iterations, iterations(job.findex)),
                uncounted: !job.counted,
                seq: job.seq,
            }
        })?;
        self.busy = true;
        let job = self.pending.swap_remove(best);
        self.landed.insert(job.findex, job.seq.0);
        Some(job)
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
/// on loop iterations that somebody counted. `parent` is the function that
/// reached the top tier and whose loops call `findex`.
pub(crate) fn submit(
    ctx: &Arc<TieredSharedCtx>,
    bound: TieredBound,
    findex: usize,
    calls: u32,
    counted: bool,
    parent: Option<usize>,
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
    ctx.promotions
        .state
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .push(findex, bound, calls, counted, iterations, parent);
    pump(ctx);
}

/// Hand the promoter the best waiting job, if it is free.
fn pump(ctx: &Arc<TieredSharedCtx>) {
    let job = ctx
        .promotions
        .state
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .take(|findex| iterations_of(ctx, findex));
    let Some(job) = job else {
        return;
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

    fn none(_: usize) -> Option<u64> {
        None
    }

    fn order(queue: &mut Queue<()>, now: impl Fn(usize) -> Option<u64> + Copy) -> Vec<usize> {
        let mut out = Vec::new();
        while let Some(job) = queue.take(now) {
            out.push(job.findex);
            queue.busy = false;
        }
        out
    }

    #[test]
    fn a_proposal_with_counted_loops_runs_before_one_without() {
        let mut q = Queue::default();
        q.push(1, (), 0, false, None, None);
        q.push(2, (), 0, true, None, None);
        assert_eq!(order(&mut q, none), vec![2, 1]);
    }

    #[test]
    fn the_same_evidence_keeps_its_arrival_order() {
        let mut q = Queue::default();
        for f in [5, 3, 9] {
            q.push(f, (), 0, true, None, None);
        }
        assert_eq!(order(&mut q, none), vec![5, 3, 9]);
    }

    #[test]
    fn a_job_that_stopped_counting_goes_last_whatever_its_evidence() {
        let mut q = Queue::default();
        q.push(1, (), 0, true, Some(40), None);
        q.push(2, (), 0, false, Some(7), None);
        // function 1 has counted nothing since it was queued, function 2 has
        let now = |f: usize| Some(if f == 1 { 40 } else { 90 });
        assert_eq!(order(&mut q, now), vec![2, 1]);
    }

    #[test]
    fn a_second_proposal_adds_its_evidence_and_keeps_its_place() {
        let mut q = Queue::default();
        q.push(1, (), 0, false, None, None);
        q.push(2, (), 0, true, None, None);
        q.push(1, (), 0, true, None, None);
        assert_eq!(q.pending.len(), 2);
        // 1 arrived before 2 and is counted now
        assert_eq!(order(&mut q, none), vec![1, 2]);
    }

    #[test]
    fn the_calls_of_a_landed_function_take_its_place_in_line() {
        let mut q = Queue::default();
        q.push(10, (), 0, true, None, None);
        q.push(20, (), 0, true, None, None);
        let first = q.take(none).expect("a job");
        assert_eq!(first.findex, 10);
        q.busy = false;
        q.push(30, (), 0, true, None, None);
        // 10's loops call 11 and 12, which arrive after 20 and 30 did
        q.push(11, (), 0, true, None, Some(10));
        q.push(12, (), 0, true, None, Some(10));
        assert_eq!(order(&mut q, none), vec![11, 12, 20, 30]);
    }

    #[test]
    fn the_calls_of_a_function_that_never_landed_arrive_in_turn() {
        let mut q = Queue::default();
        q.push(10, (), 0, true, None, None);
        q.push(11, (), 0, true, None, Some(99));
        assert_eq!(order(&mut q, none), vec![10, 11]);
    }

    #[test]
    fn nothing_is_handed_out_while_the_promoter_is_busy() {
        let mut q = Queue::default();
        q.push(1, (), 0, true, None, None);
        q.push(2, (), 0, true, None, None);
        assert!(q.take(none).is_some());
        assert!(q.take(none).is_none());
        q.busy = false;
        assert!(q.take(none).is_some());
        q.busy = false;
        assert!(q.take(none).is_none());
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
