//! The calls a promoted loop keeps making.
//!
//! Compiled callers do not tick a callee, so a function called from a loop
//! stays on the tier below after the function that holds the loop reaches
//! LLVM. When that function lands, the direct calls its optimized body still
//! makes inside a loop are proposed for the top tier as well. Each runs at
//! least once per iteration, so the loop's own heat is theirs, and no call
//! site carries a counter.
use super::{TierMode, TieredSharedCtx};
use beadie::TieredBound;
use std::sync::Arc;
use std::sync::atomic::Ordering;

/// Callees proposed for one function, so a wide loop cannot flood the
/// promoter.
const PER_FUNCTION: usize = 8;

/// The bead of `findex`, from the registry that holds it: the interpreter's,
/// or the worker's for a function first reached from compiled code.
pub(crate) fn bound_for(ctx: &TieredSharedCtx, findex: usize) -> Option<TieredBound> {
    let interpreter = ctx
        .hot_bounds
        .lock()
        .expect("hot_bounds mutex poisoned")
        .get(&findex)
        .cloned();
    interpreter.or_else(|| {
        ctx.worker_beads
            .lock()
            .expect("worker_beads mutex poisoned")
            .get(&findex)
            .cloned()
    })
}

/// Whether `findex` has run on a lower tier: a function nothing has called
/// holds a stub sentinel in its slot, and has no heat to inherit.
fn has_code(ctx: &TieredSharedCtx, findex: usize) -> bool {
    if ctx.arrays.functions_ptrs == 0 || findex >= ctx.max_findex.load(Ordering::Acquire) {
        return false;
    }
    // SAFETY: `functions_ptrs` holds `max_findex` slots for the run.
    let slot = unsafe { *(ctx.arrays.functions_ptrs as *const usize).add(findex) };
    slot >= ash_core::stub_bridge::STUB_SENTINEL_LIMIT as usize
}

/// Propose the loop callees of `findex`, which has just reached the top tier.
pub(crate) fn propose(ctx: &Arc<TieredSharedCtx>, findex: usize) {
    if ctx.mode != TierMode::Auto || ctx.hot_reload || super::no_callee_proposals() {
        return;
    }
    let bytecode = ctx.bytecode();
    let Some(raw) = bytecode
        .functions
        .iter()
        .find(|f| f.findex as usize == findex)
    else {
        return;
    };
    let mut proposed = 0;
    for callee in ash_core::llvm::air::loop_callees(&bytecode, raw, false) {
        if proposed == PER_FUNCTION {
            break;
        }
        if !has_code(ctx, callee)
            || ctx
                .llvm_done
                .lock()
                .expect("llvm_done mutex poisoned")
                .contains(&callee)
        {
            continue;
        }
        let Some(bound) = bound_for(ctx, callee) else {
            continue;
        };
        // One proposal per function, whoever makes it.
        if !ctx
            .loops_proposed
            .lock()
            .expect("loops_proposed mutex poisoned")
            .insert(callee)
        {
            continue;
        }
        // The top tier asks for a frame that still has work left; a callee
        // of a running loop is the shape it accepts.
        ctx.called_from_loop
            .lock()
            .expect("called_from_loop mutex poisoned")
            .insert(callee);
        ash_core::llvm::air::note_hot_callee(callee);
        // The loop calls the copy its promotion carries. A standalone body
        // only serves the other callers, so it waits behind work that a
        // running loop is still blocked on.
        if ash_core::llvm::air::is_lowered_callee(callee) {
            super::promotion_queue::submit(ctx, bound, callee, u32::MAX, false, None);
        } else {
            super::promotion_queue::submit(ctx, bound, callee, u32::MAX, true, Some(findex));
        }
        proposed += 1;
        if ctx.tier_log {
            eprintln!("[tier] callee proposes findex={callee} tier=llvm (loop of {findex})");
        }
    }
}
