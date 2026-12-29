//! AIR V2 preparation for the LLVM tier.
//!
//! LLVM consumes the verified typed SSA graph directly. Serialization is a
//! compatibility boundary for opcode consumers and is deliberately absent
//! from this module: neither ordinary JIT functions nor OSR entries are ever
//! reconstructed as HashLink bytecode.

use std::sync::OnceLock;

use crate::air_pipeline::{
    self, AirOptLevel, AirPassOptions, AshModule, CalleeView, PipelineError,
};
use crate::bytecode::DecodedBytecode;
use crate::types::HLFunction;

/// Lower and optimize one function for the LLVM backend.
///
/// The serializer (`air::v2::serialize`) exists for opcode consumers such as
/// `--emit-optimized`; the LLVM backend is not one and takes the verified
/// SSA function itself. The hot-reload restrictions live here, at the AIR
/// boundary.
pub(crate) fn prepare_llvm(
    bc: &DecodedBytecode,
    f: &HLFunction,
    hot_reload: bool,
    callees: CalleeView,
) -> Result<(air::v2::ir::Function, bool), PipelineError> {
    let level = level();
    let callees = if hot_reload {
        CalleeView::ReloadStable
    } else {
        callees
    };
    let module = AshModule::new(bc).with_callees(callees);
    let opts = pass_options();
    // Through the shared cache, not a private pipeline run. AIR for a findex
    // is a pure function of (level, fma, callees), which is exactly
    // what AirConfigKey keys on, so promotion has no reason to recompute what
    // the Cranelift tier already produced -- and in Auto mode Cranelift always
    // runs first, so this is a hit. Recomputing meant every LLVM promotion
    // redid lowering, the whole pass manager, and verification for a function
    // whose optimized SSA was already sitting in memory.
    let cfg = air_pipeline::AirConfigKey {
        level,
        fma: opts.fma,
        callees,
    };
    let opt = air_pipeline::optimized_with_config(&module, f, cfg)?;
    // What this body bound: the callees it copied in, and, with the callees
    // visible, the ones it calls by address rather than through a slot. A
    // reload of any of them sends future calls to this body back to the
    // interpreter. Under hot reload the only offered callee is pinned too,
    // because an already active LLVM frame cannot be invalidated.
    let inlined = opt.ir.inline_sites.iter().map(|site| site.callee as usize);
    let called = opt.ir.blocks.iter().flat_map(|b| {
        b.instrs.iter().filter_map(|i| match i {
            air::v2::ir::Instr::Call { fun, .. } if callees != CalleeView::None => Some(*fun),
            _ => None,
        })
    });
    crate::reload::note_inlined(f.findex as usize, inlined.chain(called));
    // Where every function keeps a shadow frame, one no trace can be taken
    // inside needs none.
    let frameless = callees == CalleeView::Frameless && module.frameless(f.findex as usize);
    Ok((opt.ir.clone(), frameless))
}

/// The v2 opt level, from `ASH_AIR_LEVEL` — the same variable, and now the
/// same default, as [`air_pipeline::default_level`], which is what the
/// Cranelift tier and the interpreter's SSA body already consume.
///
/// This used to default to O2 while the shared cache defaulted to O3, and
/// the two passes that differ are exactly the two that matter: the inliner,
/// and SROA behind it. HL hands every `new C(...)` straight to a constructor
/// call, so an allocation escapes until that constructor is inlined — which
/// meant the LLVM tier kept per-iteration allocations the Cranelift tier had
/// already dissolved, and mandelbrot's LLVM code ran ~2x slower than its
/// Cranelift code (917ms against 420ms, two `hlp_alloc_obj` calls per
/// escape-loop iteration visible in the IR). The top tier was optimizing
/// less than the middle one.
fn level() -> AirOptLevel {
    air_pipeline::default_level()
}

/// v2 pass options. Only the FMA peephole is exposed, via `--no-fma`,
/// because it is the one pass whose output is observable as a *different
/// number* rather than as different code — see the module docs on fusion.
fn pass_options() -> AirPassOptions {
    let mut o = AirPassOptions::default();
    o.fma = air_pipeline::fma();
    o
}

/// The optimized AIR the LLVM tier lowers for `f`.
///
/// The same key `prepare_llvm` will ask under, because it is the same
/// question about the same body. Asking `optimized` here instead meant
/// asking the cache under `CalleeView::All` while handing it a
/// module with the callees hidden: on a miss that stores a body lowered
/// WITHOUT the inliner under the key every other consumer -- the
/// interpreter, the Cranelift tier, the OSR sites -- reads for the body
/// lowered WITH it, and whichever caller reached the findex first decided
/// for all of them. Only reachable under --hot-reload, which is the one
/// configuration that uses a restricted callee view.
fn promotion_air(
    bc: &DecodedBytecode,
    f: &HLFunction,
    hot_reload: bool,
) -> Option<std::sync::Arc<air_pipeline::Optimized>> {
    let callees = if hot_reload {
        CalleeView::ReloadStable
    } else {
        CalleeView::All
    };
    let m = AshModule::new(bc).with_callees(callees);
    let cfg = air_pipeline::AirConfigKey {
        level: level(),
        fma: pass_options().fma,
        callees,
    };
    air_pipeline::optimized_with_config(&m, f, cfg).ok()
}

/// Direct callees that the optimized body of `f` still calls from inside a
/// loop: the calls the inliner left, on the path that repeats.
///
/// A function the tier promotes for its loop runs these once per iteration at
/// least, so they are as hot as the loop is. Ascending, without `f` itself.
pub fn loop_callees(bc: &DecodedBytecode, f: &HLFunction, hot_reload: bool) -> Vec<usize> {
    let Some(opt) = promotion_air(bc, f, hot_reload) else {
        return Vec::new();
    };
    let ir = &opt.ir;
    let cfg = air::v2::CfgInfo::build(ir);
    let forest = air::v2::LoopForest::analyze(ir, &cfg);
    let mut found = std::collections::BTreeSet::new();
    for lp in &forest.loops {
        for b in &lp.blocks {
            for instr in &ir.blocks[b.idx()].instrs {
                if let air::v2::ir::Instr::Call { fun, .. } = instr
                    && *fun != f.findex as usize
                {
                    found.insert(*fun);
                }
            }
        }
    }
    found.into_iter().collect()
}

/// Direct callees that `f` calls, but only from outside every loop: calls the
/// repeating path never makes, so nothing they cost recurs. Ascending, without
/// `f` itself.
pub fn outside_loop_callees(bc: &DecodedBytecode, f: &HLFunction, hot_reload: bool) -> Vec<usize> {
    let Some(opt) = promotion_air(bc, f, hot_reload) else {
        return Vec::new();
    };
    let ir = &opt.ir;
    let cfg = air::v2::CfgInfo::build(ir);
    let forest = air::v2::LoopForest::analyze(ir, &cfg);
    let mut in_loop = std::collections::BTreeSet::new();
    for lp in &forest.loops {
        for b in &lp.blocks {
            in_loop.insert(b.idx());
        }
    }
    let mut looped = std::collections::BTreeSet::new();
    let mut outside = std::collections::BTreeSet::new();
    for (i, block) in ir.blocks.iter().enumerate() {
        for instr in &block.instrs {
            if let air::v2::ir::Instr::Call { fun, .. } = instr
                && *fun != f.findex as usize
            {
                if in_loop.contains(&i) {
                    looped.insert(*fun);
                } else {
                    outside.insert(*fun);
                }
            }
        }
    }
    outside.difference(&looped).copied().collect()
}

/// Whether promoting this function needs the inliner to see bodies other than
/// its own — the question that decides whether it compiles into a private
/// module or the shared one.
///
/// A private module is much cheaper to emit: MCJIT produces a module's object
/// whole, so the shared one costs everything promoted so far (35-71ms of
/// codegen per promotion against 0-7ms). That buys nothing, though, if the
/// function's hot path calls something the module does not contain, because
/// the call then survives as a call to an external declaration.
///
/// The discriminator is a call the AIR inliner did not already remove, on the
/// path that actually runs:
///
/// - A loop that still contains a call has dispatch for LLVM to improve, and
///   it needs the callee to do it — method_call and closure_call both lose
///   ~10-18% without it.
/// - A loop whose callee AIR already inlined is straight-line arithmetic;
///   inlined_call and free_call gain ~9% from the cheaper module.
/// - No loop at all means the cost is per invocation. A SELF call does not
///   count: the body is already in whatever module holds the function, so
///   fib needs nothing else and gains most of all — 72ms to 17ms.
/// Whether a shared-module promotion could inline anything at all.
///
/// The shared module's only product is inlined callees: it lowers the whole
/// transitive closure so the inliner has bodies to work with, and that is what
/// costs 2287ms per promotion in a large program. If no call site in the root has a
/// callee small enough to inline, the closure is lowered for nothing --
/// measured, 8 of 21 promotions inlined nothing and paid 8158ms between them.
///
/// Direct calls name their target. Indirect ones are asked of the same
/// call-site profile the devirtualiser itself consults, so a monomorphic
/// closure or method site counts exactly when the guard would fire.
pub(crate) fn promotion_wants_full_module(
    bc: &DecodedBytecode,
    f: &HLFunction,
    hot_reload: bool,
) -> bool {
    // Undecidable means take the safe side: the shared module is what the
    // promote path did before this choice existed.
    let Some(opt) = promotion_air(bc, f, hot_reload) else {
        return true;
    };
    let ir = &opt.ir;
    let self_findex = f.findex as usize;
    let calls_out = |b: &air::v2::ir::Block, allow_self: bool| {
        b.instrs.iter().any(|i| match i {
            air::v2::ir::Instr::Call { fun, .. } => !allow_self || *fun != self_findex,
            air::v2::ir::Instr::CallMethod { .. } | air::v2::ir::Instr::CallClosure { .. } => true,
            _ => false,
        })
    };
    let cfg = air::v2::CfgInfo::build(ir);
    let forest = air::v2::LoopForest::analyze(ir, &cfg);
    let loops = forest.innermost_first();
    if loops.is_empty() {
        return ir.blocks.iter().any(|b| calls_out(b, true));
    }
    loops.into_iter().any(|l| {
        forest
            .get(l)
            .blocks
            .iter()
            .any(|b| calls_out(&ir.blocks[b.idx()], false))
    })
}

/// Functions a promoted loop calls, by findex.
static HOT_CALLEES: std::sync::Mutex<Option<std::collections::HashSet<usize>>> =
    std::sync::Mutex::new(None);

/// Records that a loop which reached the top tier calls `findex` once per iteration or more. Its
/// call count says more than its ceiling does, so a promotion of it is not declined for the
/// ceiling.
pub fn note_hot_callee(findex: usize) {
    if let Ok(mut set) = HOT_CALLEES.lock() {
        set.get_or_insert_with(Default::default).insert(findex);
    }
}

pub(crate) fn is_hot_callee(findex: usize) -> bool {
    HOT_CALLEES
        .lock()
        .ok()
        .and_then(|set| set.as_ref().map(|s| s.contains(&findex)))
        .unwrap_or(false)
}

/// Functions lowered beside the loop that calls them, in the private module of a promotion.
static LOWERED_CALLEES: std::sync::Mutex<Option<std::collections::HashSet<usize>>> =
    std::sync::Mutex::new(None);

/// Records that a promotion carries its own optimized copy of `findex`, so the loop that calls it
/// no longer runs the version on the tier below.
pub(crate) fn note_lowered_callee(findex: usize) {
    if let Ok(mut set) = LOWERED_CALLEES.lock() {
        set.get_or_insert_with(Default::default).insert(findex);
    }
}

/// Whether some promotion lowered a copy of `findex` beside its loop.
pub fn is_lowered_callee(findex: usize) -> bool {
    LOWERED_CALLEES
        .lock()
        .ok()
        .and_then(|set| set.as_ref().map(|s| s.contains(&findex)))
        .unwrap_or(false)
}

/// What the optimising tier could win on a function, before spending a
/// compile to find out.
///
/// The tier decision has been driven by how often a function is CALLED, which
/// says a function is hot but nothing about whether LLVM can do better than
/// the tier below. Those are different questions, and measured on Linux the
/// answer flips: LLVM beats Cranelift 2.0x on closure_call and 1.5x on
/// method_call, and loses 8x on deltablue -- not because its code is worse
/// there, but because the compile never amortizes. A gate needs both terms.
///
/// This is the first: an upper bound on what LLVM could win, from the AIR
/// alone. It cannot see how long the program will run; the caller supplies
/// that from invocation counts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LlvmCeiling {
    /// Nothing here for LLVM that the tier below cannot do. A body with no
    /// loop and nothing but a call is the clearest case: `GetGlobal; Call;
    /// Ret` is three instructions whose generated code is the call. A game
    /// spent 60 seconds promoting exactly that shape.
    None,
    /// Straight-line work worth optimizing, or a loop whose body is calls --
    /// LLVM cannot see through a vtable any better than Cranelift can.
    Low,
    /// A loop LLVM has room to transform: licm, gvn, unrolling, and for a
    /// vectorizable one the thing Cranelift has no answer to at all.
    High,
}

/// `ASH_PROMOTE_GATE=0` disables the gate; unset or anything else keeps it.
/// Whether a promotion with this ceiling may go through the SHARED module.
///
/// The shared path re-optimizes and re-emits every body promoted so far, so
/// its cost is the module's, not the function's: in the game a 280-byte,
/// loop-free constructor (findex 3902, ceiling Low) paid 52 seconds because
/// the module had grown to 2,873 bodies -- and held the single promoter
/// thread for half the session, so four functions reached the top tier in
/// 103 seconds. The own-module path costs milliseconds; when it is refused,
/// only a High ceiling is worth what the shared one charges.
///
/// `ASH_SHARED_PROMOTE`: `high` (default) admits High only; `all` restores
/// the old behaviour, for the A/B.
pub fn shared_promote_allows(ceiling: LlvmCeiling) -> bool {
    static MIN_HIGH: OnceLock<bool> = OnceLock::new();
    let high_only =
        *MIN_HIGH.get_or_init(|| match std::env::var("ASH_SHARED_PROMOTE").as_deref() {
            Ok("all") | Ok("low") => false,
            Ok("high") | Err(_) | Ok("") => true,
            Ok(other) => {
                eprintln!(
                    "[tier] ignoring ASH_SHARED_PROMOTE='{other}' (expected high|all); using high"
                );
                true
            }
        });
    !high_only || ceiling == LlvmCeiling::High
}

pub fn promotion_gate_enabled() -> bool {
    static ON: OnceLock<bool> = OnceLock::new();
    *ON.get_or_init(|| {
        std::env::var("ASH_PROMOTE_GATE")
            .map(|v| v != "0")
            .unwrap_or(true)
    })
}

static CEILINGS: std::sync::Mutex<Option<std::collections::HashMap<usize, LlvmCeiling>>> =
    std::sync::Mutex::new(None);

/// Drop every memoized ceiling: they are keyed by findex, which names a
/// different body once the bytecode changes.
pub fn invalidate_ceilings() {
    if let Ok(mut g) = CEILINGS.lock() {
        *g = None;
    }
}

/// The ceiling for one function, memoized: the AIR pipeline is not something
/// to re-run per proposal, and a broker can propose the same findex tens of
/// thousands of times.
pub fn llvm_ceiling(bc: &DecodedBytecode, f: &HLFunction) -> LlvmCeiling {
    let findex = f.findex as usize;
    if let Ok(g) = CEILINGS.lock() {
        if let Some(hit) = g.as_ref().and_then(|m| m.get(&findex).copied()) {
            return hit;
        }
    }
    let ceiling = compute_ceiling(bc, f);
    if let Ok(mut g) = CEILINGS.lock() {
        g.get_or_insert_with(Default::default)
            .insert(findex, ceiling);
    }
    ceiling
}

fn compute_ceiling(bc: &DecodedBytecode, f: &HLFunction) -> LlvmCeiling {
    use air::v2::ir::Instr;
    // Undecidable means promote: refusing on a body we could not analyze
    // would retire a function for a reason we cannot name, which is the
    // failure mode the decline tally exists to make visible.
    let Ok(opt) = air_pipeline::optimized(&AshModule::new(bc), f) else {
        return LlvmCeiling::High;
    };
    let ir = &opt.ir;
    // With the int pool, so strides are the real magnitudes. Without it the
    // analysis falls back to reading a constant's POOL INDEX as its value,
    // which reports a step of 1 stored at index 2 as a stride of 2 and
    // refuses the loop as non-contiguous -- the ceiling would then be Low for
    // loops that are in fact the best candidates the tier has.
    let plans =
        air::v2::vectorize::analyze_with(ir, &air::v2::vectorize::VecOptions::default(), &|i| {
            bc.ints.get(i).copied()
        });
    if plans.iter().any(|p| p.vectorizable()) {
        return LlvmCeiling::High;
    }
    let is_call = |i: &Instr| {
        matches!(
            i,
            Instr::Call { .. } | Instr::CallMethod { .. } | Instr::CallClosure { .. }
        )
    };
    let instrs: usize = ir.blocks.iter().map(|b| b.instrs.len()).sum();
    let calls: usize = ir
        .blocks
        .iter()
        .map(|b| b.instrs.iter().filter(|i| is_call(i)).count())
        .sum();
    if plans.is_empty() {
        // No loop. Whatever LLVM does here it does once per call, so the
        // win is bounded by the body -- and a body that is mostly a call is
        // bounded by the callee, which this promotion does not compile.
        let non_call = instrs.saturating_sub(calls);
        if non_call <= 8 {
            return LlvmCeiling::None;
        }
        return LlvmCeiling::Low;
    }
    // A loop, but not a vectorizable one. Worth the optimiser when it has
    // real work between the calls, not when every iteration is dispatch.
    if calls * 3 >= instrs {
        LlvmCeiling::Low
    } else {
        LlvmCeiling::High
    }
}
