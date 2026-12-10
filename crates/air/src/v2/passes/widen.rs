//! Loop widening: the transform behind [`vectorize`](crate::v2::vectorize).
//!
//! The analysis proves a loop's iterations may run several at a time and names
//! the obstacle for every loop it declines. This turns an accepted plan into
//! the vector instructions both backends lower.
//!
//! # The subset, and why
//!
//! Only loops whose trip count is a compile-time constant multiple of the
//! vector width. A loop over a runtime length is refused, and that is
//! deliberate: covering it needs a scalar epilogue for the remainder, and an
//! epilogue is where a wrong widening stops being a missed optimization and
//! becomes a wrong answer. The analysis makes the same argument about itself
//! -- "every unsound vectorizer in the wild is one that transformed on an
//! assumption this file is supposed to prove."
//!
//! Also refused for now, each because it needs machinery this does not have:
//!
//! * **Reductions.** A vector accumulator plus a post-loop [`Instr::VecReduce`]
//!   means editing the exit block and its phis.
//! * **Guarded exits.** [`LoopPlan::guard_exits`] marks bounds and null checks
//!   whose throw must be hoisted to one pre-loop check covering the whole
//!   vector range. The analysis is explicit that a plan with these "is not a
//!   plan the transform may take without doing that".
//! * **Non-unit strides.** Widenable with a gather, which the IR has no
//!   instruction for.
//!
//! Every refusal is reported by [`explain`], because a transform that silently
//! does nothing is indistinguishable from one that is not running.

use super::{Pass, PassOptions, PassStats};
use crate::v2::analysis::{CfgInfo, LoopForest};
use crate::v2::ir::*;
use crate::v2::vectorize::{self, LoopPlan, Reduction, VecOptions};
use crate::v2::{FxHashMap, FxHashSet};
use anyhow::Result;

/// Lanes per vector for an element `bytes` wide: as many as fill one
/// machine vector. One count per loop, because lane `i` of every vector in
/// it has to be the same iteration.
pub fn lanes_for(bytes: u32) -> Option<u32> {
    (bytes != 0 && MACHINE_VECTOR_BYTES.is_multiple_of(bytes))
        .then(|| MACHINE_VECTOR_BYTES / bytes)
        .filter(|n| *n >= 2)
}

/// Why a *widenable* loop was still not widened. Distinct from
/// [`vectorize::Refusal`], which says why a loop was not widenable.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Decline {
    TripCountNotConstant,
    TripCountNotMultiple(i64),
    /// Kept for the surveys that name it; the transform handles integer
    /// reductions now and refuses the rest by their own reason.
    HasReduction,
    /// A float accumulation, which vectorizes only by reassociating it.
    FloatReduction(ValueId),
    /// A combining operation with no identity to seed the lanes from.
    UnreducibleOp(BinOp),
    /// An operation on the lanes that not every consumer executes on a
    /// vector: the walker runs a fixed set lane by lane, and Cranelift has
    /// no vector integer division and takes a scalar shift amount only.
    NoLaneForm(BinOp),
    /// A guard whose condition this cannot prove for the whole vector range.
    /// Hoisting needs the test to be the induction variable against something
    /// loop-invariant; anything else would be assumed rather than proven.
    UnprovableGuard(BlockId),
    /// No single entry edge to put the hoisted check on.
    NoPreheader,
    /// A remainder loop is needed and the induction does not step by one.
    EpilogueNeedsUnitStep(i64),
    /// The loop has a guard to hoist but no compile-time last index to prove
    /// it at.
    GuardNeedsConstantTrip,
    /// The loop's limit is recomputed inside the loop, so the preheader
    /// cannot compute the vector trip count from it.
    LimitNotInvariant,
    /// A byte-indexed access whose element width the embedder cannot name, so
    /// there is no way to tell a contiguous walk from a strided one.
    UnknownElementSize(TypeRef),
    /// A scalar operand that changes every iteration and would have to be
    /// broadcast across the lanes, which computes a different thing.
    VaryingBroadcast(ValueId),
    /// A byte or short access into a register wider than the memory it
    /// reads or writes. A vector of the register's width would cover more
    /// memory than the lanes it holds; the load that extends each lane as
    /// it goes is an instruction the IR does not have.
    AccessNarrowerThanValue(ValueId),
    /// Two widened values of different widths. The lane count is one per
    /// loop, and a count that fills a machine vector with the wider element
    /// underfills it with the narrower; a backend lowers only the widths its
    /// ISA names.
    MixedLaneWidth(TypeRef, TypeRef),
    /// The induction closes its cycle with a form `retime_induction` cannot
    /// rescale. The analysis accepts `Incr`/`Decr` as a stride of one, but the
    /// transform only rewrites the constant of a `BinOp::Add`, so anything
    /// else leaves the step at one and the widened loop runs lanes times too
    /// many -- silently, and for a reduction that is a wrong answer rather
    /// than a wrong address.
    UnscalableInductionStep(ValueId),
    /// An element that does not divide the widest vector the weakest tier
    /// lowers. Cranelift's backends -- every ISA, not just aarch64 -- accept
    /// a vector only when `ty.bits() <= 128` (`isa/*/inst/mod.rs`, the
    /// Wasm-SIMD set), and one asked for more does not degrade, it refuses
    /// the whole function, which the ladder then re-proposed without end.
    /// LLVM would have split it; the rule is what every tier can take, and
    /// on Apple silicon (NEON, no SVE) it is the hardware ceiling too.
    LaneTooWide(TypeRef),
    NonUnitStride(i64),
    TooSmall(usize),
    /// The loop body writes a value the widening would have to keep scalar
    /// and vector at once.
    MixedUse(ValueId),
}

// What the TRANSFORM did, loop by loop, for the surveys.
//
// The analysis verdict and the transform's are different questions -- a loop
// can be vectorizable and still declined by `check` -- and re-running the
// analysis afterwards cannot recover the second, because a widened loop no
// longer looks like one the analysis would accept. So the pass records it.
thread_local! {
    static OUTCOMES: std::cell::RefCell<Vec<(BlockId, Result<(), Decline>)>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

fn record(header: BlockId, r: Result<(), Decline>) {
    OUTCOMES.with(|o| o.borrow_mut().push((header, r)));
}

/// Every outcome recorded on this thread since the last call, and clear.
pub fn take_outcomes() -> Vec<(BlockId, Result<(), Decline>)> {
    OUTCOMES.with(|o| std::mem::take(&mut *o.borrow_mut()))
}

/// Widen every loop that qualifies.
pub struct Widen<'m> {
    pub info: &'m dyn crate::v2::module::ModuleInfo,
}

impl Pass for Widen<'_> {
    fn name(&self) -> &'static str {
        "widen"
    }

    fn run(&self, f: &mut Function, pass_opts: &PassOptions) -> Result<PassStats> {
        let mut stats = PassStats::default();
        if !pass_opts.widen {
            return Ok(stats);
        }
        let opts = VecOptions::default();
        // A function with no back edge has no loop to widen, and finding that
        // out through `analyze_with` costs a CFG and a loop forest -- every
        // round, on every function. This pass measured 7.4% of the pipeline on
        // test_stdlib while widening exactly one loop; most of that was asking
        // the question of functions that could not answer yes.
        if !f
            .blocks
            .iter()
            .enumerate()
            .any(|(i, b)| b.term.successors().iter().any(|s| s.idx() <= i))
        {
            return Ok(stats);
        }
        let plans: Vec<_> = vectorize::analyze_with(f, &opts, &|i| self.info.int_value(i))
            .into_iter()
            .filter(|p| p.vectorizable())
            .filter(|p| !f.scalar_remainders.contains(&p.header))
            .collect();
        for plan in plans {
            // Everything `check` can answer, answered before paying for a
            // rollback copy. Nearly every plan is refused -- a call in the
            // body, an unprovable guard, an accumulator over a term that
            // varies -- and cloning a whole function to discover that made
            // this pass a cost centre on programs it vectorizes nothing in.
            if let Err(d) = check(f, &plan, &opts, self.info) {
                record(plan.header, Err(d));
                continue;
            }
            // Past `check`, `widen_loop` edits as it goes and can still refuse
            // partway -- a guard is proven and removed, then a later one turns
            // out unprovable, or a widened value reaches a use the emit stage
            // does not rewrite. Half a widening is not a slower program, it is
            // a wrong one, so a refusal puts the function back exactly as it
            // was, and that needs the copy.
            let backup = f.clone();
            match widen_loop(f, &plan, &opts, self.info) {
                Ok(()) => {
                    stats.replaced += 1;
                    record(plan.header, Ok(()));
                }
                Err(d) => {
                    *f = backup;
                    record(plan.header, Err(d));
                }
            }
        }
        // Replacing a scalar load with a vector one deletes its definition,
        // and a value with no definition is not a function any more --
        // `verify` says so, and the pipeline runs it. This never showed while
        // the only loop the corpus widened was store-only.
        if stats.replaced > 0
            && let Err(e) = super::compact_values(f)
        {
            if std::env::var_os("WIDEN_DUMP_BAD").is_some() {
                eprintln!("WIDEN BAD: {e}\n{}", f.dump());
            }
            return Err(e);
        }
        Ok(stats)
    }
}

/// What would happen to each widenable loop, without changing anything.
pub fn explain(
    f: &Function,
    info: &dyn crate::v2::module::ModuleInfo,
) -> Vec<(BlockId, Result<Option<i64>, Decline>)> {
    let opts = VecOptions::default();
    vectorize::analyze_with(f, &opts, &|i| info.int_value(i))
        .into_iter()
        .filter(|p| p.vectorizable())
        .map(|p| (p.header, check(f, &p, &opts, info).map(|c| c.trips)))
        .collect()
}

/// What `check` establishes for a loop it accepts.
struct Checked {
    /// The trip count when every term is a compile-time constant.
    trips: Option<i64>,
    /// The lane count the loop's elements fixed.
    lanes: Lanes,
}

/// The constant an `Int` defines, resolved through the pool.
fn const_of(f: &Function, v: ValueId, info: &dyn crate::v2::module::ModuleInfo) -> Option<i64> {
    for blk in &f.blocks {
        for ins in &blk.instrs {
            if ins.dst() == Some(v) {
                return match ins {
                    Instr::Int { idx, .. } => {
                        f.int_at(*idx, |i| info.int_value(i)).map(|x| x as i64)
                    }
                    _ => None,
                };
            }
        }
    }
    None
}

/// The induction phi's value on the entry edge.
fn induction_start(
    f: &Function,
    plan: &LoopPlan,
    info: &dyn crate::v2::module::ModuleInfo,
) -> Option<i64> {
    let (iv, _) = plan.induction?;
    let phi = f.blocks[plan.header.idx()]
        .phis
        .iter()
        .find(|p| p.dst == iv)?;
    phi.incoming
        .iter()
        .find(|(pred, _)| *pred != plan.header)
        .and_then(|(_, val)| const_of(f, *val, info))
}

/// Trip count, when every term is a compile-time constant.
fn const_trip_count(
    f: &Function,
    plan: &LoopPlan,
    info: &dyn crate::v2::module::ModuleInfo,
) -> Option<i64> {
    let bound = plan.bound?;
    let (_, step) = plan.induction?;
    if step == 0 {
        return None;
    }
    let limit = const_of(f, bound.limit, info)?;
    let start = induction_start(f, plan, info)?;
    let span = limit - start;
    if span <= 0 || span % step != 0 {
        return None;
    }
    Some(span / step)
}

fn check(
    f: &Function,
    plan: &LoopPlan,
    opts: &VecOptions,
    info: &dyn crate::v2::module::ModuleInfo,
) -> Result<Checked, Decline> {
    for r in &plan.reductions {
        // A float accumulation vectorizes only by reassociating it, which
        // changes the answer. The analysis already refuses those unless the
        // caller opted in; the transform will not mint the identity for one
        // either, because there is no float constant pool to mint it from.
        if r.is_float {
            return Err(Decline::FloatReduction(r.phi));
        }
        if identity_of(r.op).is_none() {
            return Err(Decline::UnreducibleOp(r.op));
        }
    }
    // Guards are hoistable, not fatal -- see `hoist_guards`. What is fatal is
    // a guard this cannot prove.
    for &g in &plan.guard_exits {
        recognize_guard(f, plan, g).ok_or(Decline::UnprovableGuard(g))?;
    }
    if plan.body_size < opts.min_body {
        return Err(Decline::TooSmall(plan.body_size));
    }
    // Contiguity, not the number 1. An `Array` access indexes in elements so
    // a step of 1 is back-to-back; every other kind indexes in BYTES, where
    // back-to-back is the element's own width -- HL scales those itself, so
    // `a[i]` on an Int array arrives here as `i << 2` and steps by 4.
    let mut lanes = Lanes::default();
    for a in &plan.accesses {
        let size = info.type_size(a.elem);
        lanes.fit(a.elem, size)?;
        // The lane is the register: a byte access has to hold its byte in a
        // byte-wide register for the vector load to be the same bytes.
        let memory = match a.kind {
            MemAccess::I8 => Some(1),
            MemAccess::I16 => Some(2),
            MemAccess::Mem | MemAccess::Array => size,
        };
        if memory != size {
            return Err(Decline::AccessNarrowerThanValue(a.at));
        }
        match a.contiguous_stride(size) {
            Some(want) if want == a.stride => {}
            Some(_) => return Err(Decline::NonUnitStride(a.stride)),
            None => return Err(Decline::UnknownElementSize(a.elem)),
        }
    }
    for r in &plan.reductions {
        let ty = f.value_ty(r.phi);
        lanes.fit(ty, info.type_size(ty))?;
    }
    let vf = lanes.count().ok_or(Decline::TooSmall(plan.body_size))?;
    // A constant trip count that divides the width needs no remainder
    // handling at all. Anything else gets a scalar epilogue, which is where
    // the leftover iterations run -- so a runtime length is no longer a
    // refusal, but it does require the step to be 1: the epilogue's entry
    // index is `start + (n & ~(vf-1))`, and that arithmetic is only this
    // simple for a unit step.
    // `retime_induction` multiplies the step by the lane count by giving the `BinOp::Add`
    // that closes the induction cycle a fresh constant operand. It has no
    // case for `UnOp::Incr`/`Decr`, which the analysis does accept, so refuse
    // here rather than widen a loop whose step will not move.
    if let Some((iv, step)) = plan.induction
        && induction_step_site(f, plan, iv, step, info).is_none()
    {
        return Err(Decline::UnscalableInductionStep(iv));
    }
    let trips = match const_trip_count(f, plan, info) {
        Some(t) => {
            if t % vf as i64 != 0 {
                plan.bound.ok_or(Decline::TripCountNotConstant)?;
            }
            Some(t)
        }
        None => {
            let (_, step) = plan.induction.ok_or(Decline::TripCountNotConstant)?;
            if step != 1 {
                return Err(Decline::EpilogueNeedsUnitStep(step));
            }
            plan.bound.ok_or(Decline::TripCountNotConstant)?;
            None
        }
    };
    Ok(Checked { trips, lanes })
}

/// A guard this transform can prove for a whole vector range.
///
/// The test must be the induction variable against a loop-invariant value,
/// which is what an HL array bounds check is. Anything else -- a test on a
/// value that varies per iteration for another reason, a comparison of two
/// varying values -- would have to be ASSUMED monotone in the induction
/// variable, and assuming is how an unsound vectorizer happens.
struct Guard {
    block: BlockId,
    cond: CondKind,
    /// The side of the comparison that is the induction variable.
    iv_first: bool,
    limit: ValueId,
    /// Where the guard goes when it does NOT throw.
    ok: BlockId,
    /// Where it throws.
    throws: BlockId,
}

fn recognize_guard(f: &Function, plan: &LoopPlan, b: BlockId) -> Option<Guard> {
    let (iv, _) = plan.induction?;
    let Terminator::CondJump {
        cond,
        a,
        b: rb,
        if_true,
        if_false,
    } = &f.blocks[b.idx()].term
    else {
        return None;
    };
    let rb = (*rb)?;
    let body = loop_blocks(f, plan.header);
    // Exactly one side leaves the loop, and that side is the throw.
    let (ok, throws) = match (body.contains(if_true), body.contains(if_false)) {
        (true, false) => (*if_true, *if_false),
        (false, true) => (*if_false, *if_true),
        _ => return None,
    };
    let (iv_first, limit) = if *a == iv {
        (true, rb)
    } else if rb == iv {
        (false, *a)
    } else {
        return None;
    };
    // The limit must not move inside the loop.
    let moves = body.iter().any(|blk| {
        f.blocks[blk.idx()]
            .instrs
            .iter()
            .any(|i| i.dst() == Some(limit))
            || f.blocks[blk.idx()].phis.iter().any(|p| p.dst == limit)
    });
    if moves {
        return None;
    }
    Some(Guard {
        block: b,
        cond: *cond,
        iv_first,
        limit,
        ok,
        throws,
    })
}

/// Prove every guard once, before the loop, then take it out of the body.
///
/// A vector lane executes whether or not the scalar loop would have reached
/// it, so a guard left in the body proves nothing about lanes 1..N -- it is
/// tested against the induction variable, which now steps by a whole vector.
/// The check therefore moves to the preheader and is evaluated at the LAST
/// index the loop will reach: if it holds there it holds for every index the
/// loop touches, because the induction is monotone and the limit is
/// invariant.
fn hoist_guards(
    f: &mut Function,
    plan: &LoopPlan,
    guards: &[Guard],
    last_index: ValueId,
) -> Result<(), Decline> {
    for g in guards {
        // The preheader gets `if !guard(last) { throw }`, spliced in as the
        // entry edge's terminator.
        let cfg = CfgInfo::shared(f);
        let forest = LoopForest::analyze(f, &cfg);
        let lid = forest
            .innermost_first()
            .into_iter()
            .find(|l| forest.get(*l).header == plan.header)
            .ok_or(Decline::NoPreheader)?;
        let preds = forest.entry_preds(&cfg, lid);
        let [pre] = preds[..] else {
            return Err(Decline::NoPreheader);
        };
        let Terminator::Jump { target } = f.blocks[pre.idx()].term else {
            return Err(Decline::NoPreheader);
        };
        // A fresh block carrying the hoisted test, between preheader and loop.
        let check = BlockId(f.blocks.len() as u32);
        let (a, b) = if g.iv_first {
            (last_index, Some(g.limit))
        } else {
            (g.limit, Some(last_index))
        };
        // Same handler as the preheader: the hoisted check sits on that edge
        // and must be covered by whatever trap region already covers it.
        let handler = f.blocks[pre.idx()].handler;
        f.blocks.push(Block {
            phis: Vec::new(),
            instrs: Vec::new(),
            handler,
            term: Terminator::CondJump {
                cond: g.cond,
                a,
                b,
                // Same polarity as the guard: the in-loop side continues.
                if_true: target,
                if_false: g.throws,
            },
        });
        f.blocks[pre.idx()].term = Terminator::Jump { target: check };
        // The header is now entered from the check block, not the preheader,
        // so its phis have to name the new predecessor.
        for phi in &mut f.blocks[target.idx()].phis {
            for (p, _) in phi.incoming.iter_mut() {
                if *p == pre {
                    *p = check;
                }
            }
        }
        // The guard is proven; the body branch becomes a straight edge.
        f.blocks[g.block.idx()].term = Terminator::Jump { target: g.ok };
        // The throw block lost a predecessor.
        for phi in &mut f.blocks[g.throws.idx()].phis {
            phi.incoming.retain(|(p, _)| *p != g.block);
        }
    }
    Ok(())
}

/// The value that leaves `op` unchanged, which is what the lanes a reduction
/// does not reach must hold.
///
/// A vector accumulator starts at the identity in every lane and the loop's
/// own starting value is folded back in after the collapse, so the identity
/// is the whole of what this transform needs to know about the operation.
/// `Sub` has one on the right and not the left, and a lane-wise collapse
/// cannot tell the difference, so it is not listed.
fn identity_of(op: BinOp) -> Option<i32> {
    match op {
        BinOp::Add | BinOp::Or | BinOp::Xor => Some(0),
        BinOp::Mul => Some(1),
        BinOp::And => Some(-1),
        _ => None,
    }
}

/// The widest vector every tier lowers, in bytes.
///
/// Cranelift's, not the machine's: its register-class table takes a vector
/// only up to 128 bits on every ISA it has, the set Wasm SIMD needs. NEON
/// matches that here and Apple silicon has no SVE, but the constraint that
/// binds the IR is the tier that must lower everything.
const MACHINE_VECTOR_BYTES: u32 = 16;

/// Whether every consumer executes `op` on a vector of `float` or integer
/// lanes. The set is the SSA walker's `scalar_binop` and what Cranelift
/// lowers as one instruction; LLVM takes anything, and the serializer runs
/// the scalar opcode per lane.
fn has_lane_form(op: BinOp, float: bool) -> bool {
    match op {
        BinOp::Add | BinOp::Sub | BinOp::Mul => true,
        BinOp::SDiv | BinOp::UDiv => float,
        BinOp::And | BinOp::Or | BinOp::Xor => !float,
        BinOp::SMod | BinOp::UMod | BinOp::Shl | BinOp::SShr | BinOp::UShr => false,
    }
}

/// The one lane count a loop's widened values agree on.
///
/// Exactly one machine vector per value, not merely no more than one. A
/// backend lowers the widths its ISA names and nothing else: on aarch64 that
/// is the 128-bit set, so `i8x4` (4 bytes) and `i16x4` (8) are as
/// unlowerable as `i64x4` (32) is oversized. Cranelift answers a 32-bit
/// vector with "no rule matched for term vector_size" from inside ISLE, and
/// the LLVM own-module path reports the splat's destination as not a vector.
#[derive(Default)]
pub struct Lanes {
    /// The element that fixed the count, and the count.
    fixed: Option<(TypeRef, u32)>,
}

impl Lanes {
    /// Take `ty`, `size` bytes wide, as one more element the loop widens.
    pub fn fit(&mut self, ty: TypeRef, size: Option<u32>) -> Result<(), Decline> {
        let bytes = size.ok_or(Decline::UnknownElementSize(ty))?;
        let n = lanes_for(bytes).ok_or(Decline::LaneTooWide(ty))?;
        match self.fixed {
            None => self.fixed = Some((ty, n)),
            Some((first, m)) if m != n => return Err(Decline::MixedLaneWidth(first, ty)),
            Some(_) => {}
        }
        Ok(())
    }

    /// The count, once an element has fixed it.
    pub fn count(&self) -> Option<u32> {
        self.fixed.map(|(_, n)| n)
    }
}

fn loop_blocks(f: &Function, header: BlockId) -> FxHashSet<BlockId> {
    let cfg = CfgInfo::shared(f);
    let forest = LoopForest::analyze(f, &cfg);
    forest
        .innermost_first()
        .into_iter()
        .map(|l| forest.get(l))
        .find(|nl| nl.header == header)
        .map(|nl| nl.blocks.iter().copied().collect())
        .unwrap_or_default()
}

fn widen_loop(
    f: &mut Function,
    plan: &LoopPlan,
    opts: &VecOptions,
    info: &dyn crate::v2::module::ModuleInfo,
) -> Result<(), Decline> {
    let Checked { trips, mut lanes } = check(f, plan, opts, info)?;
    let vf = lanes.count().ok_or(Decline::TooSmall(plan.body_size))? as u16;
    let (iv, step) = plan.induction.ok_or(Decline::TripCountNotConstant)?;

    // A trip count that is not a known multiple of the width leaves a
    // remainder, and the remainder runs scalar. The copy has to be taken
    // BEFORE anything below touches the body -- it is a copy of the scalar
    // loop, guards and all.
    let epilogue = if !trips.is_some_and(|t| t % vf as i64 == 0) {
        Some(prepare_epilogue(f, plan, iv, vf)?)
    } else {
        None
    };

    // Guards first: a lane executes whether or not the scalar loop would have
    // reached it, so every bounds check has to be proven for the whole range
    // BEFORE the body is widened, and taken out of the body so it is not
    // re-tested against an induction variable that now steps by a vector.
    if !plan.guard_exits.is_empty() {
        let guards: Vec<Guard> = plan
            .guard_exits
            .iter()
            .map(|&b| recognize_guard(f, plan, b).ok_or(Decline::UnprovableGuard(b)))
            .collect::<Result<_, _>>()?;
        // The last index the loop reaches: start + (trips - 1) * step. A
        // constant, because `check` already established every term is one.
        let start = induction_start(f, plan, info).ok_or(Decline::TripCountNotConstant)?;
        // The hoisted test is evaluated at a specific index, so a loop whose
        // length is only known at runtime has no index to name here.
        let ct = trips.ok_or(Decline::GuardNeedsConstantTrip)?;
        let last = start + (ct - 1) * step;
        let idx = f.intern_int(last as i32, |i| info.int_value(i));
        let last_val = {
            let ty = f.value_ty(iv);
            let reg = f.new_reg(ty);
            f.new_value(ty, reg)
        };
        // Materialize it in the entry block, after the Params -- the verifier
        // requires those to come first.
        let at = f.blocks[0]
            .instrs
            .iter()
            .position(|i| !matches!(i, Instr::Param { .. }))
            .unwrap_or(f.blocks[0].instrs.len());
        f.blocks[0]
            .instrs
            .insert(at, Instr::Int { dst: last_val, idx });
        hoist_guards(f, plan, &guards, last_val)?;
    }
    let body = loop_blocks(f, plan.header);

    // Which values become vectors: every loaded value, and transitively every
    // elementwise result computed from one.
    let mut widened: FxHashMap<ValueId, ValueId> = FxHashMap::default();
    for a in plan.accesses.iter().filter(|a| !a.is_store) {
        let (ty, reg) = (f.value_ty(a.at), f.value_reg(a.at));
        let w = f.new_vector_value(ty, reg, vf);
        widened.insert(a.at, w);
    }
    // An accumulator is a vector too: one partial sum per lane that collapse
    // into one after the loop. Seeding the phi is enough -- the growth below
    // carries it through the `acc op x` that closes the cycle.
    for r in &plan.reductions {
        let (ty, reg) = (f.value_ty(r.phi), f.value_reg(r.phi));
        let w = f.new_vector_value(ty, reg, vf);
        widened.insert(r.phi, w);
    }
    loop {
        let mut grew = false;
        for b in &body {
            for ins in f.blocks[b.idx()].instrs.clone() {
                let Instr::BinOp { op, dst, a, b: rb } = ins else {
                    continue;
                };
                if widened.contains_key(&dst) {
                    continue;
                }
                if widened.contains_key(&a) || widened.contains_key(&rb) {
                    let ty = f.value_ty(dst);
                    if !has_lane_form(op, info.is_float(ty)) {
                        return Err(Decline::NoLaneForm(op));
                    }
                    let reg = f.value_reg(dst);
                    let w = f.new_vector_value(ty, reg, vf);
                    widened.insert(dst, w);
                    grew = true;
                }
            }
        }
        if !grew {
            break;
        }
    }

    // Every value about to become a vector has to be the loop's lane width,
    // and this is the first point at which that set is complete -- the
    // growth above can pull in a value no access or accumulator named.
    // `check` screened what it could see; this screens what widening
    // actually produces.
    for &v in widened.keys() {
        let ty = f.value_ty(v);
        lanes.fit(ty, info.type_size(ty))?;
    }

    // The induction variable must stay scalar: it addresses the vector.
    if widened.contains_key(&iv) {
        return Err(Decline::MixedUse(iv));
    }

    // Stores the analysis accepted, by the value they write.
    let store_vals: FxHashSet<ValueId> = plan
        .accesses
        .iter()
        .filter(|a| a.is_store)
        .map(|a| a.at)
        .collect();

    // Every use of a widened value has to be one the emit loop below rewrites
    // into a vector form. Anything else keeps naming a value whose definition
    // is about to be replaced -- a phi merging a load with a default (HL's
    // bounds check is exactly that diamond), a store of it to a field, a use
    // after the loop. Those need a lane mask or a lane extract, and until the
    // IR has one the honest answer is to refuse rather than to leave a name
    // with nothing behind it.
    let reduction_phis: FxHashSet<ValueId> = plan.reductions.iter().map(|r| r.phi).collect();
    for (bi, blk) in f.blocks.iter().enumerate() {
        let inside = body.contains(&BlockId(bi as u32));
        // An accumulator read after the loop is what `collapse_reduction`
        // exists to answer; anywhere else it is a partial sum with no meaning.
        let unhandled =
            |v: &ValueId| widened.contains_key(v) && !(!inside && reduction_phis.contains(v));
        for phi in &blk.phis {
            if reduction_phis.contains(&phi.dst) {
                continue;
            }
            if let Some((_, v)) = phi.incoming.iter().find(|(_, v)| unhandled(v)) {
                return Err(Decline::MixedUse(*v));
            }
        }
        for ins in &blk.instrs {
            let rewritten = inside
                && match ins {
                    Instr::MemGet { dst, .. } => widened.contains_key(dst),
                    Instr::MemSet { src, .. } => store_vals.contains(src),
                    Instr::BinOp { dst, .. } => widened.contains_key(dst),
                    _ => false,
                };
            if rewritten {
                continue;
            }
            if let Some(v) = ins.uses().into_iter().find(unhandled) {
                return Err(Decline::MixedUse(v));
            }
        }
        if let Some(v) = blk.term.uses().into_iter().find(unhandled) {
            return Err(Decline::MixedUse(v));
        }
        if !inside {
            continue;
        }
        // Anything the emit stage will BROADCAST has to hold the same value
        // on every iteration. A scalar that varies -- `i * 3 + 1`, now that
        // affine values are recognized -- would contribute the lane-0 term
        // four times instead of the four terms the loop computes.
        for ins in &blk.instrs {
            let operands: Vec<ValueId> = match ins {
                Instr::MemSet { src, .. } if store_vals.contains(src) => vec![*src],
                Instr::BinOp { dst, a, b, .. } if widened.contains_key(dst) => vec![*a, *b],
                _ => continue,
            };
            for v in operands {
                if !widened.contains_key(&v) && !is_loop_invariant(f, &body, v) {
                    return Err(Decline::VaryingBroadcast(v));
                }
            }
        }
    }

    // The step each access actually walks, which `check` has already proven
    // is the contiguous one for its kind and element width. Taking it from
    // the analysis rather than a table keyed on the kind is what lets a
    // byte-indexed access carry its element's width instead of a guess.
    let access_stride: FxHashMap<ValueId, u32> = plan
        .accesses
        .iter()
        .map(|a| (a.at, a.stride.unsigned_abs() as u32))
        .collect();
    for b in body.iter().copied().collect::<Vec<_>>() {
        let mut out: Vec<Instr> = Vec::new();
        for ins in f.blocks[b.idx()].instrs.clone() {
            match &ins {
                Instr::MemGet {
                    kind,
                    dst,
                    base,
                    index,
                } if widened.contains_key(dst) => out.push(Instr::VecLoad {
                    kind: *kind,
                    dst: widened[dst],
                    base: *base,
                    index: *index,
                    stride: access_stride[dst],
                }),
                Instr::MemSet {
                    kind,
                    base,
                    index,
                    src,
                } if store_vals.contains(src) => {
                    // A stored value that is not itself widened is loop
                    // invariant -- the analysis classified it, or the access
                    // would not be here -- so every lane gets the same one.
                    let ws = vector_operand(f, &mut out, &mut widened, *src, vf);
                    out.push(Instr::VecStore {
                        kind: *kind,
                        base: *base,
                        index: *index,
                        src: ws,
                        stride: access_stride[src],
                    });
                }
                Instr::BinOp { op, dst, a, b: rb } if widened.contains_key(dst) => {
                    let wa = vector_operand(f, &mut out, &mut widened, *a, vf);
                    let wb = vector_operand(f, &mut out, &mut widened, *rb, vf);
                    out.push(Instr::VecBinOp {
                        op: *op,
                        dst: widened[dst],
                        a: wa,
                        b: wb,
                    });
                }
                other => out.push(other.clone()),
            }
        }
        f.blocks[b.idx()].instrs = out;
    }

    retime_induction(f, plan, iv, step, vf, info);

    // Each accumulator's header phi becomes the vector one, seeded from a
    // splat of the identity, and the scalar total is rebuilt on the way out.
    //
    // The collapse needs a block of its own on the exit edge: it must run
    // once, after the last vector iteration and before anything that reads
    // the sum -- which with a remainder is the remainder itself, not the
    // block the loop eventually leaves to.
    let mut totals: FxHashMap<ValueId, ValueId> = FxHashMap::default();
    let mut tail = plan.bound.ok_or(Decline::TripCountNotConstant)?.exit;
    if !plan.reductions.is_empty() {
        tail = splice_exit_block(f, plan)?;
        for r in &plan.reductions {
            let total = collapse_reduction(f, plan, r, &widened, tail, epilogue.is_none(), info)?;
            totals.insert(r.phi, total);
        }
    }

    if let Some(epi) = epilogue {
        wire_epilogue(f, plan, iv, &totals, tail, epi, info)?;
    }
    Ok(())
}

/// An empty block on the loop's normal exit edge, for work that must run once
/// after the loop and before whatever follows it.
fn splice_exit_block(f: &mut Function, plan: &LoopPlan) -> Result<BlockId, Decline> {
    let exit = plan.bound.ok_or(Decline::TripCountNotConstant)?.exit;
    let body = loop_blocks(f, plan.header);
    let succ = normal_exit_of(f, exit, &body).ok_or(Decline::NoPreheader)?;
    let mid = BlockId(f.blocks.len() as u32);
    let handler = f.blocks[exit.idx()].handler;
    f.blocks.push(Block {
        phis: Vec::new(),
        instrs: Vec::new(),
        handler,
        term: Terminator::Jump { target: succ },
    });
    if let Terminator::CondJump {
        if_true, if_false, ..
    } = &mut f.blocks[exit.idx()].term
    {
        if *if_true == succ {
            *if_true = mid;
        } else {
            *if_false = mid;
        }
    }
    for phi in &mut f.blocks[succ.idx()].phis {
        for (p, _) in phi.incoming.iter_mut() {
            if *p == exit {
                *p = mid;
            }
        }
    }
    Ok(mid)
}

/// Turn one scalar accumulator into one partial per lane and put them back
/// together after the loop.
///
/// The lanes start at the operation's identity rather than at the loop's own
/// starting value, and that value is folded in once at the end. Splitting it
/// that way avoids having to build a vector with one lane different from the
/// others, which the IR has no instruction for.
fn collapse_reduction(
    f: &mut Function,
    plan: &LoopPlan,
    r: &Reduction,
    widened: &FxHashMap<ValueId, ValueId>,
    mid: BlockId,
    finishes_here: bool,
    info: &dyn crate::v2::module::ModuleInfo,
) -> Result<ValueId, Decline> {
    let vacc = *widened.get(&r.phi).ok_or(Decline::HasReduction)?;
    let vf = f.value_lanes(vacc);
    let vnext = *widened.get(&r.next).ok_or(Decline::HasReduction)?;
    let (ty, reg) = (f.value_ty(r.phi), f.value_reg(r.phi));
    let body = loop_blocks(f, plan.header);

    // What the accumulator came in as, on the edge from outside the loop.
    let phi_pos = f.blocks[plan.header.idx()]
        .phis
        .iter()
        .position(|p| p.dst == r.phi)
        .ok_or(Decline::HasReduction)?;
    let (entry_block, entry_val) = f.blocks[plan.header.idx()].phis[phi_pos]
        .incoming
        .iter()
        .find(|(b, _)| !body.contains(b))
        .copied()
        .ok_or(Decline::HasReduction)?;

    // The identity, splatted in the block the loop is entered from.
    let ident = f.intern_int(
        identity_of(r.op).ok_or(Decline::UnreducibleOp(r.op))?,
        |i| info.int_value(i),
    );
    let ident_v = {
        let reg = f.new_reg(ty);
        f.new_value(ty, reg)
    };
    let vinit = f.new_vector_value(ty, reg, vf);
    f.blocks[entry_block.idx()].instrs.extend([
        Instr::Int {
            dst: ident_v,
            idx: ident,
        },
        Instr::VecSplat {
            dst: vinit,
            src: ident_v,
        },
    ]);

    // The phi itself: same shape, vector values.
    let phi = &mut f.blocks[plan.header.idx()].phis[phi_pos];
    phi.dst = vacc;
    for (b, v) in phi.incoming.iter_mut() {
        *v = if body.contains(b) { vnext } else { vinit };
    }

    // Collapse on the way out, and fold the starting value back in.
    let reduced = {
        let reg = f.new_reg(ty);
        f.new_value(ty, reg)
    };
    let total = {
        let reg = f.new_reg(ty);
        f.new_value(ty, reg)
    };
    f.blocks[mid.idx()].instrs.extend([
        Instr::VecReduce {
            op: r.op,
            dst: reduced,
            src: vacc,
        },
        Instr::BinOp {
            op: r.op,
            dst: total,
            a: entry_val,
            b: reduced,
        },
    ]);

    // Everything past the loop was reading the scalar accumulator. When a
    // remainder follows, THAT is what finishes the sum and the epilogue does
    // this rewrite with its own values -- `total` is only what the remainder
    // starts from.
    if finishes_here {
        let cfg = CfgInfo::shared(f);
        let past_loop =
            |bid: BlockId| bid != mid && !body.contains(&bid) && cfg.dominates(mid, bid);
        for b in 0..f.blocks.len() {
            let bid = BlockId(b as u32);
            // A phi reads its incoming on the edge from the predecessor, so
            // the edge is what has to lie past the loop, not the phi's block.
            for phi in &mut f.blocks[b].phis {
                for (p, v) in phi.incoming.iter_mut() {
                    if *v == r.phi && (past_loop(*p) || *p == mid) {
                        *v = total;
                    }
                }
            }
            if !past_loop(bid) {
                continue;
            }
            for ins in &mut f.blocks[b].instrs {
                ins.map_uses(&mut |v| if v == r.phi { total } else { v });
            }
            let mut t = f.blocks[b].term.clone();
            t.map_uses(&mut |v| if v == r.phi { total } else { v });
            f.blocks[b].term = t;
        }
    }
    Ok(total)
}

/// The successor of the loop's exit test that leaves the loop.
fn normal_exit_of(f: &Function, exit: BlockId, body: &FxHashSet<BlockId>) -> Option<BlockId> {
    match f.blocks[exit.idx()].term {
        Terminator::CondJump {
            if_true, if_false, ..
        } => Some(if body.contains(&if_true) {
            if_false
        } else {
            if_true
        }),
        _ => None,
    }
}

/// What the epilogue needs to know, captured before the body is widened.
struct Epilogue {
    /// Every block as it was BEFORE widening -- the scalar remainder is a
    /// copy of this, not of what the transform leaves behind.
    snap: Vec<Block>,
    body: Vec<BlockId>,
    /// The block the loop is entered from.
    pre: BlockId,
    /// The induction's value on that edge, i.e. where counting starts.
    entry_iv: ValueId,
    /// Lanes per vector, which is the stride the vector loop leaves off at.
    lanes: u16,
}

fn prepare_epilogue(
    f: &Function,
    plan: &LoopPlan,
    iv: ValueId,
    lanes: u16,
) -> Result<Epilogue, Decline> {
    let bound = plan.bound.ok_or(Decline::TripCountNotConstant)?;
    let mut body: Vec<BlockId> = loop_blocks(f, plan.header).into_iter().collect();
    if body.is_empty() {
        return Err(Decline::NoPreheader);
    }
    body.sort_by_key(|b| b.0);

    // The vector trip count is computed in the preheader, so the limit has to
    // be a value that already exists there. A limit defined inside the loop
    // is not one, and using it would put a use before its definition.
    let limit_in_loop = body.iter().any(|b| {
        f.blocks[b.idx()].phis.iter().any(|p| p.dst == bound.limit)
            || f.blocks[b.idx()]
                .instrs
                .iter()
                .any(|i| i.dst() == Some(bound.limit))
    });
    if limit_in_loop {
        return Err(Decline::LimitNotInvariant);
    }

    let cfg = CfgInfo::shared(f);
    let forest = LoopForest::analyze(f, &cfg);
    let lid = forest
        .innermost_first()
        .into_iter()
        .find(|l| forest.get(*l).header == plan.header)
        .ok_or(Decline::NoPreheader)?;
    let preds = forest.entry_preds(&cfg, lid);
    let [pre] = preds[..] else {
        return Err(Decline::NoPreheader);
    };

    let entry_iv = f.blocks[plan.header.idx()]
        .phis
        .iter()
        .find(|p| p.dst == iv)
        .and_then(|p| {
            p.incoming
                .iter()
                .find(|(b, _)| !body.contains(b))
                .map(|(_, v)| *v)
        })
        .ok_or(Decline::TripCountNotConstant)?;

    Ok(Epilogue {
        snap: f.blocks.clone(),
        body,
        pre,
        entry_iv,
        lanes,
    })
}

/// Bound the widened loop at `start + (n & ~(vf-1))` and run the leftover
/// iterations in a scalar copy of the body.
///
/// Without this a vectorizer only ever handles loops whose length divides the
/// width, which on real code is almost none of them -- the whole-program
/// survey found one widenable loop and declined it for exactly this. The
/// epilogue is also where a wrong widening stops being a missed optimization
/// and becomes a wrong answer, so the vector loop is bounded FIRST and the
/// copy simply continues from where it stopped.
fn wire_epilogue(
    f: &mut Function,
    plan: &LoopPlan,
    iv: ValueId,
    totals: &FxHashMap<ValueId, ValueId>,
    tail: BlockId,
    epi: Epilogue,
    info: &dyn crate::v2::module::ModuleInfo,
) -> Result<(), Decline> {
    let bound = plan.bound.ok_or(Decline::TripCountNotConstant)?;
    let Epilogue {
        snap,
        body,
        pre,
        entry_iv,
        lanes: vf,
    } = epi;

    let ity = f.value_ty(iv);
    let mask = f.intern_int(!(vf as i32 - 1), |i| info.int_value(i));

    // n = limit - start ; vn = n & ~(vf-1) ; vend = start + vn
    let mut fresh = || {
        let reg = f.new_reg(ity);
        f.new_value(ity, reg)
    };
    let n = fresh();
    let mask_v = fresh();
    let vn = fresh();
    let vend = fresh();
    f.blocks[pre.idx()].instrs.extend([
        Instr::BinOp {
            op: BinOp::Sub,
            dst: n,
            a: bound.limit,
            b: entry_iv,
        },
        Instr::Int {
            dst: mask_v,
            idx: mask,
        },
        Instr::BinOp {
            op: BinOp::And,
            dst: vn,
            a: n,
            b: mask_v,
        },
        Instr::BinOp {
            op: BinOp::Add,
            dst: vend,
            a: entry_iv,
            b: vn,
        },
    ]);

    // The widened loop now tests against `vend` rather than the real limit,
    // so it stops on a whole-vector boundary and never runs a partial one.
    let Terminator::CondJump { a, b, .. } = &mut f.blocks[bound.exit.idx()].term else {
        return Err(Decline::NoPreheader);
    };
    if bound.iv_first {
        *b = Some(vend);
    } else {
        *a = vend;
    }

    // Where the widened loop leaves is where the remainder begins -- and what
    // leaves is `tail`, which is the exit test itself unless a reduction put
    // its collapse on that edge.
    let normal_exit = match f.blocks[tail.idx()].term {
        Terminator::Jump { target } if tail != bound.exit => target,
        Terminator::CondJump {
            if_true, if_false, ..
        } => {
            if body.contains(&if_true) {
                if_false
            } else {
                if_true
            }
        }
        _ => return Err(Decline::NoPreheader),
    };

    let (bmap, vmap) = clone_blocks(f, &snap, &body);
    let epi_header = bmap[&plan.header];

    match &mut f.blocks[tail.idx()].term {
        Terminator::Jump { target } if tail != bound.exit => *target = epi_header,
        Terminator::CondJump {
            if_true, if_false, ..
        } => {
            if *if_true == normal_exit {
                *if_true = epi_header;
            } else {
                *if_false = epi_header;
            }
        }
        _ => return Err(Decline::NoPreheader),
    }
    // The exit block lost that predecessor; it gains the copy's exit instead,
    // which `clone_blocks` has already recorded.
    for phi in &mut f.blocks[normal_exit.idx()].phis {
        phi.incoming.retain(|(p, _)| *p != tail);
    }

    // It is a remainder, so it is shorter than a vector: widening it could
    // only produce another remainder, which is what four pass rounds did
    // before this was recorded.
    f.scalar_remainders.push(epi_header);

    // The copy is entered from the widened loop's exit, counting from `vend`.
    let iv_copy = vmap[&iv];
    // An accumulator enters the copy at the vector loop's collapsed total,
    // for the same reason the induction enters it at `vend`: the copy
    // continues the work rather than restarting it.
    let acc_entry: FxHashMap<ValueId, ValueId> = totals
        .iter()
        .filter_map(|(phi, total)| vmap.get(phi).map(|copy| (*copy, *total)))
        .collect();
    for phi in &mut f.blocks[epi_header.idx()].phis {
        for (p, v) in phi.incoming.iter_mut() {
            if *p == pre {
                *p = tail;
                if phi.dst == iv_copy {
                    *v = vend;
                } else if let Some(total) = acc_entry.get(&phi.dst) {
                    *v = *total;
                }
            }
        }
    }

    // Whatever the loop computed, the COPY is what finished computing it.
    //
    // Everything past the loop now runs only after the remainder, so a use of
    // a loop value out there -- `return i`, a sum, a running pointer -- has to
    // name the copy's version or it reads the value the vector loop stopped
    // at, which is `vend` rather than the limit. Rewritten only in blocks the
    // copy's exit dominates: a block reachable from the vector loop as well
    // (a guard's throw path) still wants the value it was reached with.
    let copy_exit = bmap[&bound.exit];
    let cfg = CfgInfo::shared(f);
    let scope: Vec<BlockId> = (0..f.blocks.len())
        .map(|i| BlockId(i as u32))
        .filter(|b| cfg.dominates(copy_exit, *b))
        .collect();
    for b in scope.iter().copied() {
        for ins in &mut f.blocks[b.idx()].instrs {
            ins.map_uses(&mut |v| *vmap.get(&v).unwrap_or(&v));
        }
        let mut t = f.blocks[b.idx()].term.clone();
        t.map_uses(&mut |v| *vmap.get(&v).unwrap_or(&v));
        f.blocks[b.idx()].term = t;
    }
    // A phi reads its incoming on the edge from the predecessor, so it is
    // the predecessor that has to lie in the copy's scope, wherever the phi
    // itself sits.
    for b in 0..f.blocks.len() {
        for phi in &mut f.blocks[b].phis {
            for (p, v) in phi.incoming.iter_mut() {
                if scope.contains(p) {
                    *v = *vmap.get(v).unwrap_or(v);
                }
            }
        }
    }
    Ok(())
}

/// The widened form of `v`, broadcasting a scalar where one meets a vector.
fn vector_operand(
    f: &mut Function,
    out: &mut Vec<Instr>,
    widened: &mut FxHashMap<ValueId, ValueId>,
    v: ValueId,
    vf: u16,
) -> ValueId {
    if let Some(w) = widened.get(&v) {
        return *w;
    }
    let (ty, reg) = (f.value_ty(v), f.value_reg(v));
    let w = f.new_vector_value(ty, reg, vf);
    out.push(Instr::VecSplat { dst: w, src: v });
    widened.insert(v, w);
    w
}

/// Whether `v` holds the same thing on every iteration, so that broadcasting
/// it across the lanes is the same computation the scalar loop did.
///
/// This is the precondition for every splat, and getting it wrong is not a
/// missed optimization: `acc += i * 3 + 1` splats the term computed at the
/// lane-0 index, and four copies of one term is not the sum of four terms.
/// TestTieredHotLoop returned 497032704 instead of 1198000000 that way.
///
/// Conservative on purpose. A value defined outside the loop is invariant; a
/// constant materialized inside it is too, and those are common enough that
/// refusing them would cost most real loops. Everything else varies.
fn is_loop_invariant(f: &Function, body: &FxHashSet<BlockId>, v: ValueId) -> bool {
    for (bi, blk) in f.blocks.iter().enumerate() {
        let inside = body.contains(&BlockId(bi as u32));
        if blk.phis.iter().any(|p| p.dst == v) {
            return !inside;
        }
        if let Some(ins) = blk.instrs.iter().find(|i| i.dst() == Some(v)) {
            if !inside {
                return true;
            }
            return matches!(
                ins,
                Instr::Int { .. }
                    | Instr::Float { .. }
                    | Instr::Bool { .. }
                    | Instr::Null { .. }
                    | Instr::String { .. }
            );
        }
    }
    // No definition found: a parameter, which is invariant.
    true
}

/// Where the induction cycle closes: the block and position of the
/// `BinOp::Add` that defines the back-edge value, and the operand that is
/// the step constant.
///
/// The analysis accepts `Incr`/`Decr` as a stride of one, but only an `Add`
/// of the induction variable and an `Int` holding `step` is rescaled here.
/// The constant may sit on either side of the `Add`, and after LICM it is
/// usually defined outside the loop, so it is found by its definition rather
/// than by its block.
fn induction_step_site(
    f: &Function,
    plan: &LoopPlan,
    iv: ValueId,
    step: i64,
    info: &dyn crate::v2::module::ModuleInfo,
) -> Option<(BlockId, usize, ValueId)> {
    let phi = f.blocks[plan.header.idx()]
        .phis
        .iter()
        .find(|p| p.dst == iv)?;
    let body = loop_blocks(f, plan.header);
    let &(_, back) = phi.incoming.iter().find(|(p, _)| body.contains(p))?;
    for &b in &body {
        for (at, ins) in f.blocks[b.idx()].instrs.iter().enumerate() {
            if ins.dst() != Some(back) {
                continue;
            }
            let Instr::BinOp {
                op: BinOp::Add,
                a,
                b: rb,
                ..
            } = ins
            else {
                return None;
            };
            let konst = if *a == iv {
                *rb
            } else if *rb == iv {
                *a
            } else {
                return None;
            };
            if const_of(f, konst, info) != Some(step) {
                return None;
            }
            // Rescaling changes what `back` is; anything else reading it --
            // an access index GVN merged with the step, a value carried out
            // of the loop -- would read the rescaled one.
            if uses_besides_header_phi(f, plan.header, back) {
                return None;
            }
            return Some((b, at, konst));
        }
    }
    None
}

/// Whether `v` is read anywhere but as an incoming of `header`'s phis.
fn uses_besides_header_phi(f: &Function, header: BlockId, v: ValueId) -> bool {
    for (bi, blk) in f.blocks.iter().enumerate() {
        if bi != header.idx()
            && blk
                .phis
                .iter()
                .any(|p| p.incoming.iter().any(|(_, x)| *x == v))
        {
            return true;
        }
        if blk.instrs.iter().any(|i| i.uses().contains(&v)) || blk.term.uses().contains(&v) {
            return true;
        }
    }
    false
}

/// Advance the induction by a whole vector per iteration.
///
/// Every address in the body was affine in it, so this is what makes the
/// widened loop cover the same range in a quarter of the trips.
///
/// The `Add` gets a constant of its own, defined just before it: the one it
/// used may be shared -- by the remainder loop, which must keep stepping by
/// `step`, or by anything else in the function holding the same literal.
///
/// Every scalar this pass mints gets a register of its own. `serialize`
/// assigns a value back to its register, so two live values on one register
/// would overwrite each other in the opcode form.
fn retime_induction(
    f: &mut Function,
    plan: &LoopPlan,
    iv: ValueId,
    step: i64,
    vf: u16,
    info: &dyn crate::v2::module::ModuleInfo,
) {
    let Some((blk, at, old)) = induction_step_site(f, plan, iv, step, info) else {
        return;
    };
    let want = (step * vf as i64) as i32;
    let idx = f.intern_int(want, |i| info.int_value(i));
    let fresh = {
        let ty = f.value_ty(old);
        let reg = f.new_reg(ty);
        f.new_value(ty, reg)
    };
    if let Instr::BinOp { a, b, .. } = &mut f.blocks[blk.idx()].instrs[at] {
        if *a == old {
            *a = fresh;
        } else {
            *b = fresh;
        }
    }
    f.blocks[blk.idx()]
        .instrs
        .insert(at, Instr::Int { dst: fresh, idx });
}

/// Copy a loop's blocks, giving every value and block a fresh identity.
///
/// The remainder loop is a second copy of the same body: the widened one runs
/// whole vectors, this one finishes what is left. Same remapping the inliner
/// does when it copies a callee, restricted to a set of blocks inside one
/// Copy a set of blocks, giving every value they define a fresh identity.
///
/// `snap` is the block table as it was when the copy was decided on, so the
/// copy reflects the loop before the transform edited it. Blocks outside the
/// set are shared, and so are the values they define -- those are the same
/// value in both copies.
fn clone_blocks(
    f: &mut Function,
    snap: &[Block],
    body: &[BlockId],
) -> (FxHashMap<BlockId, BlockId>, FxHashMap<ValueId, ValueId>) {
    let base = f.blocks.len();
    let bmap: FxHashMap<BlockId, BlockId> = body
        .iter()
        .enumerate()
        .map(|(i, &b)| (b, BlockId((base + i) as u32)))
        .collect();

    let mut vmap: FxHashMap<ValueId, ValueId> = FxHashMap::default();
    for &b in body {
        let defs: Vec<ValueId> = snap[b.idx()]
            .phis
            .iter()
            .map(|p| p.dst)
            .chain(snap[b.idx()].instrs.iter().filter_map(|i| i.dst()))
            .collect();
        for d in defs {
            let (ty, reg) = (f.value_ty(d), f.value_reg(d));
            let nv = f.new_value(ty, reg);
            vmap.insert(d, nv);
        }
    }

    let map_v = |v: ValueId, vmap: &FxHashMap<ValueId, ValueId>| *vmap.get(&v).unwrap_or(&v);
    let map_b = |b: BlockId, bmap: &FxHashMap<BlockId, BlockId>| *bmap.get(&b).unwrap_or(&b);

    let mut cloned: Vec<Block> = Vec::with_capacity(body.len());
    for &b in body {
        let src = &snap[b.idx()];
        let phis = src
            .phis
            .iter()
            .map(|p| Phi {
                dst: map_v(p.dst, &vmap),
                incoming: p
                    .incoming
                    .iter()
                    .map(|&(pb, v)| (map_b(pb, &bmap), map_v(v, &vmap)))
                    .collect(),
            })
            .collect();
        let mut instrs = src.instrs.clone();
        for ins in &mut instrs {
            ins.map_uses(&mut |v| map_v(v, &vmap));
            ins.map_dst(&mut |v| map_v(v, &vmap));
        }
        let mut term = src.term.clone();
        term.map_uses(&mut |v| map_v(v, &vmap));
        term.map_targets(&mut |t| map_b(t, &bmap));
        cloned.push(Block {
            phis,
            instrs,
            term,
            handler: src.handler,
        });
    }
    f.blocks.extend(cloned);

    // Blocks the copy leaves to now have an extra predecessor, and a phi that
    // does not name every predecessor is not SSA. The value on the new edge
    // is whatever the original edge carried, mapped into the copy.
    for &b in body {
        for t in snap[b.idx()].term.successors() {
            if bmap.contains_key(&t) {
                continue;
            }
            for phi in &mut f.blocks[t.idx()].phis {
                let Some(&(_, v)) = snap[t.idx()]
                    .phis
                    .iter()
                    .find(|p| p.dst == phi.dst)
                    .and_then(|p| p.incoming.iter().find(|(pb, _)| *pb == b))
                else {
                    continue;
                };
                phi.incoming.push((bmap[&b], map_v(v, &vmap)));
            }
        }
    }
    (bmap, vmap)
}
