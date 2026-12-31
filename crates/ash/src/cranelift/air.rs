//! Which opcode array this tier compiles: the bytecode's own, or AIR v2's
//! optimized serialization of it.
//!
//! The Cranelift tier used to lower raw bytecode straight to CLIF with no
//! optimization at all. Routing it through
//!
//! ```text
//! ops + reg_types --lower_with--> Function --PassManager--> verify --serialize--> ops'
//! ```
//!
//! is what makes it consume the *same* optimized array the interpreter and the
//! LLVM tier are being moved onto — the property on-stack replacement needs,
//! since an opcode index only means the same thing in every tier if every tier
//! was handed the same array. All of that lives in [`crate::air_pipeline`];
//! this module is the tier's side of it: the `ASH_AIR` gate, the fall-back
//! decision, and the type conversion between the two `TypeRef` spellings.
//!
//! # Why the gate is not widened here
//!
//! [`super::lower::lower_function`] pre-checks the function against
//! [`super::is_cranelift_lowerable`] *before* this stage runs, and this stage
//! re-checks whatever it produces. So the set of functions the tier accepts is
//! identical whether `ASH_AIR` is on or off: optimization changes the code the
//! tier compiles, never which functions it takes. That is deliberate — the
//! opcode gate refuses the object model for a reason recorded in git-bug,
//! and widening it is a separate decision from wiring up the pipeline.
//! [`gate_report`] measures what widening *would* buy without taking it.
//!
//! # Why the options are not tuned for this tier
//!
//! [`AirPassOptions::default`] is used verbatim, and the level comes from the
//! same `ASH_AIR_LEVEL` every other engine reads. Per-tier options would give
//! each engine a different opcode array, which is exactly the property this
//! wiring exists to establish. `Fma` in particular is lowered by
//! [`super::codegen`] as the fused instruction, the same single rounding the
//! interpreter's `mul_add` and the LLVM tier's `llvm.fma` perform, which is
//! what keeps a promoted function answering what the interpreter answered.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::OnceLock;

use crate::air_pipeline::{self, AirOptLevel, AirPassOptions, AshModule};
use crate::bytecode::DecodedBytecode;
use crate::opcodes::Opcode;
use crate::types::{HLFunction, TypeRef};

use super::backend::CraneliftTierContext;
use super::lower::{lowering_reject_reason, reject_reason_for_ops};

// ─────────────────────────────────────────────────────────────────────────────
// Gate
// ─────────────────────────────────────────────────────────────────────────────

/// Which IR this tier compiles from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AirMode {
    /// Lower the bytecode as decoded. The default, and the behaviour this tier
    /// had before the pipeline existed.
    Off,
    /// Lower AIR v2's optimized serialization of the bytecode.
    V2,
}

/// The `ASH_AIR*` settings, resolved once.
#[derive(Debug)]
pub struct AirConfig {
    pub mode: AirMode,
    pub level: AirOptLevel,
    pub opts: AirPassOptions,
    /// `ASH_AIR_LOG`: one line per function describing what the stage did.
    pub log: bool,
}

/// Parse an `ASH_AIR` spelling. `None` is an unrecognized value, which the
/// caller reports rather than treating as off — a typo and a deliberate `off`
/// produce identical behaviour, so only a message tells them apart.
pub fn parse_mode(v: &str) -> Option<AirMode> {
    match v.to_ascii_lowercase().as_str() {
        "v2" => Some(AirMode::V2),
        "" | "0" | "off" => Some(AirMode::Off),
        _ => None,
    }
}

/// Read the environment once. Every compile asks for this, and macOS `getenv`
/// takes a process-wide lock (the same reason `clif_dump_wanted` in
/// [`super::lower`] caches its spec).
pub fn config() -> &'static AirConfig {
    static CONFIG: OnceLock<AirConfig> = OnceLock::new();
    CONFIG.get_or_init(|| {
        // One reader for this variable, in air_pipeline. This one answered
        // Off when ASH_AIR was unset, so the tier had never compiled optimized
        // AIR in a default run -- the same defect the interpreter's gate had.
        let mode = if air_pipeline::air_enabled() {
            AirMode::V2
        } else {
            AirMode::Off
        };
        // One level for the whole pipeline; see air_pipeline::default_level.
        let level = air_pipeline::default_level();
        AirConfig {
            mode,
            level,
            opts: AirPassOptions::default(),
            log: std::env::var("ASH_AIR_LOG").is_ok_and(|v| v != "0" && !v.is_empty()),
        }
    })
}

// ─────────────────────────────────────────────────────────────────────────────
// The body a compile runs on
// ─────────────────────────────────────────────────────────────────────────────

/// The opcode array and register-type table one compile lowers.
///
/// Borrows the bytecode function whenever the AIR stage is off or declines, so
/// the default path costs no allocation and no copy.
pub struct Body<'a> {
    pub ops: Cow<'a, [Opcode]>,
    /// Register types indexed by register id. The optimized array can declare
    /// *more* registers than the bytecode function did — the serializer
    /// appends temporaries for parallel-copy cycles and for `Fma` products —
    /// so this is the table to size register storage from, never `func.regs`.
    pub regs: Cow<'a, [TypeRef]>,
    /// Whether `ops` came out of the v2 pipeline.
    pub optimized: bool,
}

impl<'a> Body<'a> {
    fn bytecode(func: &'a HLFunction) -> Self {
        Body {
            ops: Cow::Borrowed(func.ops()),
            regs: Cow::Borrowed(&func.regs),
            optimized: false,
        }
    }
}

/// The body to compile for `func`.
///
/// Never fails: every way the pipeline can decline ends in the unoptimized
/// bytecode, which is what this tier compiled before the pipeline existed. A
/// per-function fallback is the whole point of the staged migration — one
/// function v2 cannot handle must cost that function's optimization, not the
/// tier.
pub fn body_for<'a>(ctx: &CraneliftTierContext, func: &'a HLFunction) -> Body<'a> {
    let cfg = config();
    if cfg.mode == AirMode::Off {
        return Body::bytecode(func);
    }

    let decline = |reason: String| -> Body<'a> {
        if cfg.log {
            eprintln!("[air] findex={} bytecode: {reason}", func.findex);
        }
        Body::bytecode(func)
    };

    // The shared cache, not a private pipeline run: one function lowers to
    // AIR once and every consumer reads that result. `optimize_with` here was
    // the tier's own third copy.
    let opt = match air_pipeline::optimized(ctx.air_module(), func) {
        Ok(o) => o,
        Err(e) => return decline(format!("{} failed: {}", e.stage, e.brief())),
    };
    // What this body copied in, for a reload of one of those callees.
    crate::reload::note_inlined(
        func.findex as usize,
        opt.ir.inline_sites.iter().map(|site| site.callee as usize),
    );
    let s = match opt.serialized() {
        Ok(s) => s,
        Err(e) => return decline(format!("{} failed: {}", e.stage, e.brief())),
    };

    // Re-gate. The passes only ever remove opcodes, but the serializer
    // *normalizes* some (`GetThis` -> `Field`, `CallThis` -> `CallMethod`) and
    // the O3 inliner can pull a callee's opcodes into this function, so the
    // optimized array is not guaranteed to stay inside the subset even though
    // the bytecode was. Falling back keeps the tier's accepted set exactly
    // what it is with AIR off.
    if let Some(reason) = reject_reason_for_ops(
        ctx.bytecode().expect("opcodes belong to a bytecode context"),
        func,
        &s.ops,
    ) {
        // Fall back to the raw opcodes, which is what the comment above always
        // claimed and what the code did not do: `decline` refuses the function
        // outright, so a normalization the gate happens to exclude cost the
        // tier the whole function rather than just the optimization. Measured
        // on test_stdlib at --jit-threshold 1, turning AIR on took Cranelift
        // from 27 installs to 17 for exactly this reason.
        if cfg.log {
            eprintln!(
                "[air] findex={} optimized array refused ({reason}); using raw opcodes",
                func.findex
            );
        }
        return Body::bytecode(func);
    }

    if cfg.log {
        eprintln!(
            "[air] findex={} air: ops {} -> {} regs {} -> {}",
            func.findex,
            func.ops().len(),
            s.ops.len(),
            func.regs.len(),
            s.reg_types.len()
        );
    }
    Body {
        ops: Cow::Owned(s.ops),
        // v2 indexes the module type table with u32, ash with usize; the
        // values are the same indices.
        regs: Cow::Owned(s.reg_types.iter().map(|t| TypeRef(t.0 as usize)).collect()),
        optimized: true,
    }
}

// ─────────────────────────────────────────────────────────────────────────────
// Which lowering runs
// ─────────────────────────────────────────────────────────────────────────────

/// Whether this tier composes CLIF from the AIR IR ([`super::codegen`]) rather
/// than from a flat opcode array ([`super::lower`]).
///
/// On by default when AIR itself is on. `ASH_CL_CODEGEN=0` pins the tier to
/// the opcode lowerer, which is what makes "is this a codegen bug" answerable
/// by one environment variable instead of a rebuild.
// ─────────────────────────────────────────────────────────────────────────────
// Cranelift -> LLVM re-tier slots
// ─────────────────────────────────────────────────────────────────────────────

// The registry retains sites for as long as generated code can name them.
// AIR identity and program identity distinguish generations with equal pcs.
type RetierRegistry = HashMap<(usize, usize), Vec<std::sync::Arc<crate::retier::Site>>>;
static RETIER: std::sync::Mutex<Option<RetierRegistry>> = std::sync::Mutex::new(None);

/// Whether a loop running in this tier may be handed up to LLVM mid-flight.
///
/// On by default. `ASH_CL_RETIER=0` refuses the hand-off, which is what makes
/// "is this a re-tier bug" answerable by one environment variable rather than
/// a rebuild.
///
/// It was off by default for a day, as the mitigation for a hand-off that
/// dropped the loop's live registers. `37adeba` fixed that at the root by
/// transferring typed SSA snapshots, and leaving the mitigation in place cost
/// what the hand-off was buying: closure_call 249ms against 145ms and
/// method_call 189ms against 138ms, hybrid-auto on this Mac.
pub fn retier_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| !std::env::var("ASH_CL_RETIER").is_ok_and(|v| v == "0"))
}

/// The exits for one compile. `own_header` is the loop an OSR entry is rooted
/// at: the frame that runs the entry is in that loop, so it carries an exit
/// for it, whether the loop has loops inside it or sits inside another.
pub(super) fn retier_state_for(
    findex: usize,
    program: usize,
    opt: &std::sync::Arc<crate::air_pipeline::Optimized>,
    poll_epoch: usize,
    own_header: Option<u32>,
) -> HashMap<u32, std::sync::Arc<crate::retier::Site>> {
    use std::sync::Arc;
    if !retier_enabled() {
        return HashMap::new();
    }
    let log = std::env::var_os("ASH_OSR_LOG").is_some();
    if crate::osr::has_trap(&opt.ir) {
        if log {
            eprintln!("[retier] findex={findex}: no exits, the function catches");
        }
        return HashMap::new();
    }
    let cfg = air::v2::CfgInfo::build(&opt.ir);
    let forest = air::v2::LoopForest::analyze(&opt.ir, &cfg);
    let plan = crate::osr::analyze_loops(&opt.ir, &cfg, &forest);
    if !plan.eligible() {
        if log && !forest.is_empty() {
            eprintln!(
                "[retier] findex={findex}: no exits, no loop can be entered: {:?}",
                plan.refusals
            );
        }
        return HashMap::new();
    }
    // The same for every header of the function, and worth computing only
    // once a header needs a layout.
    let mut liveness = None;
    let mut guard = RETIER.lock().expect("retier mutex poisoned");
    let sites = guard
        .get_or_insert_with(Default::default)
        .entry((program, findex))
        .or_default();
    let mut exits = HashMap::new();
    for h in plan.entry_headers {
        let polled_by_calls = retier_worth_polling(&forest, h);
        if !polled_by_calls && own_header != Some(h) {
            // A straight-line entry has no loop to name.
            if log && forest.loops.iter().any(|l| l.header.0 == h) {
                eprintln!("[retier] findex={findex} header={h}: no exit, not an un-nested leaf loop");
            }
            continue;
        }
        let existing = sites
            .iter()
            .find(|s| s.layout.header.0 == h && Arc::ptr_eq(&s.layout.air, opt));
        let site = if let Some(site) = existing {
            site.clone()
        } else {
            let live = liveness.get_or_insert_with(|| {
                air::v2::liveness::Liveness::analyze(&opt.ir, &cfg)
            });
            match crate::retier::Layout::with_liveness(
                findex,
                opt.clone(),
                air::v2::ir::BlockId(h),
                live,
            ) {
                Ok(layout) => {
                    if log {
                        eprintln!(
                            "[retier] findex={findex} header={h}: exit at pc={} with {} inputs",
                            layout.pc,
                            layout.slots.len()
                        );
                    }
                    let site = Arc::new(crate::retier::Site::new(layout, poll_epoch));
                    sites.push(site.clone());
                    site
                }
                Err(e) => {
                    if log {
                        eprintln!("[retier] declined findex={findex} header={h}: {e}");
                    }
                    continue;
                }
            }
        };
        if polled_by_calls {
            site.mark_polled_by_calls();
        }
        exits.insert(h, site);
    }
    exits
}

/// Whether a loop header should carry a re-tier exit.
///
/// The exit's cost is not its check -- that rides the fiber poll's cold
/// edge -- but the register image it must be able to materialize, which
/// keeps every dominating definition live at the header. The rule is
/// nesting, not body size: a leaf loop with no parent is the only loop its
/// frame can be stuck in, so it carries the exit; that is the call benches'
/// single loop, and they are what the top tier helps.
///
/// Body size was tried first and is the wrong measure: this IR splits a
/// loop across many small blocks, so mandelbrot's ~10-instruction escape
/// loop sums well past any threshold and kept its poll.
fn retier_worth_polling(forest: &air::v2::LoopForest, header: u32) -> bool {
    let Some(l) = forest
        .innermost_first()
        .into_iter()
        .find(|&l| forest.get(l).header.0 == header)
    else {
        return false;
    };
    // OUTERMOST loops only. An enclosed header costs more than its own
    // polls: the exit must materialize a register image, which keeps every
    // dominating definition live at the header, and for a header wrapping a
    // hot inner loop that pressure lands inside the inner loop's register
    // allocation. Polling mandelbrot's pixel loop — 437k iterations, so the
    // loads themselves are noise — still cost ~200ms of a 467ms run that
    // way. The outermost header pays no such cost, and bounds the transfer
    // latency by one of its own iterations, which is what a frame stuck
    // anywhere inside actually needs.
    // Outermost AND un-nested. A frame inside a nested loop reaches its
    // outer header rarely, so the exit is taken late and the LLVM entry it
    // lands in has to restore a large register image before it can run —
    // measured on mandelbrot as a 50x loss, against a clear win on the
    // single-loop call benchmarks. Where the exit cannot be taken promptly,
    // it should not be placed at all.
    // Call-free loops too: the site is checked from the fiber poll's cold
    // edge the header already carries (`emit_header_polls`), so the
    // iteration pays nothing for it, and a leaf arithmetic loop is exactly
    // the frame that otherwise never reaches the top tier.
    let lp = forest.get(l);
    lp.parent.is_none() && lp.children.is_empty()
}

/// Exact layouts requested by compiled exits for this program.
pub fn retier_targets(findex: usize, program: usize) -> Vec<std::sync::Arc<crate::retier::Site>> {
    RETIER
        .lock()
        .expect("retier mutex poisoned")
        .as_ref()
        .and_then(|m| m.get(&(program, findex)))
        .cloned()
        .unwrap_or_default()
}

/// Probed positions are scheduling hints only, never snapshot identities.
pub fn retier_sites(findex: usize, program: usize) -> Vec<usize> {
    retier_targets(findex, program)
        .iter()
        .map(|s| s.layout.pc)
        .collect()
}

pub fn codegen_from_air() -> bool {
    static CELL: OnceLock<bool> = OnceLock::new();
    *CELL.get_or_init(|| {
        if !air_pipeline::air_enabled() {
            return false;
        }
        match std::env::var("ASH_CL_CODEGEN").as_deref() {
            Ok("0") | Ok("off") => false,
            _ => true,
        }
    })
}

/// Why `ASH_CL_SKIP` / `ASH_CL_ONLY` refuses this findex, if they do.
fn pinned_out(findex: usize) -> Option<&'static str> {
    fn list(var: &str) -> Vec<usize> {
        std::env::var(var)
            .ok()
            .map(|v| v.split(',').filter_map(|t| t.trim().parse().ok()).collect())
            .unwrap_or_default()
    }
    static SKIP: OnceLock<Vec<usize>> = OnceLock::new();
    static ONLY: OnceLock<Vec<usize>> = OnceLock::new();
    if SKIP.get_or_init(|| list("ASH_CL_SKIP")).contains(&findex) {
        return Some("ASH_CL_SKIP");
    }
    let only = ONLY.get_or_init(|| list("ASH_CL_ONLY"));
    if !only.is_empty() && !only.contains(&findex) {
        return Some("ASH_CL_ONLY");
    }
    None
}

/// Lower `findex` directly from optimized AIR V2.
///
/// There is deliberately no fallback to the classic opcode emitter. A
/// Cranelift decline is returned to the tier ladder, whose next backend is
/// LLVM; converting AIR V2 back into HashLink opcodes here would silently
/// restore the legacy architecture this path replaced.
pub fn lower_best(
    backend: &super::backend::AshCraneliftBackend,
    ctx: &CraneliftTierContext,
    findex: usize,
) -> anyhow::Result<super::lower::LoweredFunction> {
    // `ASH_CL_SKIP=<findex,...>` declines the tier for those functions, and
    // `ASH_CL_ONLY=<findex,...>` declines it for every other. Bisecting a
    // miscompile to one function is otherwise a rebuild per guess.
    if let Some(reason) = pinned_out(findex) {
        anyhow::bail!("{reason}");
    }
    crate::profile::count("cranelift air-codegen", 1);
    lower_air_codegen(backend, ctx, findex)
}

/// One AIR V2 codegen attempt. Returning the full error is important: forced
/// Cranelift mode reports the exact unsupported shape, while auto mode can
/// hand the function to LLVM without losing the reason.
fn lower_air_codegen(
    backend: &super::backend::AshCraneliftBackend,
    ctx: &CraneliftTierContext,
    findex: usize,
) -> anyhow::Result<super::lower::LoweredFunction> {
    let cfg = config();
    let bytecode = ctx.bytecode()?;
    let func_idx = ctx
        .func_index(findex)
        .ok_or_else(|| anyhow::anyhow!("findex {findex} is not a bytecode function"))?;
    let func = &bytecode.functions[func_idx];

    // Signature checks only. The opcode gate is not the right screen here:
    // this path never compiles the serialized array, so refusing a function
    // for an opcode that only exists in a serialization it does not read
    // would decline work it can actually do.
    if let Some(r) = super::lower::signature_reject_reason(bytecode, func) {
        anyhow::bail!("{r}");
    }

    let opt = air_pipeline::optimized(ctx.air_module(), func)
        .map_err(|e| anyhow::anyhow!("{} failed: {}", e.stage, e.brief()))?;
    crate::reload::note_inlined(
        func.findex as usize,
        opt.ir.inline_sites.iter().map(|site| site.callee as usize),
    );

    let osr_exits = retier_state_for(
        findex,
        ctx.bytecode()? as *const _ as usize,
        &opt,
        ctx.fiber_poll_epoch_address().unwrap_or(0),
        None,
    );
    let result = super::codegen::lower_air_function(backend, ctx, findex, &opt.ir, &osr_exits);
    if let Err(error) = &result {
        if cfg.log {
            eprintln!("[air] findex={findex} codegen declined: {error:#}");
        }
    }
    result
}

// ─────────────────────────────────────────────────────────────────────────────
// Gate delta report
// ─────────────────────────────────────────────────────────────────────────────

/// Whether optimized input changes which functions the tier's opcode gate
/// accepts, over a whole module.
///
/// [`body_for`] deliberately does not act on a widening (see the module docs),
/// so this is a measurement of what opening the pre-check to optimized input
/// would buy — and, in the other direction, of how often the optimized array
/// leaves the subset a bytecode function was already inside.
pub fn gate_report(bc: &DecodedBytecode, level: AirOptLevel, opts: &AirPassOptions) -> Vec<String> {
    let m = AshModule::new(bc);
    let (mut both_ok, mut both_refused, mut widened, mut narrowed, mut failed) = (0, 0, 0, 0, 0);
    // Refusal reasons, before and after, and the individual functions whose
    // verdict moved. A count alone cannot tell "optimization removed the one
    // Field access" from "optimization removed a whole dead branch".
    let mut before_reasons: Vec<(String, usize)> = Vec::new();
    let mut after_reasons: Vec<(String, usize)> = Vec::new();
    let mut moved: Vec<String> = Vec::new();

    let tally = |acc: &mut Vec<(String, usize)>, r: &str| match acc.iter_mut().find(|(k, _)| k == r)
    {
        Some((_, n)) => *n += 1,
        None => acc.push((r.to_string(), 1)),
    };

    for f in &bc.functions {
        let before = lowering_reject_reason(bc, f);
        if let Some(r) = &before {
            tally(&mut before_reasons, r);
        }
        let s = match air_pipeline::optimize_full(&m, f, level, opts) {
            Ok((s, _, _)) => s,
            Err(_) => {
                // The pipeline declining means the tier compiles the bytecode
                // unchanged, so admission is whatever `before` said.
                failed += 1;
                continue;
            }
        };
        let after = reject_reason_for_ops(bc, f, &s.ops);
        if let Some(r) = &after {
            tally(&mut after_reasons, r);
        }
        match (&before, &after) {
            (None, None) => both_ok += 1,
            (Some(_), Some(_)) => both_refused += 1,
            (Some(b), None) => {
                widened += 1;
                if moved.len() < 40 {
                    moved.push(format!(
                        "  WIDENED  findex={:<6} {:<32} was refused: {b}",
                        f.findex,
                        f.name()
                    ));
                }
            }
            (None, Some(a)) => {
                narrowed += 1;
                if moved.len() < 40 {
                    moved.push(format!(
                        "  NARROWED findex={:<6} {:<32} now refused: {a}",
                        f.findex,
                        f.name()
                    ));
                }
            }
        }
    }

    let top = |mut v: Vec<(String, usize)>| -> Vec<String> {
        v.sort_by(|a, b| b.1.cmp(&a.1).then(a.0.cmp(&b.0)));
        v.into_iter()
            .take(12)
            .map(|(r, n)| format!("  [{n:>6}x] {r}"))
            .collect()
    };

    let mut out = vec![
        format!(
            "gate delta at {level:?} over {} functions",
            bc.functions.len()
        ),
        format!(
            "accepted by both={both_ok} refused by both={both_refused} widened={widened} narrowed={narrowed} pipeline-declined={failed}"
        ),
        "refusal reasons on bytecode:".to_string(),
    ];
    out.extend(top(before_reasons));
    out.push("refusal reasons on the optimized array:".to_string());
    out.extend(top(after_reasons));
    out.extend(moved);
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::air_pipeline::Optimized;

    fn optimized(ops: &[air::opcodes::Opcode], regs: usize) -> std::sync::Arc<Optimized> {
        let types = vec![air::v2::ir::TypeRef(0); regs];
        let ir = air::v2::lower::lower(ops, &types).unwrap();
        let ser = air::v2::serialize::serialize(&ir).unwrap();
        std::sync::Arc::new(Optimized {
            ir,
            ser: ser.into(),
        })
    }

    /// The whole-function body polls only an un-nested outermost loop, so only that exit is
    /// reachable by a new call; the exit of a nested loop belongs to the OSR entry rooted at it.
    #[test]
    fn only_an_unnested_loop_is_marked_as_polled_by_calls() {
        use air::opcodes::{Opcode, RefInt, Reg};
        let int = |dst, n| Opcode::Int {
            dst: Reg(dst),
            ptr: RefInt(n),
        };
        let single = optimized(
            &[
                int(0, 0),
                int(1, 1),
                Opcode::Incr { dst: Reg(0) },
                Opcode::JSLt {
                    a: Reg(0),
                    b: Reg(1),
                    offset: -2,
                },
                Opcode::Ret { ret: Reg(0) },
            ],
            2,
        );
        let sites = retier_state_for(9001, 9001, &single, 0, None);
        assert_eq!(sites.len(), 1);
        assert!(sites.values().all(|s| s.polled_by_calls()));

        let nested = optimized(
            &[
                int(0, 0),
                int(1, 1),
                int(2, 2),
                Opcode::Incr { dst: Reg(2) },
                Opcode::JSLt {
                    a: Reg(2),
                    b: Reg(1),
                    offset: -2,
                },
                Opcode::Incr { dst: Reg(0) },
                Opcode::JSLt {
                    a: Reg(0),
                    b: Reg(1),
                    offset: -5,
                },
                Opcode::Ret { ret: Reg(0) },
            ],
            3,
        );
        assert!(retier_state_for(9002, 9002, &nested, 0, None).is_empty());
        let headers = crate::osr::analyze(&nested.ir).entry_headers;
        assert!(headers.len() >= 2, "{headers:?}");
        for h in headers {
            let sites = retier_state_for(9002, 9002, &nested, 0, Some(h));
            assert_eq!(sites.len(), 1);
            assert!(sites.values().all(|s| !s.polled_by_calls()), "header {h}");
        }
    }

    /// Only the exact spelling turns the pipeline on, and anything else is
    /// reported rather than quietly treated as off — a tier that optimized
    /// (or failed to) because of a typo would make every bug report ambiguous.
    #[test]
    fn only_v2_enables_the_pipeline() {
        assert_eq!(parse_mode("v2"), Some(AirMode::V2));
        assert_eq!(parse_mode("V2"), Some(AirMode::V2));
        assert_eq!(parse_mode("off"), Some(AirMode::Off));
        assert_eq!(parse_mode("0"), Some(AirMode::Off));
        assert_eq!(parse_mode(""), Some(AirMode::Off));
        for typo in ["v1", "on", "true", "2", "air"] {
            assert_eq!(parse_mode(typo), None, "ASH_AIR={typo}");
        }
    }
}
