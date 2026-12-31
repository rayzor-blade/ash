//! Tiered compilation: the policy that decides when a function is promoted,
//! the state shared with the compile brokers, and the two backends' entry
//! points.
//!
//! Split out of `interpreter` so the interpreter file is the interpreter. The
//! types here are `pub(crate)` rather than private because the interpreter
//! drives them; nothing outside this crate uses them.

#![allow(dead_code)]

mod call_ledger;
pub(crate) use call_ledger::CallLedger;
pub use call_ledger::{CallRow, CallSummary};
mod handoff;
pub(crate) use handoff::pay_owed_promote;
#[cfg(feature = "llvm")]
mod loop_callees;
mod promotion_queue;
pub(crate) use promotion_queue::submit as submit_promotion;

/// `ASH_TIER_DIRECT=1` hands every proposal to the promoter at once, in the
/// order made. Safe to run with.
pub(crate) fn direct_promotions() -> bool {
    env_flag!("ASH_TIER_DIRECT")
}

/// `ASH_TIER_NO_CALLEES=1` stops a promoted loop proposing its calls. Safe to run with.
pub(crate) fn no_callee_proposals() -> bool {
    env_flag!("ASH_TIER_NO_CALLEES")
}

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
mod retier_order;

#[cfg(feature = "llvm")]
use crate::interpreter::retier_abandoned;
use anyhow::Result;
#[cfg(feature = "llvm")]
use anyhow::anyhow;
use ash_core::bytecode::DecodedBytecode;
use ash_core::hl_bindings::{self as hl, hl_type};
#[cfg(feature = "llvm")]
use ash_core::llvm::module::JITModule;
#[cfg(feature = "llvm")]
use ash_core::runtime_handles::CompiledFunctionMeta;
use beadie::{Bead, OsrEntry, TieredAdapter, TieredBound};
use std::collections::{HashMap, HashSet};
use std::ffi::c_void;
#[cfg(feature = "llvm")]
use std::mem::ManuallyDrop;
use std::sync::{Arc, Condvar, Mutex, OnceLock};

/// Which rungs of the interpreter → Cranelift → LLVM ladder are active.
///
/// Selected with `--jit-tier` or `ASH_TIER`; `Auto` is the shipped ladder.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum TierMode {
    /// Two tiers: Cranelift at `jit_threshold` (falling back to LLVM for
    /// functions outside the Cranelift opcode subset), LLVM at
    /// `opt_threshold`.
    #[default]
    Auto,
    /// One tier, Cranelift only. Functions outside the subset never promote —
    /// useful for isolating the middle tier under test.
    Cranelift,
    /// One tier, LLVM only — the pre-ladder behaviour.
    Llvm,
    /// No promotion at all; pure interpretation.
    Off,
}

impl TierMode {
    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "auto" => Some(TierMode::Auto),
            "cranelift" | "cl" => Some(TierMode::Cranelift),
            "llvm" => Some(TierMode::Llvm),
            "off" | "none" => Some(TierMode::Off),
            _ => None,
        }
    }

    pub fn name(self) -> &'static str {
        match self {
            TierMode::Auto => "auto",
            TierMode::Cranelift => "cranelift",
            TierMode::Llvm => "llvm",
            TierMode::Off => "off",
        }
    }
}

#[derive(Debug, Clone)]
pub struct TieredConfig {
    pub enabled: bool,
    /// Compile every reached bytecode function synchronously before its first
    /// invocation. This is the execution policy for `--mode jit`: the
    /// interpreter remains the runtime host and native/stub bridge, but Haxe
    /// bytecode is never executed by it.
    pub compiled_only: bool,
    /// Invocations before a function is promoted to the Cranelift tier.
    pub jit_threshold: u64,
    /// Invocations before a function is promoted from the baseline JIT to
    /// the optimising tier.
    ///
    /// This is how many invocations it takes to reach the top tier by
    /// counting. A very high value does not turn the tier off; it means the
    /// counter is not what gets a function there.
    ///
    /// This rung is reached only by INTERPRETED calls and loop back-edges:
    /// once a caller is itself compiled it dispatches directly and stops
    /// ticking the callee's counter, so a threshold far above the Cranelift
    /// one is unreachable for any function whose callers compile.
    ///
    /// Presets choose how eagerly to pay LLVM's compilation and memory cost:
    /// applications keep ordinary UI work in Cranelift, while throughput and
    /// frame-budget presets reach the optimising tier sooner.
    pub opt_threshold: u64,
    /// Loop iterations before a function is proposed for the optimising tier,
    /// when that should differ from `opt_threshold`. `None` follows it.
    ///
    /// A call count says a function is busy; an iteration count says a loop
    /// is. They are not the same demand, and a low iteration count sends
    /// loops that are merely warm, such as a tree walk, to LLVM.
    pub loop_threshold: Option<u64>,
    /// Cap on how wide a signature may be to promote.
    ///
    /// Calls beyond the inline eight use the backend's uniform entry. Keep a
    /// configurable cap for diagnosing wide-call failures without leaving hot
    /// functions on the interpreter under the default policy.
    pub max_jit_args: usize,
    pub min_ops_for_promotion: usize,
    pub log_promotions: bool,
    pub strict_mode: bool,
    pub hot_reload: bool,
    pub tier_mode: TierMode,
}

impl Default for TieredConfig {
    fn default() -> Self {
        Self {
            enabled: false,
            compiled_only: false,
            jit_threshold: 100,
            opt_threshold: 250,
            loop_threshold: None,
            max_jit_args: 32,
            // 0 disables the static opcode-size gate; promotion hotness is call-count based.
            min_ops_for_promotion: 0,
            log_promotions: false,
            strict_mode: true,
            hot_reload: false,
            tier_mode: TierMode::Auto,
        }
    }
}

/// Threshold sets for common program shapes.
///
/// | Preset        | jit | opt   | Suits                                       |
/// |---------------|-----|-------|---------------------------------------------|
/// | `Script`      |  20 | 2 000 | one-shot CLI work; optimise only if the run lasts |
/// | `Application` | 100 | 10 000 | ordinary UI work stays in Cranelift         |
/// | `Game`        |  10 |   200 | frame budgets: calls reach LLVM early, loops after 10 000 iterations |
/// | `Server`      |  50 |   250 | long-lived processes; compile cost amortises |
/// | `Benchmark`   |   2 |    10 | drive everything through every tier          |
/// | `Development` | 100 | 5 000 | favours iteration over peak                 |
/// | `Interpreter` | off |   off | no JIT at all                               |
///
/// Most of these are shaped by what a program needs day to day. `Benchmark` is
/// not: it exists to exercise the tiers themselves, and on a short program it
/// will be SLOWER, because compiles it cannot amortise still get paid for —
/// at `jit_threshold` 1, bench_deltablue goes from 66ms to 468ms. A published
/// benchmark row should therefore name the preset its readers actually run.
///
/// A preset is a starting point, not a policy: take one and adjust, or build
/// a [`TieredConfig`] directly. `ASH_TIER1` still overrides the LLVM rung at
/// runtime whatever the config says.
#[derive(Debug, Clone)]
pub enum TierPreset {
    Script,
    Application,
    Game,
    Server,
    Benchmark,
    Development,
    Interpreter,
    /// Use the given config verbatim.
    Custom(TieredConfig),
}

impl TierPreset {
    /// Parse a preset by name. Returns `None` for an unknown name so the
    /// caller can report it rather than silently choosing a default.
    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "script" => Some(TierPreset::Script),
            "application" | "app" => Some(TierPreset::Application),
            "game" => Some(TierPreset::Game),
            "server" => Some(TierPreset::Server),
            "benchmark" | "bench" => Some(TierPreset::Benchmark),
            "development" | "dev" => Some(TierPreset::Development),
            "interpreter" | "interp" | "none" => Some(TierPreset::Interpreter),
            _ => None,
        }
    }

    pub fn names() -> &'static [&'static str] {
        &[
            "script",
            "application",
            "game",
            "server",
            "benchmark",
            "development",
            "interpreter",
        ]
    }

    pub fn to_config(self) -> TieredConfig {
        let base = TieredConfig::default();
        match self {
            TierPreset::Script => TieredConfig {
                enabled: true,
                jit_threshold: 20,
                opt_threshold: 2_000,
                ..base
            },
            // GUI work arrives in short bursts with long idle periods. Keep
            // warm functions in Cranelift; reserve LLVM for sustained hot
            // loops that can amortise its compilation and retained metadata.
            TierPreset::Application => TieredConfig {
                enabled: true,
                jit_threshold: 10,
                opt_threshold: 10_000,
                ..base
            },
            // A frame budget is the constraint, not throughput. Promote while
            // the program is still loading so a compile does not land in the
            // middle of frame 400: a function called once per frame passes 10
            // in the first sixth of a second and 200 within a few seconds, so
            // both tiers are reached during startup rather than during play.
            // Loops wait for 10 000 iterations: LLVM pays off on dense loops,
            // and at 200 it was also taking pointer-chasing ones.
            TierPreset::Game => TieredConfig {
                enabled: true,
                jit_threshold: 10,
                opt_threshold: 200,
                loop_threshold: Some(10_000),
                ..base
            },
            TierPreset::Server => TieredConfig {
                enabled: true,
                jit_threshold: 50,
                opt_threshold: 250,
                ..base
            },
            // Not shaped by a program's needs: this one exists to pull every
            // performance lever, promoting almost at once so every function
            // passes through both tiers and the whole machinery is exercised.
            TierPreset::Benchmark => TieredConfig {
                enabled: true,
                jit_threshold: 2,
                opt_threshold: 10,
                ..base
            },
            TierPreset::Development => TieredConfig {
                enabled: true,
                jit_threshold: 100,
                opt_threshold: 5_000,
                ..base
            },
            TierPreset::Interpreter => TieredConfig {
                enabled: false,
                jit_threshold: u64::MAX,
                opt_threshold: u64::MAX,
                tier_mode: TierMode::Off,
                ..base
            },
            TierPreset::Custom(c) => c,
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct TieredStats {
    pub attempted_promotions: u64,
    pub successful_promotions: u64,
    pub failed_promotions: u64,
    pub compiled_calls: u64,
    pub fallback_calls: u64,
    /// Functions whose installed code came from the Cranelift middle tier.
    pub cranelift_promotions: u64,
    /// Functions whose installed code came from the LLVM top tier (either as
    /// a tier-0 fallback or as a tier-1 upgrade).
    pub llvm_promotions: u64,
}

/// Widen a type kind to the `u32` that `ValueTypeKind::try_from` takes.
///
/// The cast is a no-op under clang (bindgen types `hl_type_kind` u32) but a
/// real conversion under MSVC (i32), so clippy's `unnecessary_cast` is wrong
/// on exactly one platform — hence the allow lives here, once.
#[allow(clippy::unnecessary_cast)]
#[inline(always)]
pub(crate) fn kind_u32(kind: hl::hl_type_kind) -> u32 {
    kind as u32
}

/// Everything needed to call one promoted function, cached per findex.
///
/// `Copy`, deliberately. This is read on every invocation of every compiled
/// function — ~10M times in one nbody run — and an `Arc<[u32]>` here cost an
/// atomic increment and decrement per call for a value that never changes once
/// the function is compiled. Signatures up to eight arguments — every one that
/// matters for throughput — keep their kinds inline, so the steady-state
/// dispatch path touches no refcount and no allocation. A wider signature
/// carries a leaked slice instead, allocated once at registration.
#[derive(Debug, Clone, Copy)]
pub(crate) struct CompiledFunctionEntry {
    pub(crate) fn_addr: usize,
    // Kinds carry the bindgen alias, not a bare integer: MSVC types the C
    // enum i32 where clang types it u32, so only the alias compiles on both.
    // Must stay agreed with ash_core's `CompiledFunctionMeta`, which is
    // alias-typed the same way.
    pub(crate) arg_kinds: [hl::hl_type_kind; 8],
    pub(crate) nargs: u8,
    pub(crate) ret_kind: hl::hl_type_kind,
    /// Backend-emitted uniform entry, `extern "C" fn(*const i64) -> i64`, for
    /// signatures no fixed-arity ladder in Rust can express. Zero when the
    /// ordinary typed call handles this function.
    pub(crate) uniform_addr: usize,
    /// The full kind list once `nargs` exceeds the inline array. Leaked once
    /// per wide function — a handful per program — so the entry stays `Copy`
    /// and the common path keeps its refcount-free dispatch.
    pub(crate) wide_kinds: Option<&'static [hl::hl_type_kind]>,
}

impl CompiledFunctionEntry {
    #[inline(always)]
    pub(crate) fn args(&self) -> &[hl::hl_type_kind] {
        match self.wide_kinds {
            Some(wide) => wide,
            None => &self.arg_kinds[..self.nargs as usize],
        }
    }
}

/// A callee's marshaling signature, read off the bytecode once at bead
/// registration. Same inline/wide split as [`CompiledFunctionEntry`].
#[derive(Debug, Clone, Copy)]
pub(crate) struct CallSignature {
    pub(crate) arg_kinds: [hl::hl_type_kind; 8],
    pub(crate) nargs: u8,
    pub(crate) ret_kind: hl::hl_type_kind,
    pub(crate) wide_kinds: Option<&'static [hl::hl_type_kind]>,
}

/// The pre-warmed LLVM JIT module, owned by whichever broker thread first
/// claims it and then kept behind `TieredSharedCtx::llvm`.
///
/// `ManuallyDrop` because LLVM objects may throw foreign exceptions during
/// drop on some platforms — the module is intentionally leaked at exit (same
/// as the old worker's `std::mem::forget` on shutdown).
#[cfg(feature = "llvm")]
pub(crate) struct LlvmModule(pub(crate) ManuallyDrop<JITModule<'static>>);

// SAFETY: the module is only ever touched while `TieredSharedCtx::llvm` is
// locked, so exactly one thread dereferences it at a time — the same
// justification the old single-broker-thread hand-off relied on, now enforced
// by the mutex instead of by there being only one broker.
#[cfg(feature = "llvm")]
unsafe impl Send for LlvmModule {}

// One tier-state cell per process, touched only at promotion time — boxing the
// large pre-warm variant would add indirection for no measurable gain.
#[allow(clippy::large_enum_variant)]
#[cfg(feature = "llvm")]
pub(crate) enum LlvmState {
    /// Not started. The first promotion request starts it, so a program
    /// that promotes nothing never initialises LLVM; its first LLVM compile
    /// comes two orders of magnitude of calls later, by when it is built.
    Deferred(LlvmSeed),
    /// Under construction on a background thread, not yet joined.
    ///
    /// Module construction is off the startup path because a developer's
    /// measure of a VM includes how long it takes to start. It can be there
    /// only because `prepare_process_globals` took the process-global half --
    /// runtime selection, HDLL dlopen, dynamic-call hook -- and left this
    /// pure LLVM work.
    Building(std::thread::JoinHandle<Option<PrewarmedJit>>),
    /// Built and handed off, not yet claimed.
    Pending(PrewarmedJit),
    Ready(LlvmModule),
    /// Pre-warm failed; the LLVM tier is unavailable for this run.
    Unavailable,
}

/// Same cell, one state: a build without the `llvm` feature has no top tier.
#[cfg(not(feature = "llvm"))]
pub(crate) enum LlvmState {
    Unavailable,
}

/// Cranelift middle tier, built lazily on the broker thread at the first
/// promotion (~1 ms; deliberately not part of startup).
pub(crate) struct CraneliftTier {
    pub(crate) backend: ash_core::cranelift::AshCraneliftBackend,
    pub(crate) ctx: ash_core::cranelift::CraneliftTierContext,
}

/// `(findex, site) -> (configuration, register-image width)`; see
/// [`TieredSharedCtx::osr_image_regs`].
pub(crate) type OsrImageRecords =
    HashMap<(usize, u64), (ash_core::air_pipeline::AirConfigKey, usize)>;

/// Record what `entries` for `findex` were built from.
pub(crate) fn record_osr_images(
    ctx: &TieredSharedCtx,
    findex: usize,
    entries: &[OsrEntry],
    cfg: ash_core::air_pipeline::AirConfigKey,
    regs: usize,
) {
    let mut map = ctx
        .osr_image_regs
        .lock()
        .expect("osr_image_regs mutex poisoned");
    for e in entries {
        map.insert((findex, e.site), (cfg, regs));
    }
}

/// A Cranelift OSR entry to build for a header that turned hot after its
/// function was compiled. Built on [`LateEntryWorker`]'s thread rather than
/// the interpreter's: one costs little, but a program with many short hot
/// loops asks for many, and each stalled the loop it was for.
pub(crate) struct LateEntryJob {
    pub(crate) findex: usize,
    pub(crate) header_pc: usize,
    pub(crate) tier: Arc<CraneliftTier>,
    pub(crate) bead: Arc<Bead>,
    pub(crate) opt: Arc<ash_core::air_pipeline::Optimized>,
    pub(crate) cfg: ash_core::air_pipeline::AirConfigKey,
}

/// An entry the worker built. The interpreter attaches it to the bead at
/// its next probe of that header, so the attach and the transfer stay on
/// the thread that owns the frame.
pub(crate) struct LateEntryDone {
    pub(crate) findex: usize,
    pub(crate) header_pc: usize,
    pub(crate) addr: usize,
    /// What the entry was built from, for [`record_osr_images`].
    pub(crate) cfg: ash_core::air_pipeline::AirConfigKey,
    pub(crate) regs: usize,
}

/// The thread that builds late Cranelift entries, started on first use.
pub(crate) struct LateEntryWorker {
    pub(crate) jobs: std::sync::mpsc::Sender<LateEntryJob>,
    pub(crate) done: std::sync::mpsc::Receiver<LateEntryDone>,
}

impl LateEntryWorker {
    pub(crate) fn spawn() -> Self {
        let (jobs, rx) = std::sync::mpsc::channel::<LateEntryJob>();
        let (tx, done) = std::sync::mpsc::channel::<LateEntryDone>();
        std::thread::Builder::new()
            .name("ash-osr-entry".into())
            .spawn(move || {
                for job in rx {
                    match ash_core::cranelift::codegen::compile_osr_entry(
                        &job.tier.backend,
                        &job.tier.ctx,
                        &job.bead,
                        job.findex,
                        &job.opt,
                        job.header_pc,
                    ) {
                        Ok((addr, positions)) => {
                            ash_core::profile::register_jit_code(
                                job.findex as u32,
                                ash_core::profile::Tier::Cranelift,
                                addr,
                            );
                            ash_core::jit_map::set_positions(addr, positions);
                            let sent = tx.send(LateEntryDone {
                                findex: job.findex,
                                header_pc: job.header_pc,
                                addr,
                                cfg: job.cfg,
                                regs: job.opt.ser.reg_types.len(),
                            });
                            if sent.is_err() {
                                return;
                            }
                        }
                        Err(e) => {
                            if osr_logging() {
                                eprintln!(
                                    "[osr] late cranelift entry declined findex={} pc={}: {e:#}",
                                    job.findex, job.header_pc
                                );
                            }
                        }
                    }
                }
            })
            .expect("spawn ash-osr-entry");
        Self { jobs, done }
    }
}

/// Threads draining the tier-0 compile queue. A hot program asks for
/// dozens of Cranelift compiles in its first tens of milliseconds, and
/// with one thread the function the mutator is waiting for queues behind
/// every function that turned hot before it. Half the cores, leaving room
/// for the mutator and the promoter, and never more than four.
/// `ASH_TIER0_WORKERS=<n>` sets it directly.
pub(crate) fn tier0_workers() -> usize {
    static CELL: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *CELL.get_or_init(|| {
        if let Some(n) = std::env::var("ASH_TIER0_WORKERS")
            .ok()
            .and_then(|v| v.parse::<usize>().ok())
        {
            return n.max(1);
        }
        let cores = std::thread::available_parallelism().map_or(1, |n| n.get());
        (cores / 2).clamp(1, 4)
    })
}

/// `ASH_STUB_COMPILE=1` makes compiled code that reaches an uncompiled
/// callee compile it on the spot, on the mutator, instead of running it in
/// the interpreter until the ladder promotes it; safe, for measuring.
pub(crate) fn stub_compile_enabled() -> bool {
    static CELL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *CELL.get_or_init(|| {
        matches!(
            std::env::var("ASH_STUB_COMPILE").as_deref(),
            Ok("1") | Ok("on")
        )
    })
}

/// `ASH_OSR_ENTRY_SYNC=1` builds late Cranelift entries on the interpreter
/// thread, as before the worker; safe, for measuring the stall.
pub(crate) fn late_entry_sync() -> bool {
    static CELL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *CELL.get_or_init(|| {
        matches!(
            std::env::var("ASH_OSR_ENTRY_SYNC").as_deref(),
            Ok("1") | Ok("on")
        )
    })
}

/// Raw handles the Cranelift lowering needs; all process-lifetime shared
/// arrays, captured once in `enable_tiered`.
#[derive(Clone)]
pub(crate) struct SharedArrayHandles {
    pub(crate) globals_data: usize,
    pub(crate) functions_ptrs: usize,
}

/// What a reload can grow of the runtime tables the tiers read: how many
/// globals the program has, and the runtime `hl_type*` of every type, copied
/// out of `SharedRuntimeHandles::c_types` so the Cranelift tier can hand a
/// type identity to an allocator without borrowing the interpreter's tables
/// across threads.
pub(crate) struct RuntimeTables {
    pub(crate) nglobals: usize,
    pub(crate) c_types: Vec<usize>,
}

impl RuntimeTables {
    pub(crate) fn of(shared: &ash_core::runtime_handles::SharedRuntimeHandles) -> Arc<Self> {
        Arc::new(RuntimeTables {
            nglobals: shared.nglobals,
            c_types: shared.c_types.iter().map(|p| *p as usize).collect(),
        })
    }
}

/// For each function, the vtable slots that hold its address, with the reload
/// generation they were found for.
type VtableSlots = (u64, Arc<HashMap<usize, Vec<(usize, usize)>>>);

/// State shared between the interpreter thread and beadie's tier brokers.
/// Compile closures capture this via `Arc`.
pub(crate) struct TieredSharedCtx {
    pub(crate) log_promotions: bool,
    /// `ASH_TIER_LOG=1` (or `--jit-log`): one line per installed function
    /// naming the findex and the tier that produced it.
    pub(crate) tier_log: bool,
    pub(crate) mode: TierMode,
    /// Whether this run prohibits interpreted Haxe frames. In this mode the
    /// Cranelift baseline is installed synchronously and its statically known
    /// re-tier sites drive LLVM OSR entry generation.
    pub(crate) compiled_only: bool,
    /// The LLVM top tier. Pre-warmed on the MAIN thread by `enable_tiered`,
    /// before any bytecode runs, because module init GC-allocates (constants,
    /// obj runtimes, enum marks) and a broker-side collection would scan the
    /// wrong stack. Only compilation happens here.
    pub(crate) llvm: Mutex<LlvmState>,
    /// The Cranelift middle tier. `None` until first use, `Some(None)` once
    /// construction has been tried and failed.
    pub(crate) cranelift: Mutex<Option<Option<Arc<CraneliftTier>>>>,
    pub(crate) arrays: SharedArrayHandles,
    /// The globals count and the C types as of the last reload.
    pub(crate) tables: Mutex<Arc<RuntimeTables>>,
    /// The decoded bytecode the brokers lower from — OWNED, not borrowed.
    ///
    /// This was an AtomicUsize holding a raw pointer published by the CLI,
    /// with a SAFETY note asking the caller to keep the decode alive for the
    /// whole process. That contract is unenforceable and was duly broken:
    /// removing the exit-time join let main drop the decode while a broker
    /// was still lowering, and the broker indexed a freed Vec ("len is 469
    /// but the index is 14155380286610417437"). Leaking the decode by hand
    /// fixed that one site and CI found the next.
    ///
    /// Holding an Arc makes the lifetime a fact rather than a request: every
    /// compile thread captures this context by Arc, so the bytecode cannot
    /// outlive its readers or be dropped beneath them.
    ///
    /// Swapped by [`Self::reload`]; a compile in flight keeps the Arc it
    /// started from.
    pub(crate) bytecode: Mutex<Arc<DecodedBytecode>>,
    /// Bumped by every reload. A compile that began under an older value
    /// installs nothing: its body describes a program that no longer exists.
    pub(crate) reload_generation: std::sync::atomic::AtomicU64,
    /// What a reload rebuilds the top tier's module from.
    #[cfg(feature = "llvm")]
    pub(crate) llvm_seed: Mutex<Option<LlvmSeed>>,
    /// Set by a reload that found the top tier's lock held: the module was
    /// built from the program before it, and the lock's next holder puts it
    /// back to `Deferred` (`take_reloaded_module`).
    #[cfg(feature = "llvm")]
    pub(crate) llvm_stale: std::sync::atomic::AtomicBool,
    /// `max(findex) + 1`, matching the length of `functions_ptrs`.
    pub(crate) max_findex: std::sync::atomic::AtomicUsize,
    /// Findexes whose installed code already came from LLVM — a tier-1
    /// upgrade for those would recompile identical code.
    pub(crate) llvm_done: Mutex<HashSet<usize>>,
    /// Findexes whose LLVM compile already failed. beadie re-proposes a
    /// promotion that returned no code, which is what lets a REFUSAL turn
    /// into code later; a failed compile would just fail again at full
    /// price, each attempt holding the global `llvm` mutex, so the answer
    /// is memoized and the re-proposals cost a null return.
    pub(crate) llvm_failed: Mutex<HashSet<usize>>,
    /// Loop headers the interpreter has probed hot, `findex -> header pcs`,
    /// written by `note_hot_loop` on the main thread and read by the broker
    /// when an LLVM promote finishes. The pcs index the SAME opcode array the
    /// interpreter executes (`air::Cache::body`), which the broker mirrors
    /// through the shared `air_pipeline::optimized` cache — an entry compiled
    /// against a separately optimized copy would name a different
    /// instruction.
    pub(crate) hot_loop_pcs: Mutex<HashMap<usize, Vec<usize>>>,
    /// Functions with a live frame of their own directly beneath a call to
    /// them — the recursion counterpart of a hot loop.
    ///
    /// A loop and a re-entry are the same evidence wearing different clothes:
    /// a frame of this function is running and has more of itself to do, so
    /// code compiled for it has somewhere to land. Recursion is the shape with
    /// no loop header, so `hot_loop_pcs` never sees it, and fib is nothing
    /// else -- 340ms on the middle tier against 34ms on the top one.
    ///
    /// "Directly beneath" is the interpreter's view of the stack, which is
    /// wider than a self-call: compiled frames are not on it, so mutual
    /// recursion registers here too once either function reaches Cranelift and
    /// stops interposing an interpreted frame. That is the same fact, not a
    /// false positive -- the frame really is live and really will be returned
    /// into. Before either side compiles, mutual recursion has no signal at
    /// all; measured on a mutual fib(38) that costs nothing, because the pair
    /// promotes as soon as the first of them compiles.
    pub(crate) live_frame: Mutex<std::collections::HashSet<usize>>,
    /// Functions observed being called from a frame that is deep in a loop of
    /// its own -- the third shape of the same evidence.
    ///
    /// A leaf carries no loop and no re-entry, so neither `hot_loop_pcs` nor
    /// `live_frame` can ever see it, and once its caller runs as compiled
    /// code the interpreter stops seeing it at all. What is visible while the
    /// caller is still interpreted is the caller's own back-edge count: a
    /// frame 64 iterations into its loop has work left, and every callee it
    /// reaches is part of that work. bench_method_call's `step` is exactly
    /// this shape -- eleven opcodes, no loop, 100M calls from one frame.
    pub(crate) called_from_loop: Mutex<std::collections::HashSet<usize>>,
    /// Promotes postponed after an OSR hand-off, and which of those
    /// functions the interpreter has since entered a second time.
    pub(crate) handoff: handoff::HandoffLedger,
    /// `findex -> [(type index, vtable slot)]`, over every HOBJ/HSTRUCT
    /// type whose vtable names the findex (own protos and inherited ones —
    /// `pindex` is absolute across the super chain, and every subclass's
    /// `vobj_proto` holds its own COPY of the ancestor's row). Built once,
    /// on the first install that needs it.
    ///
    /// This exists because `hl_get_obj_proto` fills `vobj_proto` by value
    /// from `functions_ptrs` at type-init time: promotion updates the slot
    /// it copied FROM, and without this map the copies keep the interpreter
    /// stub sentinels forever — which made every virtual dispatch from
    /// compiled code take a malloc-per-call bridge through the interpreter.
    /// Measured: 100M dispatches in 26.6s, 77% of it interpreter samples.
    /// It is kept with the reload generation it was built for, and a reload
    /// drops it: the next install builds it from the new program's
    /// prototypes.
    pub(crate) vtable_slots: Mutex<Option<VtableSlots>>,
    /// OSR entries an LLVM promote has compiled but not yet attached,
    /// `findex -> entries`. The broker cannot attach them itself: beadie's
    /// adapter installs the main code pointer only after the compile closure
    /// returns, and `swap_compiled_with_osr` before that install would have
    /// its table orphaned by the install's generation bump. The main thread
    /// attaches on next observing the fresh pointer in `tiered_on_invoke` —
    /// for a single-invocation hot loop that observation comes from the
    /// back-edge ticks, at most 64 iterations later.
    pub(crate) pending_osr: Mutex<HashMap<usize, Vec<OsrEntry>>>,
    /// What each OSR entry was built from, by `(findex, site)`: the
    /// configuration the function was lowered under, and how wide the
    /// register image came out.
    ///
    /// `OsrEntry` carries a site and an address and nothing else, so this is
    /// where an entry's configuration travels with it. Every producer records
    /// one row per entry it stages, and a transfer reads the row for its own
    /// site: an entry with no row is not taken. Per site because producers
    /// replace each other's entries a site at a time (a late Cranelift door,
    /// then the LLVM entries staged with a promote). Breaking the invariant
    /// does not fail closed: the entry addresses its slots `value_reg(v) * 8`
    /// and reads them with no bounds check, so the recorded symptom is a
    /// different checksum on every run.
    ///
    /// The configuration is the invariant itself and the width is a second
    /// witness, because a pipeline difference can move a value to a different
    /// register without changing how many there are -- the O3 inliner remaps
    /// a whole callee register table, and SROA mints more. Checking the key
    /// is what makes this a guard rather than a coincidence detector, and it
    /// matters now that the level is a per-consumer choice rather than one
    /// process-wide `OnceLock` nobody could disagree with.
    pub(crate) osr_image_regs: Mutex<OsrImageRecords>,
    /// Uniform-ABI entries the backends emitted, `findex -> address`. The
    /// marshaling signature is read off the bytecode at bead registration,
    /// before any compile has happened, so the address a compile produces has
    /// to reach the entry builder some other way.
    pub(crate) uniform_entries: Mutex<HashMap<usize, usize>>,
    /// Per-findex beads for compiled-only lazy sentinel resolution. The lock
    /// protects bead creation; the backend mutexes serialize cold compiles.
    /// Registered with `adapter` so a baseline with a re-tier site can be
    /// queued for the top tier.
    pub(crate) worker_beads: Mutex<HashMap<usize, TieredBound>>,
    /// The interpreter's bead for each registered function, so compiled loops
    /// can propose the top tier for a function they have run long enough.
    pub(crate) hot_bounds: Mutex<HashMap<usize, TieredBound>>,
    /// Functions a compiled loop has already proposed.
    pub(crate) loops_proposed: Mutex<HashSet<usize>>,
    /// Loop iterations in compiled code that count as one top-tier proposal.
    pub(crate) loop_threshold: u64,
    /// Whether the program runs under hot reload.
    pub(crate) hot_reload: bool,
    /// The top-tier compiles ash has proposed and the promoter has not been given.
    pub(crate) promotions: promotion_queue::PromotionQueue,
    /// The runtime's adapter. Weak: dropping it joins the broker threads, and
    /// a queued compile holds this context.
    pub(crate) adapter: std::sync::Weak<TieredAdapter>,
    /// Serializes the check/compile/install sequence for cold worker entries.
    /// Dependency discovery runs after this guard is released, so recursive
    /// closure graphs do not deadlock it.
    pub(crate) worker_compile_lock: Mutex<()>,
    /// Functions whose AIR V2 closure dependencies have been prepared for
    /// native worker execution. A second OS worker waits for an in-progress
    /// scan; recursion on the preparing thread recognizes its own cycle.
    pub(crate) worker_closure_deps: Mutex<HashMap<usize, WorkerClosureDepsState>>,
    pub(crate) worker_closure_deps_changed: Condvar,
    pub(crate) attempted: std::sync::atomic::AtomicU64,
    pub(crate) failed: std::sync::atomic::AtomicU64,
    pub(crate) cranelift_promotions: std::sync::atomic::AtomicU64,
    pub(crate) llvm_promotions: std::sync::atomic::AtomicU64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum WorkerClosureDepsState {
    Preparing(std::thread::ThreadId),
    Ready,
}

/// The inputs `enable_tiered` built the LLVM module from, kept so a reload
/// can build another the same way.
#[cfg(feature = "llvm")]
#[derive(Clone)]
pub(crate) struct LlvmSeed {
    pub(crate) path: std::path::PathBuf,
    pub(crate) shared: ash_core::runtime_handles::SharedRuntimeHandles,
    pub(crate) hot_reload: bool,
    pub(crate) compiled_only: bool,
}

/// Build the LLVM module `seed` describes, from `bytecode`, on a thread named
/// `name`. The first promotion to the top tier joins it.
#[cfg(feature = "llvm")]
pub(crate) fn build_llvm_module(
    seed: &LlvmSeed,
    bytecode: Arc<DecodedBytecode>,
    name: &str,
) -> LlvmState {
    let (path, shared, hot_reload, compiled_only) = (
        seed.path.clone(),
        seed.shared.clone(),
        seed.hot_reload,
        seed.compiled_only,
    );
    let building = std::thread::Builder::new()
        .name(name.to_string())
        .spawn(move || {
            match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                ash_core::llvm_init::ensure();
                let context: &'static inkwell::context::Context =
                    Box::leak(Box::new(inkwell::context::Context::create()));
                let mut jit = JITModule::new_with_shared_runtime(context, &path, bytecode, shared);
                jit.set_hot_reload(hot_reload);
                jit.set_lazy_compilation(compiled_only);
                PrewarmedJit(Box::into_raw(Box::new(ManuallyDrop::new(jit))))
            })) {
                Ok(pw) => Some(pw),
                Err(_) => {
                    eprintln!("[tiered] building the LLVM module panicked; the LLVM tier is off");
                    None
                }
            }
        });
    match building {
        Ok(h) => LlvmState::Building(h),
        Err(_) => LlvmState::Unavailable,
    }
}

/// Start a deferred LLVM build, without waiting for it. Skipped when the
/// lock is held: whoever holds it is a compile, which starts the build itself.
#[cfg(feature = "llvm")]
fn start_deferred_llvm(ctx: &TieredSharedCtx) {
    let Ok(mut guard) = ctx.llvm.try_lock() else {
        return;
    };
    take_reloaded_module(ctx, &mut guard);
    if matches!(&*guard, LlvmState::Deferred(_)) {
        let LlvmState::Deferred(seed) = std::mem::replace(&mut *guard, LlvmState::Unavailable)
        else {
            unreachable!()
        };
        *guard = build_llvm_module(&seed, ctx.bytecode(), "ash-jit-llvm");
    }
}

/// Put a module built from the program before a reload back to `Deferred`,
/// so it is built again from the current one. Every holder of the top
/// tier's lock calls this first: a reload does not wait for the lock.
#[cfg(feature = "llvm")]
pub(crate) fn take_reloaded_module(ctx: &TieredSharedCtx, state: &mut LlvmState) {
    if !ctx
        .llvm_stale
        .swap(false, std::sync::atomic::Ordering::AcqRel)
    {
        return;
    }
    let Some(seed) = ctx
        .llvm_seed
        .lock()
        .expect("llvm_seed mutex poisoned")
        .clone()
    else {
        return;
    };
    // A build still running is left to finish on its own thread and its
    // module is leaked, like a replaced one: old code may be on a stack.
    *state = LlvmState::Deferred(seed.clone());
}

impl TieredSharedCtx {
    /// The program the brokers lower from, as of now. A caller that lowers
    /// holds this Arc for the whole compile, so a reload in the middle swaps
    /// the context's copy and not the one being read.
    pub(crate) fn bytecode(&self) -> Arc<DecodedBytecode> {
        Arc::clone(&self.bytecode.lock().expect("bytecode mutex poisoned"))
    }

    /// The globals count and the C types as of the last reload.
    pub(crate) fn tables(&self) -> Arc<RuntimeTables> {
        Arc::clone(&self.tables.lock().expect("tables mutex poisoned"))
    }

    pub(crate) fn reload_generation(&self) -> u64 {
        self.reload_generation
            .load(std::sync::atomic::Ordering::Acquire)
    }

    /// Point the tiers at a reloaded program.
    ///
    /// Called with the top tier's lock held by the caller, which is what
    /// orders this against a compile in flight: that compile installed its
    /// body before the reload patched the function table, and the next one
    /// lowers from `new_bytecode`. The LLVM module is rebuilt from the new
    /// program; the old one is leaked, since its code may still be on a
    /// stack. Every memo keyed by findex is dropped, because a findex may
    /// name a different function now.
    #[cfg_attr(not(feature = "llvm"), allow(unused_variables))]
    pub(crate) fn reload(
        &self,
        llvm: Option<&mut LlvmState>,
        new_bytecode: Arc<DecodedBytecode>,
        shared: &ash_core::runtime_handles::SharedRuntimeHandles,
    ) {
        *self.tables.lock().expect("tables mutex poisoned") = RuntimeTables::of(shared);
        #[cfg(feature = "llvm")]
        if let Some(seed) = self
            .llvm_seed
            .lock()
            .expect("llvm_seed mutex poisoned")
            .as_mut()
        {
            seed.shared = shared.clone();
        }
        let old_bytecode = std::mem::replace(
            &mut *self.bytecode.lock().expect("bytecode mutex poisoned"),
            Arc::clone(&new_bytecode),
        );
        // The middle tier keeps a raw pointer into the program it was built
        // from, so that program is kept alive with it; both are leaked.
        std::mem::forget(old_bytecode);
        if let Some(tier) = self
            .cranelift
            .lock()
            .expect("cranelift mutex poisoned")
            .take()
            .flatten()
        {
            std::mem::forget(tier);
        }
        self.reload_generation
            .fetch_add(1, std::sync::atomic::Ordering::AcqRel);
        // A reload can add functions, whose slots are in `functions_ptrs`.
        let top = new_bytecode
            .functions
            .iter()
            .map(|f| f.findex)
            .chain(new_bytecode.natives.iter().map(|n| n.findex))
            .max()
            .map_or(0, |max| max as usize + 1);
        self.max_findex
            .fetch_max(top, std::sync::atomic::Ordering::AcqRel);
        // The module is rebuilt from the new program, by whoever next holds
        // the lock; now, when this caller holds it. A compile holding it
        // finishes on the old module, and `tiered_compile_tier` discards
        // what it built.
        #[cfg(feature = "llvm")]
        {
            self.llvm_stale
                .store(true, std::sync::atomic::Ordering::Release);
            if let Some(state) = llvm {
                take_reloaded_module(self, state);
            }
        }
        for set in [&self.llvm_done, &self.llvm_failed] {
            set.lock().expect("tier memo poisoned").clear();
        }
        self.hot_loop_pcs
            .lock()
            .expect("hot_loop_pcs mutex poisoned")
            .clear();
        self.live_frame
            .lock()
            .expect("live_frame mutex poisoned")
            .clear();
        self.called_from_loop
            .lock()
            .expect("called_from_loop mutex poisoned")
            .clear();
        self.handoff.clear();
        self.pending_osr
            .lock()
            .expect("pending_osr mutex poisoned")
            .clear();
        self.osr_image_regs
            .lock()
            .expect("osr_image_regs mutex poisoned")
            .clear();
        self.uniform_entries
            .lock()
            .expect("uniform_entries mutex poisoned")
            .clear();
        self.worker_beads
            .lock()
            .expect("worker_beads mutex poisoned")
            .clear();
        self.hot_bounds
            .lock()
            .expect("hot_bounds mutex poisoned")
            .clear();
        self.loops_proposed
            .lock()
            .expect("loops_proposed mutex poisoned")
            .clear();
        // The closures a body hands to native code were scanned in the bodies
        // before the reload.
        self.worker_closure_deps
            .lock()
            .expect("worker closure dependency mutex poisoned")
            .clear();
        self.worker_closure_deps_changed.notify_all();
        *self
            .vtable_slots
            .lock()
            .expect("vtable_slots mutex poisoned") = None;
        forget_refusals();
    }
}

/// Raw pointer to the JIT module pre-warmed on the main thread, handed off to
/// beadie's broker threads. `Send` is sound the same way `SharedRuntimeHandles`
/// is: the main thread never touches the module again, and every consumer goes
/// through `TieredSharedCtx::llvm`.
#[cfg(feature = "llvm")]
pub(crate) struct PrewarmedJit(pub(crate) *mut ManuallyDrop<JITModule<'static>>);
#[cfg(feature = "llvm")]
unsafe impl Send for PrewarmedJit {}

/// Tiered promotion state built on beadie's `TieredAdapter`.
///
/// One `TieredBound` per tierable findex (registered lazily on first call);
/// beadie owns the hotness tick, the per-tier promotion CAS, and one
/// background compile thread per tier. The interpreter keeps only marshaling
/// metadata and stats.
pub(crate) struct TieredRuntime {
    pub(crate) config: TieredConfig,
    pub(crate) adapter: Arc<TieredAdapter>,
    /// findex-indexed bounds. `None` = gate not yet run, or untierable.
    pub(crate) beads: Vec<Option<TieredBound>>,
    /// findex-indexed: whether the one-time registration gate has run.
    pub(crate) gate_checked: Vec<bool>,
    /// findex-indexed cache of marshaling metadata for compiled functions.
    pub(crate) entries: Vec<Option<CompiledFunctionEntry>>,
    /// findex-indexed marshaling signature, derived from the bytecode and
    /// therefore identical for every tier.
    pub(crate) sigs: Vec<Option<CallSignature>>,
    /// Interpreted calls per findex: entries, not back-edge ticks. What a
    /// promote consults to tell a function called once from one called in
    /// a loop, which the bead's count (ticks included) cannot.
    pub(crate) calls: Vec<u32>,
    /// `calls` as of each function's first compiled dispatch.
    pub(crate) ledger: CallLedger,
    pub(crate) shared_ctx: Arc<TieredSharedCtx>,
    /// Interp-side counters; broker-side counters live in `shared_ctx`.
    pub(crate) stats: TieredStats,
    /// Builds late Cranelift OSR entries off the interpreter thread; started
    /// by the first header that needs one.
    pub(crate) late_entries: Option<LateEntryWorker>,
}

/// Whether anything is waiting for LLVM code for `findex`.
///
/// Three shapes of one question -- is there a live frame with work left that
/// this code could land in?
///
/// * a hot loop the interpreter probed, which is also what OSR needs to carry
///   a running frame across into the new code;
/// * a live frame of the callee directly beneath the call, which is the same
///   fact for a function with no loop header. fib is nothing but this shape;
/// * a call from a frame already deep in a loop of its own, which is the only
///   shape a leaf can have. `step` in bench_method_call has no loop and no
///   recursion, and is called 100M times from one frame.
///
/// The third is not a refinement of the first two but the load-bearing one:
/// every signal here is read from the interpreter, and the interpreter stops
/// seeing a function the moment its CALLER is compiled. A leaf's whole
/// observable life is the window before that.
///
/// Deliberately NOT a count, a rate or an elapsed time. Rate does not separate
/// them -- deltablue's wasted promotion runs at 585 calls/ms against
/// binary_trees' useful 387/ms -- and elapsed time does not either, since fib
/// asks at 1.7ms and is right to.
#[cfg(feature = "llvm")]
pub(crate) fn llvm_demand(ctx: &Arc<TieredSharedCtx>, findex: usize) -> bool {
    if ctx
        .hot_loop_pcs
        .lock()
        .expect("hot_loop_pcs mutex poisoned")
        .contains_key(&findex)
    {
        return true;
    }
    if ctx
        .live_frame
        .lock()
        .expect("live_frame mutex poisoned")
        .contains(&findex)
    {
        return true;
    }
    ctx.called_from_loop
        .lock()
        .expect("called_from_loop mutex poisoned")
        .contains(&findex)
}

/// Whether `findex` has been seen called from a loop or beneath a frame of
/// its own: a function that will be entered again, whatever `calls` says.
#[cfg(feature = "llvm")]
fn entered_again(ctx: &TieredSharedCtx, findex: usize) -> bool {
    ctx.live_frame
        .lock()
        .expect("live_frame mutex poisoned")
        .contains(&findex)
        || ctx
            .called_from_loop
            .lock()
            .expect("called_from_loop mutex poisoned")
            .contains(&findex)
}

/// Whether a function's re-tier exits are limited to the ones a new call can reach.
///
/// A function entered once is a loop owner: the frame running now is in an OSR entry, and that
/// frame is the one an exit serves, so every exit is built. One entered again has had its
/// whole-function body installed, and a header that body does not poll (a nested loop) is
/// reachable only from an OSR entry that no later call enters, so the exit is not built.
/// `ASH_RETIER_EXITS=all` builds every exit; safe to run with.
#[cfg(feature = "llvm")]
fn exits_reachable_only(calls: u32) -> bool {
    static ALL: OnceLock<bool> = OnceLock::new();
    calls > 1 && !*ALL.get_or_init(|| std::env::var("ASH_RETIER_EXITS").is_ok_and(|v| v == "all"))
}

/// Whether more than one call site in the program names `findex`: a function
/// that can be entered again after its first activation, even when nothing has
/// yet been seen to enter it twice. The counts are taken once, from the
/// bytecode the program started with.
#[cfg(feature = "llvm")]
fn named_by_several_call_sites(ctx: &TieredSharedCtx, findex: usize) -> bool {
    static SITES: OnceLock<HashMap<usize, u32>> = OnceLock::new();
    SITES
        .get_or_init(|| {
            let bytecode = ctx
                .bytecode
                .lock()
                .expect("bytecode mutex poisoned")
                .clone();
            bytecode.static_call_sites()
        })
        .get(&findex)
        .is_some_and(|&n| n > 1)
}

/// Findexes the AIR ceiling turned down, so the decision is made once.
///
/// Deliberately separate from `llvm_failed`: that set means "a compile was
/// attempted and declined", and conflating the two let a compile failure
/// suppress the demand accounting for a function the gate had nothing to say
/// about.
static GATE_REJECTED: Mutex<Option<HashSet<usize>>> = Mutex::new(None);

/// Findexes the Cranelift tier has refused, so the refusal is asked once.
///
/// Tier-specific on purpose: the LLVM tier lowers through a different path
/// and legitimately takes functions this one declines, so a tier-0 refusal
/// must not stand in its way -- only in the way of asking tier 0 again.
static TIER0_REFUSED: OnceLock<Mutex<std::collections::HashSet<usize>>> = OnceLock::new();

fn tier0_refused(findex: usize) -> bool {
    TIER0_REFUSED
        .get_or_init(|| Mutex::new(std::collections::HashSet::new()))
        .lock()
        .expect("tier0 refusal set poisoned")
        .contains(&findex)
}

fn remember_tier0_refusal(findex: usize) {
    TIER0_REFUSED
        .get_or_init(|| Mutex::new(std::collections::HashSet::new()))
        .lock()
        .expect("tier0 refusal set poisoned")
        .insert(findex);
}

/// Drop every remembered refusal: after a reload the same findex may be a
/// different function, and the answer it got no longer applies.
fn forget_refusals() {
    if let Some(set) = TIER0_REFUSED.get() {
        set.lock().expect("tier0 refusal set poisoned").clear();
    }
    if let Ok(mut g) = GATE_REJECTED.lock() {
        *g = None;
    }
}

/// Findexes named in `ASH_LLVM_SKIP_FINDEXES` (comma separated). They stay at
/// the Cranelift tier, to find which LLVM body is the slow one; safe at any
/// value, and ignored outside the Auto ladder.
fn llvm_skipped_by_env(findex: usize) -> bool {
    static SKIP: OnceLock<Vec<usize>> = OnceLock::new();
    SKIP.get_or_init(|| {
        std::env::var("ASH_LLVM_SKIP_FINDEXES")
            .map(|v| v.split(',').filter_map(|s| s.trim().parse().ok()).collect())
            .unwrap_or_default()
    })
    .contains(&findex)
}

fn gate_rejected(findex: usize) -> bool {
    GATE_REJECTED
        .lock()
        .ok()
        .and_then(|g| g.as_ref().map(|s| s.contains(&findex)))
        .unwrap_or(false)
}

fn remember_gate_rejection(findex: usize) {
    if let Ok(mut g) = GATE_REJECTED.lock() {
        g.get_or_insert_with(HashSet::new).insert(findex);
    }
}

/// Calls a promoted function had received when its code was installed.
///
/// The promotion is asynchronous: the compile runs on another thread while
/// the program keeps going, so code can land after the function has stopped
/// being called. Then the compile was paid for and never used -- and on a
/// short program that is most of what the tier does. Comparing this against
/// the count at exit says which promotions repaid themselves, which is the
/// half of the promotion decision the AIR ceiling cannot see: the ceiling
/// bounds what LLVM COULD win, this says whether there was any run left to
/// win it in.
static INSTALL_CALLS: Mutex<Option<HashMap<usize, u64>>> = Mutex::new(None);

fn record_install_calls(findex: usize, calls: u64) {
    if let Ok(mut g) = INSTALL_CALLS.lock() {
        g.get_or_insert_with(HashMap::new)
            .entry(findex)
            .or_insert(calls);
    }
}

/// Snapshot for the end-of-run report: findex -> calls when installed.
pub fn install_call_counts() -> Vec<(usize, u64)> {
    let Ok(g) = INSTALL_CALLS.lock() else {
        return Vec::new();
    };
    let Some(m) = g.as_ref() else {
        return Vec::new();
    };
    let mut v: Vec<_> = m.iter().map(|(k, c)| (*k, *c)).collect();
    v.sort_unstable();
    v
}

/// Why the optimising tier turned a function down, tallied by reason.
///
/// `failed=24488` was the whole story a run told about deltablue, and a count
/// that large is not 24488 different problems -- it was a handful of findexes
/// re-proposed until the program ended. A reason with a count beside it says
/// which, and whether the tier is refusing one pathological body or the same
/// body ten thousand times. Verifier failures already reach stderr through
/// LLVM's own printer, but without a findex attached, so they are hard to tie
/// to anything.
/// Per reason: how many declines, and which findexes.
type DeclineTally = HashMap<String, (u64, HashSet<usize>)>;
static DECLINES: Mutex<Option<DeclineTally>> = Mutex::new(None);

fn record_decline(findex: usize, reason: &str) {
    // The head of the message is the shape; the tail is usually a symbol list
    // or an address that would make every entry unique and the tally useless.
    let key: String = reason
        .split(&[':', '('][..])
        .next()
        .unwrap_or(reason)
        .trim()
        .to_string();
    let mut guard = match DECLINES.lock() {
        Ok(g) => g,
        Err(_) => return,
    };
    let map = guard.get_or_insert_with(HashMap::new);
    let e = map.entry(key).or_insert((0, HashSet::new()));
    e.0 += 1;
    e.1.insert(findex);
}

/// Render the decline tally, most frequent first. `None` when nothing declined.
pub fn decline_report() -> Option<String> {
    let guard = DECLINES.lock().ok()?;
    let map = guard.as_ref()?;
    if map.is_empty() {
        return None;
    }
    let mut rows: Vec<_> = map.iter().collect();
    rows.sort_by_key(|(_, (n, _))| std::cmp::Reverse(*n));
    let mut out = String::from("[tiered] declines by reason:\n");
    for (reason, (n, fns)) in rows.iter().take(8) {
        let mut ids: Vec<_> = fns.iter().copied().collect();
        ids.sort_unstable();
        let shown: Vec<String> = ids.iter().take(6).map(|f| f.to_string()).collect();
        out.push_str(&format!(
            "[tiered]   {n:>7} x  {reason}  ({} findex: {}{})\n",
            ids.len(),
            shown.join(","),
            if ids.len() > 6 { ", ..." } else { "" }
        ));
    }
    Some(out)
}

/// This thread's OS id, for the tier log below.
///
/// `pthread_self` has no Windows counterpart, and the id is only ever read by
/// a human comparing two log lines, so the platform's own notion of a thread
/// id is answer enough on either side.
fn current_thread_id() -> usize {
    #[cfg(unix)]
    {
        unsafe { libc::pthread_self() as usize }
    }
    #[cfg(windows)]
    {
        unsafe { windows_sys::Win32::System::Threading::GetCurrentThreadId() as usize }
    }
}

/// Dispatch one compile job to the backend that owns `tier`.
///
/// Tier 0 in `Auto` mode tries Cranelift first and falls back to LLVM: a
/// Cranelift decline must never leave the bead with null code, because
/// beadie's primary broker treats a null tier-0 result as a permanent
/// invalidation and the function would then never reach the LLVM tier either.
/// Compile `findex` at `tier`.
///
/// Every caller runs this on whichever thread demanded the code, which is
/// regularly a fiber worker, and a compile takes long enough to be the reason
/// a collection waits -- one measured world stop spent 352ms on a worker that
/// reached no safepoint in that window. So the whole compile is declared
/// blocking: it touches no GC object, and `hl_blocking` publishes the thread's
/// stack pointer and callee-saved registers before returning, leaving the
/// stack conservatively scannable while the collector runs alongside. On a
/// thread that is not a registered mutator the primitive is a no-op.
pub(crate) fn tiered_compile_tier(
    ctx: &Arc<TieredSharedCtx>,
    tier: usize,
    findex: usize,
    bead: &Arc<Bead>,
    may_block: bool,
    calls: u32,
) -> *mut () {
    // SAFETY: the primitive only touches this thread's own mutator record.
    unsafe { ash_core::hl_bindings::hl_blocking(true) };
    let began = std::time::Instant::now();
    let generation = ctx.reload_generation();
    let mut code = tiered_compile_tier_inner(ctx, tier, findex, bead, may_block, calls);
    let took = began.elapsed();
    unsafe { ash_core::hl_bindings::hl_blocking(false) };
    // Lowered from a program that has since been reloaded: the reload has
    // already patched the table over whatever this installed, and the bead
    // must not learn an address for the old body.
    if !code.is_null() && ctx.reload_generation() != generation {
        if ctx.tier_log {
            eprintln!("[tier] discard findex={findex} tier={tier} reason=reloaded");
        }
        // A compile the reload's lock did not order, which published the
        // old body after the reload put the slot back on the interpreter,
        // puts it back again.
        if ctx.arrays.functions_ptrs != 0
            && findex < ctx.max_findex.load(std::sync::atomic::Ordering::Acquire)
        {
            let slot = unsafe {
                &*(ctx.arrays.functions_ptrs as *const std::sync::atomic::AtomicPtr<c_void>)
                    .add(findex)
            };
            let sentinel = (findex + 1) as *mut c_void;
            if slot
                .compare_exchange(
                    code.cast(),
                    sentinel,
                    std::sync::atomic::Ordering::AcqRel,
                    std::sync::atomic::Ordering::Acquire,
                )
                .is_ok()
            {
                patch_vtable_slots(ctx, findex, sentinel);
            }
        }
        code = std::ptr::null_mut();
    }
    // The loop's calls get the chance the loop just had.
    #[cfg(feature = "llvm")]
    if tier == 1 && !code.is_null() {
        loop_callees::propose(ctx, findex);
    }
    if took.as_millis() >= 20 && (ctx.tier_log || env_flag!("ASH_TIER_LOG")) {
        // Name as well as id: a bare pthread_self cannot be read as "this ran
        // on the frame loop" without guessing, and a tier-1 compile landing on
        // the calling thread rather than a broker is exactly the thing worth
        // knowing. Note the name is a FALLBACK -- an unnamed thread also reads
        // as "main" -- so the id stays alongside it.
        eprintln!(
            "[tier] compile findex={findex} tier={tier} took {:.1}ms on {} ({:#x})",
            took.as_secs_f64() * 1e3,
            std::thread::current().name().unwrap_or("main"),
            current_thread_id()
        );
    }
    code
}

#[cfg_attr(not(feature = "llvm"), allow(unused_variables))]
fn tiered_compile_tier_inner(
    ctx: &Arc<TieredSharedCtx>,
    tier: usize,
    findex: usize,
    bead: &Arc<Bead>,
    may_block: bool,
    calls: u32,
) -> *mut () {
    use std::sync::atomic::Ordering;
    #[cfg(feature = "llvm")]
    start_deferred_llvm(ctx);
    // Whoever compiled it first publishes through `functions_ptrs`, and that
    // slot is the one piece of state both compile paths can see. The beads
    // cannot see each other: the interpreter ticks the bead in
    // `TieredRuntime::beads`, the broker keeps its own in `worker_beads`
    // because the interpreter's Vec is not in the shared context, and
    // beadie's guard is per bead. So each decided independently that the
    // function needed compiling -- deltablue built 52 bodies for 45 distinct
    // (function, tier) pairs, main and beadie-broker each producing one.
    if tier == 0 && ctx.arrays.functions_ptrs != 0 {
        let installed = unsafe { *(ctx.arrays.functions_ptrs as *const *mut c_void).add(findex) };
        if installed as usize >= ash_core::stub_bridge::STUB_SENTINEL_LIMIT as usize {
            return installed.cast::<()>();
        }
    }
    // A refusal is an answer, and the same question gets the same answer.
    // Nothing remembered a tier-0 refusal, so a function reached through the
    // stub bridge -- called from compiled code, not yet compiled itself -- was
    // lowered again on EVERY call: the whole AIR pipeline and the Cranelift
    // backend, to fail the same way, 313,568 log lines in about two minutes,
    // with the LLVM tier retrying alongside. The game froze with its audio
    // still playing. The LLVM path already remembers its gate rejections;
    // tier 0 now remembers its own.
    if tier == 0 && tier0_refused(findex) {
        return std::ptr::null_mut();
    }
    // What could LLVM win here, before paying a compile to find out? The
    // call count says the function is hot; it says nothing about whether the
    // top tier can beat the one below. A body with no loop and nothing but a
    // call has no headroom at either tier -- a game spent 60s promoting
    // `GetGlobal; Call; Ret`. Skipped when the ladder has no lower rung to
    // fall back on, since interpreting it is worse than compiling it badly.
    // Only where declining is survivable. `compiled_only` has no interpreter
    // behind it -- every function MUST compile there, and returning null is
    // reported as "JIT tier 0 failed to compile findex N" and kills the run,
    // which is what the first cut of this gate did to every test in
    // `--mode jit`.
    // The Auto ladder's TOP rung only. In Auto mode tier 0 is Cranelift, so
    // `tier > 0 || mode == Auto` gated Cranelift too -- functions AIR said had
    // no LLVM headroom were denied the middle tier as well and stayed
    // interpreted, which cost deltablue's hybrid-auto row 62.5ms -> 441.4ms.
    // The question here is "does this deserve the TOP tier", never "does this
    // deserve to be compiled".
    if !ctx.compiled_only && tier > 0 && ctx.mode == TierMode::Auto {
        // Its OWN memo, not `llvm_failed`. Keying this on the compile-failure
        // set meant any function that had ever failed a compile was swallowed
        // here, before the demand check -- which silently removed the
        // `defer ... no-demand` accounting and changed which functions could
        // ever reach the tier. A gate rejection and a compile failure are
        // different facts. One lookup per proposal either way: a broker
        // re-proposed deltablue's 21 gated functions 1051664 times, so the
        // decision has to be remembered, just not there.
        if gate_rejected(findex) {
            return std::ptr::null_mut();
        }
        if llvm_skipped_by_env(findex) {
            remember_gate_rejection(findex);
            record_decline(findex, "skipped by ASH_LLVM_SKIP_FINDEXES");
            if ctx.tier_log {
                eprintln!("[tier] skip findex={findex} tier=llvm reason=env");
            }
            return std::ptr::null_mut();
        }
        #[cfg(feature = "llvm")]
        if ash_core::llvm::air::promotion_gate_enabled()
            && let bc = ctx.bytecode()
            && let Some(raw) = bc.functions.iter().find(|f| f.findex as usize == findex)
            && ash_core::llvm::air::llvm_ceiling(&bc, raw) == ash_core::llvm::air::LlvmCeiling::None
        {
            remember_gate_rejection(findex);
            record_decline(findex, "no LLVM headroom (gate)");
            if ctx.tier_log {
                eprintln!("[tier] skip findex={findex} tier=llvm reason=no-headroom");
            }
            return std::ptr::null_mut();
        }
    }
    ctx.attempted.fetch_add(1, Ordering::Relaxed);
    if env_flag!("ASH_TIER1_PROBE") {
        static T0: std::sync::OnceLock<std::time::Instant> = std::sync::OnceLock::new();
        let t0 = *T0.get_or_init(std::time::Instant::now);
        eprintln!(
            "[probe] tier={tier} findex={findex} calls={} at={:.1}ms",
            bead.invocation_count(),
            t0.elapsed().as_secs_f64() * 1e3
        );
    }
    let code = match (ctx.mode, tier) {
        (TierMode::Cranelift, 0) => {
            let cl = compile_with_cranelift(ctx, findex, bead);
            // Cranelift cannot embed `$asm` bytes; LLVM can, and the function
            // has no interpreter form to fall back on.
            #[cfg(feature = "llvm")]
            if cl.is_null() && has_asm(ctx, findex) {
                return compile_with_llvm(ctx, 0, findex, true, Some(bead), calls);
            }
            cl
        }
        #[cfg(feature = "llvm")]
        (TierMode::Llvm, 0) => {
            // Same memo the Auto tier-1 arm keeps, and for the same reason:
            // the compile that declined once declines the same way every
            // time. Only that arm consulted it, so with the ladder pinned to
            // this rung a declining findex was recompiled on every proposal
            // -- deltablue attempted 24514 promotions and failed 24488 of
            // them, against 49 attempts and no failures on Cranelift, and the
            // retries were most of a 1777ms wall time whose compiled code runs
            // for a fraction of it.
            if ctx
                .llvm_failed
                .lock()
                .expect("llvm_failed mutex poisoned")
                .contains(&findex)
            {
                return std::ptr::null_mut();
            }
            compile_with_llvm(ctx, 0, findex, may_block, Some(bead), calls)
        }
        #[cfg(feature = "llvm")]
        (TierMode::Auto, 0) => {
            let cl = compile_with_cranelift(ctx, findex, bead);
            if cl.is_null() {
                let wait = may_block || has_asm(ctx, findex);
                compile_with_llvm(ctx, 0, findex, wait, Some(bead), calls)
            } else {
                cl
            }
        }
        #[cfg(not(feature = "llvm"))]
        (TierMode::Auto, 0) => compile_with_cranelift(ctx, findex, bead),
        #[cfg(feature = "llvm")]
        (TierMode::Auto, 1) => {
            if ctx
                .llvm_failed
                .lock()
                .expect("llvm_failed mutex poisoned")
                .contains(&findex)
            {
                // Already failed once; the same compile at the same findex
                // fails the same way, so beadie's re-proposals get their
                // answer without the compile.
                return std::ptr::null_mut();
            }
            if ctx
                .llvm_done
                .lock()
                .expect("llvm_done mutex poisoned")
                .contains(&findex)
            {
                // Already LLVM code — nothing to upgrade to. A null here is
                // harmless: the promotion broker keeps the current tier.
                return std::ptr::null_mut();
            }
            // The counter proposes; demand disposes.
            //
            // An invocation count says how much this function HAS run, which
            // is not the question -- an LLVM compile only repays out of what
            // is LEFT. Demand is a frame that is still going: this function's
            // own loop, its own re-entry, or a caller's loop it is called
            // from. Across deltablue, binary_trees and nbody, eight of ten
            // LLVM compiles went to a function with no hot loop at all --
            // deltablue's four promoted and its seven looping being disjoint
            // sets -- and its broker thread was 35.7% of the CPU for a program
            // that ends in 73ms.
            //
            // The gate abstains where its evidence does not exist. The SSA
            // dispatcher has no pcs, offers no OSR entry, and sees a coarser
            // view of a frame's progress than the opcode loop; refusing on
            // that view starved deltablue of the two promotions it makes at
            // 8ms and 15ms and took the run from 94ms to 400ms. A signal that
            // cannot be read must not be treated as a signal that is absent.
            if ctx.compiled_only || crate::ssa::enabled() {
                return compile_with_llvm(ctx, 1, findex, may_block, Some(bead), calls);
            }
            // Refusing leaves the bead on Cranelift and is a postponement,
            // not a veto: beadie lowers the tier-1 queued flag when a compile
            // returns no code and re-proposes at doubled invocation counts,
            // so a refusal costs O(log calls) re-asks and a function whose
            // demand arrives later is compiled at the first horizon after it
            // does. The window is still bounded by observability -- every
            // signal above is read from the interpreter, and a function whose
            // callers have all compiled stops ticking, at which point no
            // re-proposal fires and none could be answered.
            if !llvm_demand(ctx, findex) {
                if ctx.tier_log {
                    eprintln!("[tier] defer findex={findex} tier=llvm reason=no-demand");
                }
                return std::ptr::null_mut();
            }
            compile_with_llvm(ctx, 1, findex, may_block, Some(bead), calls)
        }
        _ => {
            // Not a rung this mode has. With the ladder pinned there is only
            // tier 0, but the broker proposes tier 1 anyway, and counting
            // those as failures made the summary report 24488 of them on
            // deltablue where exactly 13 compiles declined -- 99.8% noise, in
            // the one number that says whether the tier is working. Return
            // without counting: no compile was attempted, so nothing failed.
            return std::ptr::null_mut();
        }
    };
    // `failed` is incremented where a compile actually declines, beside
    // `record_decline`, NOT here. A null return also means "not now": the
    // module lock was held, or a compile for this findex was already in
    // flight, or the bead was retired. Counting those made deltablue report
    // 16633 failures against 13 real declines, and the number moved with how
    // often the broker proposed rather than with anything going wrong -- so
    // the one metric that says whether the tier works was reporting
    // contention.
    code
}

/// Whether the function holds HashLink `$asm` machine code.
#[cfg(feature = "llvm")]
fn has_asm(ctx: &Arc<TieredSharedCtx>, findex: usize) -> bool {
    let bc = ctx.bytecode();
    bc.functions
        .iter()
        .find(|f| f.findex as usize == findex)
        .is_some_and(|f| f.shape(&bc.types).has_asm)
}

/// Cranelift middle tier. Returns null when the function is outside the
/// lowerable subset or lowering declines — the caller falls back to LLVM.
pub(crate) fn compile_with_cranelift(
    ctx: &Arc<TieredSharedCtx>,
    findex: usize,
    bead: &Arc<Bead>,
) -> *mut () {
    use std::sync::atomic::Ordering;
    let bytecode = ctx.bytecode();

    // Cheap static pre-flight before paying for a lowering attempt.
    let Some(func) = bytecode
        .functions
        .iter()
        .find(|f| f.findex as usize == findex)
    else {
        return std::ptr::null_mut();
    };
    // Signature checks only. The opcode gate cannot be the screen here any
    // more: this tier has two lowering paths, and the AIR one accepts
    // instructions the opcode subset refuses (address-taken registers, for
    // one). Screening on the opcode subset would refuse those before either
    // path was asked. What each path can take is decided by that path, in
    // `cranelift::air::lower_best`; a function both decline still reaches the
    // LLVM tier, because a declining Cranelift compile returns an error and
    // this returns null on it.
    if let Some(reason) = ash_core::cranelift::signature_reject_reason(&bytecode, func) {
        if ctx.tier_log {
            eprintln!("[tier] decline findex={findex} tier=cranelift reason={reason}");
        }
        return std::ptr::null_mut();
    }

    let tier = {
        let mut slot = ctx.cranelift.lock().expect("cranelift mutex poisoned");
        if slot.is_none() {
            let built = (|| -> Result<Arc<CraneliftTier>> {
                let t0 = std::time::Instant::now();
                let backend = ash_core::cranelift::AshCraneliftBackend::new()?;
                // SAFETY: `bytecode` is the process-lifetime decoded bytecode
                // published by `enable_tiered`; the arrays are the shared
                // runtime tables that outlive every tier.
                let tables = ctx.tables();
                let mut cl_ctx = unsafe {
                    ash_core::cranelift::CraneliftTierContext::new(
                        &backend,
                        &bytecode,
                        ctx.arrays.globals_data as *mut c_void as *mut *mut c_void,
                        tables.nglobals,
                        ctx.arrays.functions_ptrs as *mut c_void as *mut *mut c_void,
                        ctx.max_findex.load(Ordering::Acquire),
                        &tables.c_types,
                    )?
                };
                // `ASH_TIER_NO_JIT_LOOPS=1` leaves `--mode jit` without the hook. Safe to run with.
                let jit_loops = !(ctx.compiled_only && env_flag!("ASH_TIER_NO_JIT_LOOPS"));
                if ctx.mode == TierMode::Auto && jit_loops {
                    // Weak, so the leaked word never keeps the context alive.
                    let weak = Arc::downgrade(ctx);
                    cl_ctx.set_loop_hot(
                        loops_hot,
                        std::sync::Weak::into_raw(weak) as usize,
                        ctx.loop_threshold,
                    );
                }
                if ctx.log_promotions {
                    eprintln!(
                        "[tiered] cranelift backend ready in {:.1}ms ({} native symbols registered)",
                        t0.elapsed().as_secs_f64() * 1e3,
                        backend.registered_symbols()
                    );
                }
                Ok(Arc::new(CraneliftTier {
                    backend,
                    ctx: cl_ctx,
                }))
            })();
            *slot = Some(match built {
                Ok(t) => Some(t),
                Err(e) => {
                    eprintln!("[tiered] cranelift tier unavailable: {e:#}");
                    None
                }
            });
        }
        match slot.as_ref().and_then(|o| o.as_ref()) {
            Some(t) => Arc::clone(t),
            None => return std::ptr::null_mut(),
        }
    };

    let t0 = std::time::Instant::now();
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        tier.backend.compile_findex(bead, &tier.ctx, findex)
    }));
    match result {
        Ok(Ok((addr, mut meta))) => {
            ctx.cranelift_promotions.fetch_add(1, Ordering::Relaxed);
            // A signature wider than the interpreter's fixed-arity ladder gets
            // a second, uniform-ABI entry compiled for it. Cranelift knows the
            // arity here, so it can emit the call the bridge cannot express.
            if meta.arg_kinds.len() > 8 {
                match ash_core::cranelift::codegen::compile_uniform_entry(
                    &tier.backend,
                    &tier.ctx,
                    bead,
                    findex,
                    addr,
                ) {
                    Ok(uniform) => {
                        ctx.uniform_entries
                            .lock()
                            .expect("uniform_entries mutex poisoned")
                            .insert(findex, uniform);
                        if ctx.tier_log {
                            eprintln!(
                                "[tier] uniform entry findex={findex} nargs={} addr={uniform:#x}",
                                meta.arg_kinds.len()
                            );
                        }
                    }
                    // Without one the bridge cannot call this function at all,
                    // so say why rather than failing later as an arity refusal.
                    Err(e) => eprintln!(
                        "[tiered] uniform entry declined findex={findex} nargs={}: {e:#}",
                        meta.arg_kinds.len()
                    ),
                }
            }
            ash_core::profile::register_jit_code(
                findex as u32,
                ash_core::profile::Tier::Cranelift,
                addr,
            );
            // After registration, which is what the map attaches to.
            ash_core::jit_map::set_positions(addr, std::mem::take(&mut meta.positions));
            if ctx.tier_log {
                eprintln!(
                    "[tier] install findex={findex} name={} tier=cranelift addr={addr:#x} ops={} in {:.2}ms on {} t={:.1}ms",
                    ash_core::profile::static_name(findex as u32).unwrap_or("?"),
                    meta.num_ops,
                    t0.elapsed().as_secs_f64() * 1e3,
                    std::thread::current().name().unwrap_or("main"),
                    ash_core::profile::run_elapsed_ms(),
                );
            }
            // Publish through `functions_ptrs` too. The LLVM tier always did
            // (inside `install_function_address`); Cranelift installs never
            // wrote the slot, so even a DIRECT call from compiled code to a
            // Cranelift-compiled callee took the stub bridge through the
            // interpreter. The entry ABI mirrors `create_function_type`, so
            // the slot is callable by the same transmuted pointer either
            // tier would install.
            if ctx.arrays.functions_ptrs != 0 && findex < ctx.max_findex.load(Ordering::Acquire) {
                unsafe {
                    let ptrs = ctx.arrays.functions_ptrs as *mut *mut c_void;
                    *ptrs.add(findex) = addr as *mut c_void;
                }
            }
            patch_vtable_slots(ctx, findex, addr as *mut c_void);
            // The ordinary hybrid path learns OSR sites from interpreted
            // back-edges. Compiled-only JIT never has those frames, so use
            // the re-tier polls the AIR V2 Cranelift lowering placed in this
            // function. LLVM will compile matching entries and publish them
            // into these slots while the baseline keeps running.
            if ctx.compiled_only {
                let sites = ash_core::cranelift::retier_sites(
                    findex,
                    tier.ctx.program_id(),
                );
                if !sites.is_empty() {
                    ctx.hot_loop_pcs
                        .lock()
                        .expect("hot_loop_pcs mutex poisoned")
                        .insert(findex, sites);
                }
            }
            // The re-tier exits a running frame climbs out through. The
            // ladder produces the LLVM code they point at; this only carves
            // the doors.
            if !ctx.compiled_only {
                let _staged = produce_cranelift_osr_entries(ctx, &tier, bead, findex);
            }
            addr as *mut ()
        }
        Ok(Err(e)) => {
            // Declines are routine and stay quiet; invalid IR is a compiler
            // bug and never is. (backend.rs already printed the detail; this
            // is the findex-level trail in case that print is ever gated.)
            let msg = format!("{e:#}");
            if ctx.tier_log || msg.contains("Verifier") || msg.contains("Regalloc") {
                eprintln!("[tier] decline findex={findex} tier=cranelift reason={msg}");
            }
            remember_tier0_refusal(findex);
            std::ptr::null_mut()
        }
        Err(_) => {
            eprintln!("[tier] cranelift lowering panicked for findex={findex}");
            remember_tier0_refusal(findex);
            std::ptr::null_mut()
        }
    }
}

/// Called from Cranelift loops once a function's loops have run
/// `loop_threshold` iterations: compiled callers do not tick the callee, so
/// this is how a function that is called seldom and loops long reaches the
/// top tier. `arg` is a leaked `Weak<TieredSharedCtx>`.
unsafe extern "C" fn loops_hot(arg: usize, findex: usize) {
    let weak = std::mem::ManuallyDrop::new(unsafe {
        std::sync::Weak::from_raw(arg as *const TieredSharedCtx)
    });
    let Some(ctx) = weak.upgrade() else {
        return;
    };
    if ctx
        .llvm_done
        .lock()
        .expect("llvm_done mutex poisoned")
        .contains(&findex)
    {
        return;
    }
    let Some(bound) = bound_for(&ctx, findex) else {
        return;
    };
    // The one proposal per function; a function that already has a top-tier
    // promote queued or installed is refused by the adapter later.
    if !ctx
        .loops_proposed
        .lock()
        .expect("loops_proposed mutex poisoned")
        .insert(findex)
    {
        return;
    }
    promotion_queue::submit(&ctx, bound, findex, u32::MAX, true, None);
    if ctx.tier_log {
        eprintln!("[tier] loops propose findex={findex} tier=llvm");
    }
}

/// Queue the top-tier compile of a compiled-only Cranelift baseline that has a
/// re-tier site. `None` when the function does not qualify, otherwise whether
/// the promotion broker took the job.
pub(crate) fn queue_llvm_promotion(
    ctx: &Arc<TieredSharedCtx>,
    _adapter: &TieredAdapter,
    bound: &TieredBound,
    findex: usize,
) -> Option<bool> {
    if ctx.mode != TierMode::Auto || bound.generation() != 0 {
        return None;
    }
    let baseline_is_llvm = ctx
        .llvm_done
        .lock()
        .expect("llvm_done mutex poisoned")
        .contains(&findex);
    let has_retier_site = ctx
        .hot_loop_pcs
        .lock()
        .expect("hot_loop_pcs mutex poisoned")
        .contains_key(&findex);
    if baseline_is_llvm || !has_retier_site {
        return None;
    }
    promotion_queue::submit(ctx, bound.clone(), findex, u32::MAX, false, None);
    Some(true)
}

/// Resolve one cold worker-lane call without touching `HLInterpreter`.
/// Generated code retains the typed call ABI and invokes the returned pointer
/// directly, so this path only needs the immutable/shared tier context. It is
/// valid for compiled-only JIT and for hybrid thread bodies: the latter are
/// compiled at dispatch specifically so their interpreter frames never cross
/// OS-thread boundaries.
/// `may_block` is false when a null answer is acceptable -- an ordinary
/// guarded call site falls through to the interpreter. A fiber worker lane
/// cannot (`jit_stub_call_bridge` raises on an unprepared sentinel), and
/// neither can closure dependencies a native caller invokes directly.
pub(crate) fn resolve_worker_stub(
    ctx: &Arc<TieredSharedCtx>,
    findex: usize,
    may_block: bool,
) -> *mut () {
    if findex >= ctx.max_findex.load(std::sync::atomic::Ordering::Acquire) {
        return std::ptr::null_mut();
    }
    let bytecode = ctx.bytecode();
    if !bytecode
        .functions
        .iter()
        .any(|function| function.findex as usize == findex)
    {
        return std::ptr::null_mut();
    }

    if env_flag!("ASH_DBG_STUB") {
        eprintln!("[stub] resolve findex={findex}");
    }
    // Already installed? Answer without the lock. The check used to sit INSIDE
    // the critical section, so a function that was long since compiled still
    // queued behind whatever compile happened to be running -- and
    // worker_compile_lock is global, so that is every stub resolution in the
    // process behind one compile.
    let published = |findex: usize| -> *mut () {
        if ctx.arrays.functions_ptrs == 0 {
            return std::ptr::null_mut();
        }
        let installed = unsafe { *(ctx.arrays.functions_ptrs as *const *mut c_void).add(findex) };
        if installed as usize >= ash_core::stub_bridge::STUB_SENTINEL_LIMIT as usize {
            installed.cast::<()>()
        } else {
            std::ptr::null_mut()
        }
    };
    let early = published(findex);
    if !early.is_null() {
        return if prepare_worker_closure_dependencies(ctx, findex) {
            early
        } else {
            std::ptr::null_mut()
        };
    }

    let mut compiled_here = None;
    let code = {
        // Another thread may hold this across an ENTIRE compile, and this one
        // is regularly a fiber worker -- a registered mutator. Waiting on the
        // mutex is precisely what hl_blocking exists for: nothing here touches
        // a GC object, and the primitive publishes this thread's stack pointer
        // and callee-saved registers so a collection can run alongside.
        //
        // tiered_compile_tier below already declares the compile itself
        // blocking, but the WAIT in front of it was not covered, so a thread
        // queued behind someone else's compile reached no safepoint for as
        // long as that compile took. Measured on MBHaxe: two stragglers per
        // collection and world stops of 263ms under --preset game and 866ms
        // under --preset application, against 0.01ms and no stragglers at all
        // under --mode interp, where nothing compiles.
        //
        // `may_block` decides whether waiting is allowed at all. The contract
        // above says a false answer is acceptable at an ordinary guarded call
        // site, which falls through to the interpreter -- but the lock was
        // taken unconditionally, so such a caller waited out a compile it had
        // explicitly said it did not need. That is invisible while tier 0 is
        // Cranelift and a compile is ~1ms. Measured with LLVM at tier 0, where
        // compiles run 1.6s and one reached 47s, it is a multi-second freeze
        // of whichever thread happened to touch an unresolved stub.
        let guard = if may_block {
            unsafe { ash_core::hl_bindings::hl_blocking(true) };
            let g = ctx
                .worker_compile_lock
                .lock()
                .expect("worker compile mutex poisoned");
            // SAFETY: paired with the call above; the guard is held from here,
            // so this thread is running again and must be waited for as usual.
            unsafe { ash_core::hl_bindings::hl_blocking(false) };
            g
        } else {
            match ctx.worker_compile_lock.try_lock() {
                Ok(g) => g,
                // Someone is compiling. Say so rather than stalling: this
                // caller has an interpreter to fall through to, and the next
                // invocation will find the code published.
                Err(_) => return std::ptr::null_mut(),
            }
        };
        let _compile = guard;
        let installed = published(findex);
        if !installed.is_null() {
            installed
        } else {
            let bound = {
                let mut beads = ctx
                    .worker_beads
                    .lock()
                    .expect("worker beads mutex poisoned");
                match beads.get(&findex) {
                    Some(bound) => bound.clone(),
                    None => {
                        let Some(adapter) = ctx.adapter.upgrade() else {
                            return std::ptr::null_mut();
                        };
                        let bound = adapter.register(findex as beadie::CoreHandle, None);
                        beads.insert(findex, bound.clone());
                        bound
                    }
                }
            };
            let bead = bound.bead();
            if let Some(code) = bead.compiled() {
                code
            } else {
                let code = tiered_compile_tier(ctx, 0, findex, bead, may_block, u32::MAX);
                if code.is_null() {
                    return code;
                }
                if bead.eager_install(code) || bead.compiled().is_some() {
                    compiled_here = Some(bound.clone());
                    bead.compiled().unwrap_or(code)
                } else {
                    return std::ptr::null_mut();
                }
            }
        }
    };
    // The interpreter's promotion path never sees a function first reached on
    // a worker, so its top-tier compile is queued here, off the compile lock.
    if ctx.compiled_only
        && let Some(bound) = compiled_here
        && let Some(adapter) = ctx.adapter.upgrade()
    {
        queue_llvm_promotion(ctx, &adapter, &bound, findex);
    }
    if prepare_worker_closure_dependencies(ctx, findex) {
        code
    } else {
        std::ptr::null_mut()
    }
}

/// Compile exact closure targets that may escape from `findex` into a native
/// caller. Guarded AIR V2 call sites can resolve a sentinel lazily; an HDLL
/// invokes `vclosure.fun` directly and therefore cannot. Scan optimized AIR
/// itself -- never serialize it back into legacy HashLink opcodes.
pub(crate) fn prepare_worker_closure_dependencies(
    ctx: &Arc<TieredSharedCtx>,
    findex: usize,
) -> bool {
    let current_thread = std::thread::current().id();
    {
        let mut states = ctx
            .worker_closure_deps
            .lock()
            .expect("worker closure dependency mutex poisoned");
        loop {
            match states.get(&findex) {
                Some(WorkerClosureDepsState::Ready) => return true,
                Some(WorkerClosureDepsState::Preparing(owner)) if *owner == current_thread => {
                    return true;
                }
                Some(WorkerClosureDepsState::Preparing(_)) => {
                    states = ctx
                        .worker_closure_deps_changed
                        .wait(states)
                        .expect("worker closure dependency mutex poisoned");
                }
                None => {
                    states.insert(findex, WorkerClosureDepsState::Preparing(current_thread));
                    break;
                }
            }
        }
    }

    let prepared = (|| {
        let bytecode = ctx.bytecode();
        let raw = bytecode
            .functions
            .iter()
            .find(|function| function.findex as usize == findex)?;
        let module = ash_core::air_pipeline::AshModule::new(&bytecode);
        let mut targets = Vec::new();
        // Every body that can MATERIALIZE a closure for this findex, not just
        // the one the tiers compile. The interpreter walks its own
        // configuration for a function OSR can never enter, and a closure is
        // built by whichever body actually runs: if only the tiers' body were
        // scanned, a closure the walker creates and the inliner had removed
        // from that body escapes still carrying its findex sentinel, and the
        // first call through it uses a small integer as a code address.
        //
        // A union, because either body can be the one that runs -- the walker
        // before the promote, the compiled body after it -- and resolving a
        // stub that is never needed costs nothing.
        let mut bodies = vec![ash_core::air_pipeline::AirConfigKey::standard()];
        let walked = ash_core::air_pipeline::interpreter_config_for(raw);
        if walked != bodies[0] {
            bodies.push(walked);
        }
        for cfg in bodies {
            let bare;
            let view = if cfg.callees == ash_core::air_pipeline::CalleeView::All {
                &module
            } else {
                bare = module.view(cfg.callees);
                &bare
            };
            let Ok(optimized) = ash_core::air_pipeline::optimized_with_config(view, raw, cfg)
            else {
                return None;
            };
            for block in &optimized.ir.blocks {
                for instr in &block.instrs {
                    let target = match instr {
                        air::v2::Instr::StaticClosure { fun, .. }
                        | air::v2::Instr::InstanceClosure { fun, .. } => Some(*fun),
                        _ => None,
                    };
                    if let Some(target) = target {
                        let is_haxe_function = bytecode
                            .functions
                            .iter()
                            .any(|function| function.findex as usize == target);
                        if is_haxe_function && !targets.contains(&target) {
                            targets.push(target);
                        }
                    }
                }
            }
        }
        targets
            .into_iter()
            .all(|target| !resolve_worker_stub(ctx, target, true).is_null())
            .then_some(())
    })()
    .is_some();

    {
        let mut states = ctx
            .worker_closure_deps
            .lock()
            .expect("worker closure dependency mutex poisoned");
        if prepared {
            states.insert(findex, WorkerClosureDepsState::Ready);
        } else {
            states.remove(&findex);
        }
    }
    ctx.worker_closure_deps_changed.notify_all();
    prepared
}

/// Write a freshly installed code address into every materialized vtable
/// row that names `findex`.
///
/// Rows materialized LATER need no patching: `hl_get_obj_proto` copies from
/// `functions_ptrs`, which already holds the real address by then. Only the
/// copies made before promotion are stale, and this walks exactly those.
/// The store is a word write racing readers the same way `functions_ptrs`
/// updates already do.
pub(crate) fn patch_vtable_slots(ctx: &TieredSharedCtx, findex: usize, addr: *mut c_void) {
    let generation = ctx.reload_generation();
    let known = ctx
        .vtable_slots
        .lock()
        .expect("vtable_slots mutex poisoned")
        .clone()
        .filter(|(built_for, _)| *built_for == generation)
        .map(|(_, map)| map);
    let map = known.unwrap_or_else(|| {
        let mut m: HashMap<usize, Vec<(usize, usize)>> = HashMap::new();
        let bytecode = ctx.bytecode();
        for (tidx, t) in bytecode.types.iter().enumerate() {
            if t.kind != hl::hl_type_kind_HOBJ && t.kind != hl::hl_type_kind_HSTRUCT {
                continue;
            }
            // The full vtable: own protos plus everything inherited.
            // `pindex` is the absolute slot, so no offsetting is needed.
            //
            // An inherited proto must NOT claim a slot the child overrides.
            // This walk goes most-derived first, so the first claim of a slot
            // is the override and every later one is the base it replaced.
            // Registering those too meant compiling a base method wrote its
            // address into the CHILD's slot, clobbering the override: on
            // deltablue, promoting findex 41 -- a base predicate whose body
            // really is `return false` -- silently redirected every
            // overriding call to it, and the solver's total came out ~0.4%
            // low with a different wrong value each run, depending on which
            // functions happened to promote.
            let mut claimed: std::collections::HashSet<usize> = std::collections::HashSet::new();
            let mut cur = t.obj.as_ref();
            while let Some(o) = cur {
                for p in &o.proto {
                    if p.pindex >= 0 && claimed.insert(p.pindex as usize) {
                        m.entry(p.findex as usize)
                            .or_default()
                            .push((tidx, p.pindex as usize));
                    }
                }
                cur = o
                    .super_
                    .as_ref()
                    .and_then(|s| bytecode.types.get(s.0))
                    .and_then(|st| st.obj.as_ref());
            }
        }
        let built = Arc::new(m);
        // Not kept if a reload came while it was built from the old program.
        if ctx.reload_generation() == generation {
            *ctx.vtable_slots.lock().expect("vtable_slots mutex poisoned") =
                Some((generation, Arc::clone(&built)));
        }
        built
    });
    let Some(sites) = map.get(&findex) else {
        return;
    };
    for &(tidx, slot) in sites {
        let Some(&tp) = ctx.tables().c_types.get(tidx) else {
            continue;
        };
        if tp == 0 {
            continue;
        }
        unsafe {
            let ot = tp as *mut hl_type;
            let vp = (*ot).vobj_proto;
            // Null: never materialized. 1: the no-proto sentinel.
            if vp as usize > 1 {
                *vp.add(slot) = addr;
            }
        }
    }
}

/// Compile CRANELIFT OSR entries for the hot loop headers probed in
/// `findex`, and stage them for the main thread to attach.
///
/// This is the ladder's fast door: a tier-0 compile is ~1ms, so a frame
/// stuck in a hot loop picks up native code milliseconds after the probe
/// notices it, instead of waiting ~170ms for an LLVM promote plus an
/// LLVM entry build. The tier-up to LLVM later replaces the whole table
/// through the ordinary swap, upgrading the loop's tail on the next
/// transfer opportunity of a future frame — the code the running frame
/// already entered stays valid regardless.
pub(crate) fn produce_cranelift_osr_entries(
    ctx: &TieredSharedCtx,
    tier: &CraneliftTier,
    bead: &Arc<Bead>,
    findex: usize,
) -> usize {
    if !osr_transfer_enabled() || !ash_core::air_pipeline::air_enabled() {
        return 0;
    }
    let pcs: Vec<usize> = match ctx
        .hot_loop_pcs
        .lock()
        .expect("hot_loop_pcs mutex poisoned")
        .get(&findex)
    {
        Some(v) if !v.is_empty() => v.clone(),
        _ => return 0,
    };
    let bytecode = ctx.bytecode();
    let Some(raw) = bytecode
        .functions
        .iter()
        .find(|f| f.findex as usize == findex)
    else {
        return 0;
    };
    // The OSR body must be lowered exactly as the interpreter walks it: the
    // transfer is by position through `ser.block_pcs`.
    let cfg = ash_core::air_pipeline::interpreter_config_for(raw);
    // And it must be lowered WELL, which the interpreter's own configuration
    // is not: the entry is the code that runs the hot loop, so building it
    // without the inliner costs far more than the cheaper preparation
    // returns -- mandelbrot ran 7.5x slower that way. A function the policy
    // has given the cheap configuration is therefore not an OSR target at
    // all, and saying so here is what keeps "cheap" and "never entered" the
    // same statement rather than two hopes.
    if cfg != ash_core::air_pipeline::AirConfigKey::standard() {
        return 0;
    }
    let shared = tier.ctx.air_module();
    let bare;
    let osr_module = if cfg.callees == ash_core::air_pipeline::CalleeView::All {
        shared
    } else {
        bare = shared.view(cfg.callees);
        &bare
    };
    let Ok(opt) = ash_core::air_pipeline::optimized_with_config(osr_module, raw, cfg) else {
        return 0;
    };
    let plan = ash_core::osr::analyze(&opt.ir);
    if !plan.eligible() {
        return 0;
    }
    let eligible: std::collections::HashSet<usize> = plan
        .entry_headers
        .iter()
        .filter_map(|&h| opt.ser.block_pcs.get(h as usize).copied())
        .collect();

    let mut entries: Vec<OsrEntry> = Vec::new();
    for pc in pcs {
        if !eligible.contains(&pc) {
            continue;
        }
        match ash_core::cranelift::codegen::compile_osr_entry(
            &tier.backend,
            &tier.ctx,
            bead,
            findex,
            &opt,
            pc,
        ) {
            Ok((addr, positions)) => {
                // Without this the entry's samples land in the profiler's
                // `unknown` bucket — 73% of a NUC mandelbrot run was an
                // unregistered OSR entry.
                ash_core::jit_map::register(
                    findex as u32,
                    ash_core::profile::Tier::Cranelift,
                    ash_core::jit_map::CodeKind::OsrEntry,
                    addr,
                    0,
                );
                // The hot loop runs HERE, so this is the body a trace most
                // often has to name.
                ash_core::jit_map::set_positions(addr, positions);
                entries.push(OsrEntry {
                    site: pc as u64,
                    code: addr as *mut (),
                })
            }
            Err(e) => {
                if osr_logging() {
                    eprintln!("[osr] cranelift entry declined findex={findex} pc={pc}: {e:#}");
                }
            }
        }
    }
    if entries.is_empty() {
        return 0;
    }
    if osr_logging() {
        eprintln!(
            "[osr] staged {} cranelift entr{} for findex={findex}",
            entries.len(),
            if entries.len() == 1 { "y" } else { "ies" }
        );
    }
    // Same staging map the LLVM producer uses; the fresh-install branch
    // attaches whatever is pending when it observes the new pointer.
    let staged = entries.len();
    record_osr_images(ctx, findex, &entries, cfg, opt.ser.reg_types.len());
    ctx.pending_osr
        .lock()
        .expect("pending_osr mutex poisoned")
        .insert(findex, entries);
    staged
}

/// Compile an OSR entry for every hot loop header the interpreter has
/// probed in `findex`, and stage them for the main thread to attach.
///
/// Runs on the broker, right after this findex's LLVM promote — the point
/// the user-facing design names: the ladder runs interpreter → Cranelift →
/// LLVM on invocation counts (back-edge ticks included), and OSR is how a
/// frame already inside a loop picks the LLVM code up. Nothing here compiles
/// on the main thread and nothing bypasses a tier.
///
/// Silent when there is nothing to do: no probed headers, the plan refuses
/// the function, or the pipeline declined it. `ASH_OSR=0` disables the
/// production as well as the transfer.
/// The OSR work a promotion of `findex` should carry: the probed hot-loop
/// header pcs that are eligible entry sites, and the shared optimized AIR V2
/// graph whose de-SSA map those pcs and transfer slots describe.
/// `None` when nothing was probed, nothing is eligible, or OSR is off.
pub(crate) fn osr_plan_for(
    ctx: &TieredSharedCtx,
    findex: usize,
) -> Option<(
    Vec<usize>,
    Arc<ash_core::air_pipeline::Optimized>,
    ash_core::air_pipeline::AirConfigKey,
)> {
    if !osr_transfer_enabled() || !ash_core::air_pipeline::air_enabled() {
        return None;
    }
    let pcs: Vec<usize> = match ctx
        .hot_loop_pcs
        .lock()
        .expect("hot_loop_pcs mutex poisoned")
        .get(&findex)
    {
        Some(v) if !v.is_empty() => v.clone(),
        _ => return None,
    };
    let bytecode = ctx.bytecode();
    let raw = bytecode
        .functions
        .iter()
        .find(|f| f.findex as usize == findex)?;
    // Lowered as the interpreter walks it: OSR transfers by position. And
    // only for a function the policy left on the shared configuration -- see
    // `produce_cranelift_osr_entries` for why cheap and OSR-target are
    // mutually exclusive.
    let cfg = ash_core::air_pipeline::interpreter_config_for(raw);
    if cfg != ash_core::air_pipeline::AirConfigKey::standard() {
        return None;
    }
    let m = ash_core::air_pipeline::AshModule::new(&bytecode).with_callees(cfg.callees);
    let optimized = ash_core::air_pipeline::optimized_with_config(&m, raw, cfg).ok()?;
    let plan = ash_core::osr::analyze(&optimized.ir);
    let eligible: std::collections::HashSet<usize> = plan
        .entry_headers
        .iter()
        .filter_map(|&h| optimized.ser.block_pcs.get(h as usize).copied())
        .collect();
    // A site with an entry already staged (Cranelift's, for a function that
    // went through that tier) has left the interpreter; an LLVM entry would
    // only upgrade it, and the retier exits already do that.
    let staged = ctx
        .osr_image_regs
        .lock()
        .expect("osr_image_regs mutex poisoned");
    let sites: Vec<usize> = pcs
        .into_iter()
        .filter(|pc| eligible.contains(pc) && !staged.contains_key(&(findex, *pc as u64)))
        .collect();
    drop(staged);
    if !plan.eligible() || sites.is_empty() {
        return None;
    }
    Some((sites, optimized, cfg))
}

#[cfg(feature = "llvm")]
/// Returns how many exits were published by this call. With `reachable_only`, an exit that only
/// a frame in an OSR entry polls is left unbuilt.
fn publish_retier_entries(
    ctx: &TieredSharedCtx,
    module: &mut JITModule<'_>,
    findex: usize,
    reachable_only: bool,
) -> usize {
    let program = ctx.bytecode();
    let mut published = 0;
    let targets = ash_core::cranelift::retier_targets(findex, &*program as *const _ as usize);
    let pcs: Vec<usize> = targets.iter().map(|s| s.layout.pc).collect();
    let staged: std::collections::HashSet<usize> = {
        let map = ctx
            .osr_image_regs
            .lock()
            .expect("osr_image_regs mutex poisoned");
        pcs.iter()
            .copied()
            .filter(|&pc| map.contains_key(&(findex, pc as u64)))
            .collect()
    };
    let hot: Vec<usize> = ctx
        .hot_loop_pcs
        .lock()
        .expect("hot_loop_pcs mutex poisoned")
        .get(&findex)
        .cloned()
        .unwrap_or_default();
    let order = retier_order::build_order(&pcs, |pc| staged.contains(&pc), &hot);
    if osr_logging() {
        let built: Vec<usize> = order.iter().map(|&i| pcs[i]).collect();
        eprintln!("[retier] building exits for findex={findex} at pcs {built:?}");
    }
    for i in order {
        let site = &targets[i];
        if site.target() != 0 {
            continue;
        }
        if reachable_only && !site.polled_by_calls() {
            if osr_logging() {
                eprintln!(
                    "[retier] skipping exit layout={} findex={findex} pc={}: only an OSR entry polls it",
                    site.layout.id, site.layout.pc
                );
            }
            continue;
        }
        let layout = &site.layout;
        let compiled = module
            .compile_retier_entry(layout)
            .and_then(|code| site.publish(layout, code));
        if compiled.is_ok() {
            published += 1;
        }
        if osr_logging() {
            match compiled {
                Ok(()) => eprintln!(
                    "[retier] published layout={} findex={findex} pc={} inputs={}",
                    layout.id,
                    layout.pc,
                    layout.slots.len()
                ),
                Err(e) => eprintln!("[retier] declined layout={}: {e:#}", layout.id),
            }
        }
    }
    published
}

#[cfg(feature = "llvm")]
pub(crate) fn produce_osr_entries(ctx: &TieredSharedCtx, findex: usize, reachable_only: bool) {
    let generation = ctx.reload_generation();
    let Some((sites, optimized, cfg)) = osr_plan_for(ctx, findex) else {
        return;
    };

    let mut guard = ctx.llvm.lock().expect("tiered llvm mutex poisoned");
    take_reloaded_module(ctx, &mut guard);
    let LlvmState::Ready(module) = &mut *guard else {
        return;
    };
    let mut entries: Vec<OsrEntry> = Vec::with_capacity(sites.len());
    for pc in sites {
        match module.0.compile_osr_entry(findex, pc, &optimized) {
            Ok(addr) if addr != 0 => entries.push(OsrEntry {
                site: pc as u64,
                code: addr as *mut (),
            }),
            Ok(_) => {}
            Err(e) => {
                if osr_logging() {
                    eprintln!("[osr] entry compile failed findex={findex} pc={pc}: {e:#}");
                }
            }
        }
    }
    // Entries for a body a reload has since replaced are not published.
    if ctx.reload_generation() != generation {
        return;
    }
    let _ = publish_retier_entries(ctx, &mut module.0, findex, reachable_only);
    drop(guard);
    if entries.is_empty() {
        return;
    }
    // Interpreter entries are never published to compiled snapshot exits.
    if osr_logging() {
        eprintln!(
            "[osr] staged {} entr{} for findex={findex}",
            entries.len(),
            if entries.len() == 1 { "y" } else { "ies" }
        );
    }
    record_osr_images(ctx, findex, &entries, cfg, optimized.ser.reg_types.len());
    ctx.pending_osr
        .lock()
        .expect("pending_osr mutex poisoned")
        .insert(findex, entries);
}

/// LLVM top tier — the pre-existing `promote_function_strict` path.
///
/// Module init must NEVER run here mid-program: it GC-allocates (constants,
/// obj runtimes, enum marks), and a broker-side collection scans the wrong
/// stack — reclaiming objects live only in main-thread frames/registers —
/// while holding the GC lock across the multi-second init stalls the main
/// thread's next allocation. Only compilation and MCJIT finalization run here.
///
/// The `llvm` mutex is held across the whole armed region, so the single
/// global tiered recovery slot stays owned by one thread at a time even
/// though two broker threads can reach this function.
/// `may_block` is false on the mutator. A null return there is a handled
/// outcome -- the guarded call site falls through to its interpreter path --
/// so the mutator declines to queue behind a broker's compile rather than
/// parking for the length of one. The comment below already recorded what
/// that parking costs; it just had no way to opt out.
/// `bead` is consulted after the module lock is taken, not only before it.
/// Promotions queue behind one mutex and a single compile can hold it for
/// seconds, so by the time a waiter is served its function may have been
/// invalidated, blacklisted, or replaced. Compiling it then produces code
/// nothing will call while every promotion behind it keeps waiting.
#[cfg(feature = "llvm")]
pub(crate) fn compile_with_llvm(
    ctx: &TieredSharedCtx,
    tier: usize,
    findex: usize,
    may_block: bool,
    bead: Option<&Arc<Bead>>,
    calls: u32,
) -> *mut () {
    // A tier-0 failure permanently invalidates the bead (beadie's primary
    // broker); a tier-1 failure is silent and the bead keeps its current tier.
    let on_fail = if tier == 0 { "blacklist" } else { "keep-tier" };
    use std::sync::atomic::Ordering;
    let t0 = std::time::Instant::now();
    let mut guard = if may_block {
        ctx.llvm.lock().expect("tiered llvm mutex poisoned")
    } else {
        match ctx.llvm.try_lock() {
            Ok(g) => g,
            Err(std::sync::TryLockError::WouldBlock) => return std::ptr::null_mut(),
            Err(std::sync::TryLockError::Poisoned(e)) => e.into_inner(),
        }
    };
    take_reloaded_module(ctx, &mut guard);
    let waited = t0.elapsed();
    // Time spent in each stage of this compile, for the tier log.
    let mut stage = [std::time::Duration::ZERO; 3];
    // Every promotion serialises on this one mutex and holds it for the whole
    // compile — ~500ms on this machine. Checking the abandon flag only before
    // the lock is useless: by the time the program ends, the chases are
    // already queued ON it, and each still runs to completion before the next
    // sees the flag. deltablue answered at 228ms and exited at 4.5s, with the
    // main thread 97.7% blocked in __ulock_wait behind exactly this queue.
    //
    // Checking here, holding the lock, drains that queue at lock-handoff
    // speed. Safe for every caller: retier_chase_join runs after
    // execute_entrypoint has fully returned (the event loop included), so
    // nothing can call the code this would have produced.
    if retier_abandoned() {
        return std::ptr::null_mut();
    }
    // The same reasoning per function rather than per program: this waiter may
    // have sat behind a multi-second compile, and beadie's state is the
    // authority on whether its result is still wanted.
    if let Some(bead) = bead
        && (!bead.is_valid() || bead.is_blacklisted())
    {
        if ctx.tier_log {
            eprintln!(
                "[tier] dropping queued tier-{tier} compile for findex={findex}: \
                     the bead is no longer {}",
                if bead.is_blacklisted() {
                    "eligible"
                } else {
                    "valid"
                }
            );
        }
        return std::ptr::null_mut();
    }
    // The OSR work this promotion should carry, computed before the compile
    // so its entries ride the promotion's own module -- one middle-end run,
    // one object emission -- instead of paying for a second module after.
    let osr_plan = if tier <= 1 {
        osr_plan_for(ctx, findex)
    } else {
        None
    };
    // Not started, when no promotion request has come through the broker
    // yet: start it here, and join it below.
    if matches!(&*guard, LlvmState::Deferred(_)) {
        let LlvmState::Deferred(seed) = std::mem::replace(&mut *guard, LlvmState::Unavailable)
        else {
            unreachable!()
        };
        *guard = build_llvm_module(&seed, ctx.bytecode(), "ash-jit-llvm");
    }
    // Still building? Join it. The first promotion is the first moment the
    // module is needed, and by then it has usually finished.
    if matches!(&*guard, LlvmState::Building(_)) {
        let LlvmState::Building(h) = std::mem::replace(&mut *guard, LlvmState::Unavailable) else {
            unreachable!()
        };
        *guard = match h.join().unwrap_or(None) {
            Some(pw) => LlvmState::Pending(pw),
            None => LlvmState::Unavailable,
        };
    }
    if let LlvmState::Pending(_) = &*guard {
        let LlvmState::Pending(pw) = std::mem::replace(&mut *guard, LlvmState::Unavailable) else {
            unreachable!()
        };
        // Move the module out of its Box into the shared slot.
        *guard = LlvmState::Ready(LlvmModule(unsafe { *Box::from_raw(pw.0) }));
        if ctx.log_promotions {
            eprintln!("[tiered] broker adopted pre-warmed JIT module");
        }
    }
    let LlvmState::Ready(module) = &mut *guard else {
        if ctx.log_promotions {
            eprintln!("[tiered] {on_fail} findex={findex} reason=no pre-warmed JIT module");
        }
        return std::ptr::null_mut();
    };
    let module = &mut module.0;
    // Pinned to LLVM, or Cranelift refused it: nothing compiled is left to run the function.
    module.set_sole_tier(tier == 0);

    // Arm a broker-local recovery point: a hardware fault during compilation
    // (e.g., a torn read of a type pointer the main thread is still
    // initializing) longjmps back HERE — on this thread — and blacklists the
    // findex, instead of crashing the process or, worse, being misrouted into
    // the main thread's armed recovery context.
    let compile_result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        if unsafe { crate::native_recovery::arm_tiered_recovery() } != 0 {
            // Drop the queue so the faulting transitive compile is not
            // re-popped (and re-faulted) by every subsequent job.
            module.clear_pending_compilations();
            return Err(anyhow!(
                "native fault during promotion (sig={} fault_addr={:#x})",
                crate::native_recovery::last_tiered_recovery_signal(),
                crate::native_recovery::last_tiered_recovery_fault_addr()
            ));
        }
        // The entry first, then the function.
        //
        // A frame already transferred into tier-0 code can only leave through
        // an OSR entry -- the promoted body is for FUTURE calls, and a loop
        // owner like `main` is called once, so for the frame that is running
        // right now the promoted body is worth nothing and the entry is worth
        // everything. Building the entry into its own small module publishes
        // it in a fraction of the promote's time; measured on method_call,
        // the frame waited 43ms for the whole promote when the entry alone
        // was ready at ~15ms, and it ran the middle tier for every one of
        // those iterations.
        let entries_began = std::time::Instant::now();
        let reachable_only = exits_reachable_only(calls);
        let published = publish_retier_entries(ctx, module, findex, reachable_only);
        stage[0] = entries_began.elapsed();
        // The exit just published is what the running frame leaves through.
        // Everything below serves frames that do not exist yet -- a second
        // interpreter activation reaching the header, a future call -- and a
        // loop owner entered once, `main`, has neither, so the entry and
        // the promote were pure compile cost on the thread its loop shares
        // a core with. A function that has been called more than once is
        // promoted as before: its next call may come from compiled code,
        // which ticks nothing, so a postponed promote could never be asked
        // for again. So is one entered once so far but seen called from a
        // loop or beneath its own frame: `calls` counts interpreted entries,
        // and its later calls come from callers that are compiled by now.
        // `calls` is the count when the promote was queued; the ledger holds
        // the entries since, and owes the postponed promote to the next one.
        // A compiled caller counts as one, whether it entered the function
        // through the stub bridge or the hand-off frame returned into it.
        if published > 0
            && tier == 1
            && !ctx.compiled_only
            && calls <= 1
            && !entered_again(ctx, findex)
            && !named_by_several_call_sites(ctx, findex)
            && ctx.handoff.postpone(findex)
        {
            return Ok(None);
        }
        let osr_began = std::time::Instant::now();
        if let Some((sites, optimized, cfg)) = osr_plan.as_ref() {
            let mut entries: Vec<OsrEntry> = Vec::new();
            for &pc in sites.iter() {
                match module.compile_osr_entry(findex, pc, optimized) {
                    Ok(addr) if addr != 0 => entries.push(OsrEntry {
                        site: pc as u64,
                        code: addr as *mut (),
                    }),
                    Ok(_) => {}
                    Err(e) => {
                        if osr_logging() {
                            eprintln!(
                                "[osr] LLVM AIR entry declined findex={findex} pc={pc}: {e:#}"
                            );
                        }
                    }
                }
            }
            if !entries.is_empty() && !ctx.compiled_only {
                if osr_logging() {
                    eprintln!(
                        "[osr] staged {} entr{} for findex={findex} ahead of its promote",
                        entries.len(),
                        if entries.len() == 1 { "y" } else { "ies" }
                    );
                }
                // Interpreter frames read the staging map on the next install
                // they observe, the same way they do for a late entry.
                record_osr_images(ctx, findex, &entries, *cfg, optimized.ser.reg_types.len());
                ctx.pending_osr
                    .lock()
                    .expect("pending_osr mutex poisoned")
                    .insert(findex, entries);
            }
        }
        stage[1] = osr_began.elapsed();
        let promote_began = std::time::Instant::now();
        let promoted = module.promote_function_strict(findex).map(Some);
        stage[2] = promote_began.elapsed();
        promoted
    }));
    crate::native_recovery::disarm_tiered_recovery();
    let result: std::result::Result<Option<CompiledFunctionMeta>, String> = match compile_result {
        Ok(Ok(Some(meta))) if meta.fn_addr != 0 => Ok(Some(meta)),
        Ok(Ok(Some(_))) => Err("promotion returned null fn_addr".to_string()),
        Ok(Ok(None)) => Ok(None),
        Ok(Err(e)) => Err(e.to_string()),
        Err(_) => Err("promotion panicked".to_string()),
    };
    drop(guard);

    match result {
        Ok(None) => {
            if ctx.tier_log {
                eprintln!("[tier] defer findex={findex} tier=llvm reason=handed-off");
            }
            std::ptr::null_mut()
        }
        Ok(Some(meta)) => {
            ctx.llvm_done
                .lock()
                .expect("llvm_done mutex poisoned")
                .insert(findex);
            ctx.llvm_promotions.fetch_add(1, Ordering::Relaxed);
            record_install_calls(
                findex,
                bead.map(|b| b.invocation_count() as u64).unwrap_or(0),
            );
            patch_vtable_slots(ctx, findex, meta.fn_addr as *mut c_void);
            // Headers probed only after the early build, or one that
            // declined: the standalone producer covers whatever is left.
            if !ctx.compiled_only {
                produce_osr_entries(ctx, findex, exits_reachable_only(calls));
            }
            // (LLVM code registers itself with the profiler in
            // install_function_address, which every promotion passes through.)
            if ctx.tier_log {
                eprintln!(
                    "[tier] phases findex={findex} wait={:.1}ms entries={:.1}ms osr={:.1}ms promote={:.1}ms",
                    waited.as_secs_f64() * 1e3,
                    stage[0].as_secs_f64() * 1e3,
                    stage[1].as_secs_f64() * 1e3,
                    stage[2].as_secs_f64() * 1e3,
                );
                eprintln!(
                    "[tier] install findex={findex} name={} tier=llvm addr={:#x} in {:.2}ms t={:.1}ms",
                    ash_core::profile::static_name(findex as u32).unwrap_or("?"),
                    meta.fn_addr,
                    t0.elapsed().as_secs_f64() * 1e3,
                    ash_core::profile::run_elapsed_ms(),
                );
            }
            meta.fn_addr as *mut ()
        }
        Err(reason) => {
            // Same policy as the Cranelift sink: a verifier failure or a fault
            // inside the compiler is an ash codegen bug and must be visible
            // without any logging flag.
            if ctx.log_promotions
                || reason.contains("did not verify")
                || reason.contains("native fault")
                || reason.contains("panicked")
            {
                eprintln!("[tiered] {on_fail} findex={findex} reason={reason}");
            }
            ctx.llvm_failed
                .lock()
                .expect("llvm_failed mutex poisoned")
                .insert(findex);
            record_decline(findex, &reason);
            ctx.failed.fetch_add(1, Ordering::Relaxed);
            std::ptr::null_mut()
        }
    }
}

/// Hybrid HashLink bytecode interpreter with JIT promotion support.
///
/// Executes HL bytecode directly using a register-based architecture
/// with NaN-boxed values. Tracks per-function call counts and signals
/// when a function should be promoted to JIT compilation.
/// Cache an env-var presence check (these gate the opcode-dispatch and
/// native-call hot paths, where macOS getenv takes a process-wide lock —
/// `__findenv_locked` was 51.9% of samples on an nbody profile).
/// Whether to take an OSR entry when one is installed (`ASH_OSR=0` to disable).
pub(crate) fn osr_transfer_enabled() -> bool {
    static CELL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *CELL.get_or_init(|| !matches!(std::env::var("ASH_OSR").as_deref(), Ok("0") | Ok("off")))
}

/// Whether to report OSR decisions (`ASH_OSR_LOG`).
/// Whether a header that turns hot AFTER its function's promote may stall the
/// mutator for an LLVM entry (`ASH_LATE_LLVM_OSR=1`). Off by default: see the
/// use site for the measurement.
pub(crate) fn late_llvm_osr_enabled() -> bool {
    static CELL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *CELL.get_or_init(|| {
        matches!(
            std::env::var("ASH_LATE_LLVM_OSR").as_deref(),
            Ok("1") | Ok("on")
        )
    })
}

pub(crate) fn osr_logging() -> bool {
    static CELL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *CELL.get_or_init(|| std::env::var("ASH_OSR_LOG").is_ok_and(|v| v != "0" && !v.is_empty()))
}

macro_rules! env_flag {
    ($name:literal) => {{
        static CELL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        *CELL.get_or_init(|| std::env::var($name).is_ok())
    }};
}

/// Zero-alloc "hlp_<name>" display for native-call diagnostics.
pub(crate) use env_flag;
