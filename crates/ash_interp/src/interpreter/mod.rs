use anyhow::{Context as _, Result, anyhow};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::ffi::c_void;
use std::path::Path;
use std::rc::Rc;
use std::sync::{Arc, Condvar, Mutex, OnceLock};

use beadie::{HotnessPolicy, OsrEntry, ThresholdPolicy, TieredAdapter};

use ash_core::bytecode::DecodedBytecode;
use ash_core::c_types::CTypeFactory;
use ash_core::hl_bindings::{self as hl, _vclosure, hl_runtime_obj, hl_type};
use ash_core::native_lib::NativeFunctionResolver;
use ash_core::opcodes::Opcode;
use ash_core::runtime_handles::SharedRuntimeHandles;
use ash_core::types::HLFunction;

use crate::air::Cache as AirCache;
use crate::frame::InterpreterFrame;
use crate::ssa::Cache as SsaCache;
use crate::values::{CmpOp, FloatBinOp, IntBinOp, NanBoxedValue};

/// Function pointer types for stdlib functions resolved at runtime.
type FnAllocObj = unsafe extern "C" fn(*mut c_void) -> *mut c_void;
type FnAllocDynObj = unsafe extern "C" fn() -> *mut c_void;
type FnAllocVirtual = unsafe extern "C" fn(*mut c_void) -> *mut c_void;
type FnGetObjRt = unsafe extern "C" fn(*mut c_void) -> *mut c_void;
type FnAllocClosureVoid = unsafe extern "C" fn(*mut c_void, *mut c_void) -> *mut c_void;
type FnDynGetD = unsafe extern "C" fn(*mut c_void, i32) -> f64;
type FnDynGetF = unsafe extern "C" fn(*mut c_void, i32) -> f32;
type FnDynGetI64 = unsafe extern "C" fn(*mut c_void, i32) -> i64;
type FnDynGetI = unsafe extern "C" fn(*mut c_void, i32, *mut c_void) -> i32;
type FnDynGetP = unsafe extern "C" fn(*mut c_void, i32, *mut c_void) -> *mut c_void;
type FnDynSetD = unsafe extern "C" fn(*mut c_void, i32, f64);
type FnDynSetF = unsafe extern "C" fn(*mut c_void, i32, f32);
type FnDynSetI64 = unsafe extern "C" fn(*mut c_void, i32, i64);
type FnDynSetI = unsafe extern "C" fn(*mut c_void, i32, *mut c_void, i32);
type FnDynSetP = unsafe extern "C" fn(*mut c_void, i32, *mut c_void, *mut c_void);
type FnHashGen = unsafe extern "C" fn(*const u16, bool) -> i32;
type FnObjGetField = unsafe extern "C" fn(*mut hl::vdynamic, i32) -> *mut hl::vdynamic;
type FnValueToString = unsafe extern "C" fn(*mut hl::vdynamic, *mut i32) -> *const hl::vbyte;
type FnTypeName = unsafe extern "C" fn(*const hl::hl_type) -> *mut hl::vbyte;

/// Resolve/calculate a HashLink field hash from a bytecode string index.
/// Uses std's hlp_hash_gen when available so field names are cached for reflection/JSON.
fn hash_field_name(
    bytecode: &DecodedBytecode,
    str_idx: usize,
    fn_hash_gen: *mut c_void,
    utf16_cache: &mut HashMap<usize, Vec<u16>>,
    hash_cache: &mut HashMap<usize, i32>,
) -> Result<i32> {
    if let Some(&h) = hash_cache.get(&str_idx) {
        return Ok(h);
    }
    let utf16 = if let Some(cached) = utf16_cache.get(&str_idx) {
        cached.as_ptr()
    } else {
        let s = bytecode
            .strings
            .get(str_idx)
            .ok_or_else(|| anyhow!("Dyn field string out of bounds: {}", str_idx))?;
        let mut buf: Vec<u16> = s.encode_utf16().collect();
        buf.push(0);
        utf16_cache.insert(str_idx, buf);
        utf16_cache[&str_idx].as_ptr()
    };
    let h = if !fn_hash_gen.is_null() {
        let f: FnHashGen = unsafe { std::mem::transmute(fn_hash_gen) };
        unsafe { f(utf16, true) }
    } else {
        let slice = unsafe {
            let mut len = 0;
            while *utf16.add(len) != 0 {
                len += 1;
            }
            std::slice::from_raw_parts(utf16, len)
        };
        let mut h: i32 = 0;
        for c in slice {
            h = h.wrapping_mul(223).wrapping_add(*c as i32);
        }
        h.wrapping_rem(0x1FFFFF7B)
    };
    hash_cache.insert(str_idx, h);
    Ok(h)
}

type FnTrapSetup = unsafe extern "C" fn() -> *mut c_void;
type FnTrapRemove = unsafe extern "C" fn();
type FnTrapCallback = unsafe extern "C" fn(*mut c_void);

unsafe extern "C" {
    fn ash_interp_run_with_hl_trap(
        setup: Option<FnTrapSetup>,
        remove: Option<FnTrapRemove>,
        callback: Option<FnTrapCallback>,
        context: *mut c_void,
    ) -> i32;
}

struct TrapCallbackContext<F> {
    callback: *mut F,
}

unsafe extern "C" fn invoke_trap_callback<F>(context: *mut c_void)
where
    F: FnMut(),
{
    unsafe {
        let context = &mut *context.cast::<TrapCallbackContext<F>>();
        (&mut *context.callback)();
    }
}

/// Invoke a callback while the C frame containing setjmp remains active.
///
/// HashLink exceptions longjmp out of generated code and native libraries.
/// Keeping setjmp in this boundary is essential: a Rust helper that merely
/// returns its setjmp result leaves the runtime holding a dead stack frame.
fn run_with_hl_trap<F>(setup: *mut c_void, remove: *mut c_void, mut callback: F) -> i32
where
    F: FnMut(),
{
    let setup = if setup.is_null() {
        None
    } else {
        Some(unsafe { std::mem::transmute::<*mut c_void, FnTrapSetup>(setup) })
    };
    let remove = if remove.is_null() {
        None
    } else {
        Some(unsafe { std::mem::transmute::<*mut c_void, FnTrapRemove>(remove) })
    };
    let mut context = TrapCallbackContext {
        callback: &mut callback,
    };
    unsafe {
        ash_interp_run_with_hl_trap(
            setup,
            remove,
            Some(invoke_trap_callback::<F>),
            (&mut context as *mut TrapCallbackContext<F>).cast(),
        )
    }
}

/// Result of executing a single opcode.
enum StepResult {
    /// Continue to next opcode (pc already incremented)
    Continue,
    /// Jump to a relative offset from current pc
    Jump(i32),
    /// Jump to an absolute opcode index (used for exception handler entry)
    JumpAbs(usize),
    /// Return a value from the current function
    Return(NanBoxedValue),
    /// Call a function by findex, with arguments and destination register
    Call {
        findex: usize,
        args: Vec<NanBoxedValue>,
        dst: u32,
    },
}

/// Primitive payloads that can live either boxed behind `vdynamic*` or
/// directly in an interpreter Dynamic register.
#[derive(Clone, Copy)]
enum DynamicScalar {
    Int(i64),
    Float(f64),
    Bool(bool),
}

/// What a findex resolves to, held in a dense table indexed by findex.
///
/// Functions and natives share one numbering, so one indexed load decides
/// both questions the call path used to ask two hash maps.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum CallTarget {
    /// No function or native carries this findex.
    Missing,
    /// Index into `bytecode.functions`.
    Func(u32),
    /// Index into `bytecode.natives`.
    Native(u32),
}

/// How many recycled buffers either pool keeps.
///
/// Pops and pushes are not balanced: the `Call0..CallN` arms take a buffer from
/// the pool, but `op_call_method` and `op_call_closure` build their own and the
/// trampoline reclaims those too, so a dispatch-heavy program returns more than
/// it borrows. Measured RSS does not move without this cap, because a real
/// program mixes the two, but nothing in the design bounds it -- the cap does,
/// and a buffer arriving at a full pool is simply dropped.
///
/// 64 is far past any sane call depth; the pool only has to cover the calls in
/// flight, not the calls ever made.
const POOL_CAP: usize = 64;

/// Back-edges one frame takes before its loop counts as hot.
///
/// Read in two places that must agree: the back-edge probe, which tests it as
/// the mask `& (HOT_LOOP_BACKEDGES - 1)` and so fires on every multiple, and
/// the demand test at a call, which asks whether the calling frame is already
/// past the first one. The mask makes a power of two a precondition of the two
/// readings agreeing, not just a nice round number.
const HOT_LOOP_BACKEDGES: u32 = 64;
const _: () = assert!(HOT_LOOP_BACKEDGES.is_power_of_two());

/// AIR V2 work between cooperative fiber scheduling turns. This is high
/// enough to stay below profiler noise on compute-only programs, while an
/// interpreted game loop still gives blocked worker fibers several turns per
/// frame. SSA dispatch charges a whole block at once; serialized AIR charges
/// one optimized opcode.
const FIBER_POLL_WORK: u32 = 16 * 1024;

/// Findexes reserved in the function tables when a program can reload, for
/// the functions its reloads add. A program with more functions than this
/// reserves as many again.
const RELOAD_SPARE_SLOTS: usize = 8192;

/// Demand bits in `HLInterpreter::demand_local`.
const DEMAND_LIVE_FRAME: u8 = 1;
const DEMAND_UNDER_LOOP: u8 = 2;
const DEMAND_FROM_COMPILED: u8 = 4;

/// Index into `bytecode.functions` for a findex, if it names one.
///
/// Free functions rather than methods on purpose: `func_of(&self.targets, ..)` would
/// borrow all of `self`, and the call path holds a `&mut` frame from
/// `self.stack` across the lookup. Taking the table alone keeps the borrow
/// field-disjoint, which is what the two HashMap fields gave for free.
#[inline(always)]
/// Narrow a result to the destination register's declared width.
///
/// `HF32` registers round after each operation, just as compiled f32 instructions
/// do. `HUI8` and `HUI16` registers are a byte and a half-word everywhere else: the
/// compiled tiers load and store them at that width, and HashLink's `store`
/// copies `r->size` bytes. An interpreter register is a NaN box with no width,
/// so without this `255 + 1` in a `hl.UI8` reads 256 where compiled code reads
/// 0. Both kinds are unsigned, so this masks rather than sign-extends.
fn narrow_to_reg(
    bytecode: &DecodedBytecode,
    func: &HLFunction,
    reg: u32,
    v: NanBoxedValue,
) -> NanBoxedValue {
    if !v.is_i32() && !v.is_f64() {
        return v;
    }
    let Some(t) = func.regs.get(reg as usize) else {
        return v;
    };
    let kind = bytecode.types[t.0].kind;
    if v.is_f64() && kind == hl::hl_type_kind_HF32 {
        return NanBoxedValue::from_f64((v.as_f64() as f32) as f64);
    }
    if !v.is_i32() {
        return v;
    }
    match kind {
        hl::hl_type_kind_HUI8 => NanBoxedValue::from_i32(v.as_i32() & 0xFF),
        hl::hl_type_kind_HUI16 => NanBoxedValue::from_i32(v.as_i32() & 0xFFFF),
        // A Bool register holds a truth value; anything nonzero is true,
        // as the compiled tiers and HashLink read it.
        hl::hl_type_kind_HBOOL => NanBoxedValue::from_bool(v.as_i32() != 0),
        _ => v,
    }
}

/// Byte stride of `ORefOffset` for a ref of type `href`: the size of its
/// parameter type, a word when the type is not a ref or names no parameter.
pub(crate) fn ref_elem_size(bytecode: &DecodedBytecode, href: &ash_core::types::HLType) -> i32 {
    let kind = if href.kind == hl::hl_type_kind_HREF {
        href.tparam
            .as_ref()
            .and_then(|t| bytecode.types.get(t.0))
            .map(|t| t.kind)
            .unwrap_or(hl::hl_type_kind_HVOID)
    } else {
        hl::hl_type_kind_HVOID
    };
    ash_core::layout::array_elem_size(kind)
}

/// The kind a ref of type `href` points at; `HVOID` when it is not a ref.
pub(crate) fn ref_target_kind(
    bytecode: &DecodedBytecode,
    href: &ash_core::types::HLType,
) -> hl::hl_type_kind {
    if href.kind != hl::hl_type_kind_HREF {
        return hl::hl_type_kind_HVOID;
    }
    href.tparam
        .as_ref()
        .and_then(|t| bytecode.types.get(t.0))
        .map(|t| t.kind)
        .unwrap_or(hl::hl_type_kind_HVOID)
}

/// Read a value of `kind` from raw HL memory at `p`, at the width HL gives
/// it there. A register slot is not raw memory; see `ref_targets_register`.
pub(crate) unsafe fn read_raw_kind(p: *const u8, kind: hl::hl_type_kind) -> NanBoxedValue {
    unsafe {
        match kind {
            hl::hl_type_kind_HUI8 => NanBoxedValue::from_i32(p.read_unaligned() as i32),
            hl::hl_type_kind_HUI16 => {
                NanBoxedValue::from_i32((p as *const u16).read_unaligned() as i32)
            }
            hl::hl_type_kind_HI32 => NanBoxedValue::from_i32((p as *const i32).read_unaligned()),
            hl::hl_type_kind_HBOOL => NanBoxedValue::from_bool(p.read_unaligned() != 0),
            hl::hl_type_kind_HF32 => {
                NanBoxedValue::from_f64((p as *const f32).read_unaligned() as f64)
            }
            hl::hl_type_kind_HF64 => NanBoxedValue::from_f64((p as *const f64).read_unaligned()),
            hl::hl_type_kind_HI64 => NanBoxedValue::from_i64((p as *const i64).read_unaligned()),
            _ => match (p as *const usize).read_unaligned() {
                0 => NanBoxedValue::null(),
                raw => NanBoxedValue::from_ptr(raw),
            },
        }
    }
}

/// Write `v` as a value of `kind` to raw HL memory at `p`, at the width HL
/// gives it there.
pub(crate) unsafe fn write_raw_kind(p: *mut u8, kind: hl::hl_type_kind, v: NanBoxedValue) {
    unsafe {
        match kind {
            hl::hl_type_kind_HUI8 => p.write_unaligned(v.as_i32() as u8),
            hl::hl_type_kind_HUI16 => (p as *mut u16).write_unaligned(v.as_i32() as u16),
            hl::hl_type_kind_HI32 => (p as *mut i32).write_unaligned(v.as_i32()),
            hl::hl_type_kind_HBOOL => p.write_unaligned(v.as_bool() as u8),
            hl::hl_type_kind_HF32 => (p as *mut f32).write_unaligned(v.as_f64() as f32),
            hl::hl_type_kind_HF64 => (p as *mut f64).write_unaligned(v.as_f64()),
            hl::hl_type_kind_HI64 => (p as *mut i64).write_unaligned(v.as_i64_lossy()),
            _ => {
                (p as *mut usize).write_unaligned(v.as_ptr());
                crate::barrier::write_barrier(p);
            }
        }
    }
}

fn func_of(targets: &[CallTarget], findex: usize) -> Option<usize> {
    match targets.get(findex) {
        Some(CallTarget::Func(i)) => Some(*i as usize),
        _ => None,
    }
}

/// Index into `bytecode.natives` for a findex, if it names one.
#[inline(always)]
fn native_of(targets: &[CallTarget], findex: usize) -> Option<usize> {
    match targets.get(findex) {
        Some(CallTarget::Native(i)) => Some(*i as usize),
        _ => None,
    }
}

/// findex -> "Class.method", shared by every trace taken from one image.
type NameTable = Rc<HashMap<usize, String>>;
/// The image the cached table was built for, and the table.
type NameTableCache = RefCell<Option<(usize, NameTable)>>;

/// The compiled entry was never entered, so the call may be retried on a lower
/// tier.
///
/// Only failures raised BEFORE control reaches compiled code carry this. One
/// raised after it may have already allocated, mutated a field or written
/// output, and re-running the body would repeat all of it.
#[derive(Debug, Clone)]
pub struct CompiledEntryRefused(pub String);

impl std::fmt::Display for CompiledEntryRefused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for CompiledEntryRefused {}

/// Carries a thrown HL exception value up through the Rust call stack.
/// Distinguishable from other errors so callers can catch it via downcast.
#[derive(Debug, Clone)]
pub struct HLExceptionPropagation {
    value: NanBoxedValue,
    pub message: Option<String>,
    /// Innermost-first call stack, captured where the exception was raised.
    ///
    /// Captured at the throw rather than rendered at the top: by the time an
    /// uncaught exception reaches the CLI the frames it came from have been
    /// popped, and "Uncaught exception: Null access" with nothing else is the
    /// report HashLink users are least able to act on.
    pub stack: Vec<std::sync::Arc<stack::TraceFrame>>,
}

impl std::fmt::Display for HLExceptionPropagation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.message {
            Some(msg) => write!(f, "Uncaught exception: {msg}")?,
            None => write!(f, "Uncaught exception: {:?}", self.value)?,
        }
        for frame in &self.stack {
            write!(f, "\nCalled from {frame}")?;
        }
        Ok(())
    }
}

impl std::error::Error for HLExceptionPropagation {}

mod compare;
mod compiled_entry;
mod instrument;
mod natives;
mod ops;
mod ssa;
pub mod stack;
mod wide_native;

use instrument::CompileBlocking;

use crate::tiering::env_flag;
use crate::tiering::*;
pub use crate::tiering::{
    CallRow, CallSummary, TierMode, TierPreset, TieredConfig, TieredStats, decline_report,
    install_call_counts,
};

struct HlpName<'a>(&'a str);
impl std::fmt::Display for HlpName<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "hlp_{}", self.0)
    }
}

pub struct HLInterpreter {
    /// Global variable store (indexed by global index)
    pub globals: Vec<NanBoxedValue>,
    /// Call stack
    stack: Vec<InterpreterFrame>,
    /// Suspended logical call stacks, keyed by krio fiber id. AIR v2 frames
    /// must follow the fiber that owns their register files rather than the
    /// single OS thread all cooperative Haxe threads share.
    fiber_stacks: HashMap<u32, Vec<InterpreterFrame>>,
    /// Generated-code callers currently suspended inside the lazy JIT stub
    /// bridge. Native unwinding stops at that Rust boundary, so retain the
    /// logical AIR V2 call chain explicitly for HashLink stack APIs.
    jit_bridge_callers: Vec<usize>,
    /// Maximum call stack depth
    max_stack_depth: usize,
    /// Findexes whose tier-1 compile this interpreter has force-proposed when
    /// a live frame enters compiled code, so the proposal is made once per
    /// findex rather than on every future compiled entry.
    llvm_forced: std::collections::HashSet<usize>,
    /// Demand already published for a findex, bit 0 live-frame and bit 1
    /// reached-from-a-looping-frame.
    ///
    /// Indexed by findex rather than hashed: both facts are re-checked on
    /// every interpreted call so the shared set is written exactly once, and
    /// at that rate a hash lookup is itself the cost being avoided.
    demand_local: Vec<u8>,
    /// OSR entries currently attached per findex — the main thread's mirror
    /// of each bead's table. `swap_compiled_with_osr` REPLACES the table, so
    /// an incremental attach must resend the entries already installed; this
    /// is where they are remembered.
    osr_attached: std::collections::HashMap<usize, Vec<OsrEntry>>,
    /// Loop headers seen to be hot, as `(findex, header_pc)`.
    hot_loops: std::collections::HashSet<(usize, usize)>,
    /// Hot headers whose late OSR entry waits for the function's compiled code
    /// to reach `entries`, which only a tick observes.
    late_pending: std::collections::HashSet<(usize, usize)>,
    /// Compiled-only functions whose AIR V2 closure dependencies have been
    /// installed. A closure can escape immediately into a native (sorting is
    /// the canonical case), where a stub sentinel is not a callable address;
    /// this set also breaks recursive closure-dependency cycles.
    compiled_only_deps_ready: std::collections::HashSet<usize>,

    /// Argument buffers, recycled the same way as [`Self::reg_pool`].
    ///
    /// `StepResult::Call` owns its arguments, so every call above arity zero
    /// used to malloc a `Vec` for them and free it on return. The trampoline
    /// hands the buffer back once the callee has copied the arguments into its
    /// own registers, which is the only span they need to survive.
    arg_pool: Vec<Vec<NanBoxedValue>>,

    /// Register buffers from finished frames, ready for the next call.
    ///
    /// Calls nest, so buffers come back in the order they were handed out and
    /// the depth of this stack is the depth of the call stack -- it cannot run
    /// away. Frames discarded by an exception unwind are reclaimed too; missing
    /// them would only cost a malloc, but the unwind path is where a long-lived
    /// program would otherwise leak its whole call depth of buffers.
    reg_pool: Vec<Vec<NanBoxedValue>>,
    /// Functions decoded by chunk whose first call this interpreter has
    /// made. See [`Self::call_body`].
    called_large: std::collections::HashSet<usize>,
    /// What a host registered into the program this interpreter was built
    /// for, so `enable_reload` can give the same registrations to the copy
    /// it decodes from disk.
    host_modules: Vec<ash_core::host_module::RegisteredModule>,

    /// findex → what to run, as a dense table.
    ///
    /// This was two `HashMap<usize, usize>`, consulted on every call: the
    /// interpreter paid a hash and a probe to answer a question about a dense
    /// integer. findexes number the functions and natives of one module
    /// consecutively, so an indexed load answers it instead. See
    /// [`CallTarget`].
    targets: Vec<CallTarget>,
    /// Compiled code address → findex, for closures built by compiled code.
    ///
    /// The JIT lowers `StaticClosure`/`InstanceClosure` by loading
    /// `functions_ptrs[findex]` at run time, so a closure a compiled function
    /// allocates carries whatever that slot held — the real entry address once
    /// the callee is promoted, not the `findex + 1` stub sentinel the
    /// interpreter stores. Handed such a closure, the interpreter has to walk
    /// back from the address to the findex, and `functions_ptrs` is the table
    /// the JIT read it from.
    ///
    /// Filled on miss by scanning that table, and never invalidated: a cached
    /// entry stays true because an address only ever belonged to one findex.
    ///
    /// The TABLE, though, overwrites rather than accumulates -- a tier-1
    /// install replaces the tier-0 address in the slot -- so an address that
    /// was never scanned before it was replaced cannot be recovered from it.
    /// Every slot is therefore indexed on the first miss, which captures the
    /// addresses installed so far, and re-promotion adds the new address on
    /// the next miss while the old one remains cached from before.
    code_addr_findex: HashMap<usize, usize>,
    /// Hot-reloaded bytecode (replaces the original for function lookup).
    /// Leaked to 'static so it can be passed to interpret_loop without borrow conflicts.
    reloaded_bytecode: Option<&'static ash_core::bytecode::DecodedBytecode>,
    /// AIR v2 optimized bodies, filled on first execution of each function.
    /// Inert unless `ASH_AIR=v2-serialize` (debug builds only); see `crate::air`.
    air: AirCache,
    /// AIR v2 SSA bodies executed directly, filled on first execution of each
    /// function. This is the default path; see `crate::ssa`.
    ssa: SsaCache,
    /// Per-native resolved function pointer cache (indexed by native array
    /// index). Backed by the process-global symbol table on first miss;
    /// kills the per-call format!/table-lock on the native hot path.
    native_fn_cache: Vec<*mut c_void>,
    /// Per native: the host's context word, filled beside the pointer.
    native_ctx_cache: Vec<usize>,
    /// Per native: whether the host takes the arguments as a record
    /// (`native_lib::HostNative::record`), filled beside the pointer.
    native_record_cache: Vec<bool>,
    /// C-level type structures for native function interop
    c_type_factory: CTypeFactory,
    /// Resolved stdlib function pointer: hlp_alloc_obj
    fn_alloc_obj: *mut c_void,
    /// Resolved stdlib function pointer: hlp_get_obj_rt
    fn_get_obj_rt: *mut c_void,
    /// Resolved stdlib function pointer: hlp_make_dyn
    fn_make_dyn: *mut c_void,
    /// Resolved stdlib function pointer: hlp_note_throw_site
    fn_note_throw_site: *mut c_void,
    /// Resolved stdlib function pointer: hlp_alloc_array
    fn_alloc_array: *mut c_void,
    /// HashLink's sentinel body for closures created by hlp_make_var_args.
    fn_fun_var_args: *mut c_void,
    /// The `fun` of every closure over a native by record
    /// (`native_lib::RecordClosure`).
    fn_fun_record: *mut c_void,
    /// Resolved stdlib function pointer: hlp_alloc_enum
    fn_alloc_enum: *mut c_void,
    /// Resolved stdlib function pointer: hlp_alloc_dynobj
    fn_alloc_dynobj: *mut c_void,
    /// Resolved stdlib function pointer: hlp_alloc_virtual
    fn_alloc_virtual: *mut c_void,
    /// Resolve an object to HashLink's canonical `vvirtual` representation.
    fn_to_virtual: *mut c_void,
    /// Boxed virtual dispatch for implementation/interface signature mismatches.
    fn_vcall_dyn: *mut c_void,
    /// Resolved stdlib function pointer: hlp_alloc_closure_void
    fn_alloc_closure_void: *mut c_void,
    /// Resolved stdlib function pointer: hlp_alloc_closure_ptr (bound closures)
    fn_alloc_closure_ptr: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_getd
    fn_dyn_getd: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_getf
    fn_dyn_getf: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_geti64
    fn_dyn_geti64: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_geti
    fn_dyn_geti: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_getp
    fn_dyn_getp: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_castp (for SafeCast)
    fn_dyn_castp: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_setd
    fn_dyn_setd: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_setf
    fn_dyn_setf: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_seti64
    fn_dyn_seti64: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_seti
    fn_dyn_seti: *mut c_void,
    /// Resolved stdlib function pointer: hlp_dyn_setp
    fn_dyn_setp: *mut c_void,
    /// Resolved stdlib function pointer: hlp_hash_gen
    fn_hash_gen: *mut c_void,
    /// Resolved stdlib function pointer: hlp_setup_trap_jit (setjmp trap for native throws)
    fn_setup_trap_jit: *mut c_void,
    /// Resolved stdlib function pointer: hlp_remove_trap_jit (pop native trap after success)
    fn_remove_trap_jit: *mut c_void,
    /// Resolved stdlib function pointer: hlp_get_exc_value (interpreter exception recovery)
    fn_get_exc_value: *mut c_void,
    /// Resolved stdlib function pointer: hlp_clear_exc_value (clears exc_value after recovery)
    fn_clear_exc_value: *mut c_void,
    /// Resolved stdlib function pointer: hlp_obj_get_field (reads dynamic object fields)
    fn_obj_get_field: *mut c_void,
    /// Resolved stdlib function pointer: hlp_value_to_string (for readable exception messages)
    fn_value_to_string: *mut c_void,
    /// Resolved stdlib function pointer: hlp_type_name (runtime type name lookup)
    fn_type_name: *mut c_void,
    /// Resolved stdlib function pointer: hlp_type_str, upstream's
    /// `hl_type_str`. Names every type, primitives included ("i32",
    /// "hl.types.ArrayBytes_Int"), and is what compiled code puts in a
    /// "Can't cast X to Y" message -- so the interpreter's reads the same.
    fn_type_str: *mut c_void,
    /// Resolved stdlib function pointer: hlp_gc_clear_scan_roots
    fn_gc_clear_scan_roots: *mut c_void,
    /// Resolved stdlib function pointer: hlp_gc_add_scan_root
    fn_gc_add_scan_root: *mut c_void,
    /// Batched replacement for clear+add-per-frame+done. See
    /// `sync_gc_scan_roots`.
    fn_gc_set_scan_roots: *mut c_void,
    /// Reused across publishes so building the range list allocates once.
    scan_range_buf: Vec<(usize, usize)>,
    /// How many entries of `scan_range_buf` precede this stack's frames, so a
    /// call can append and a return truncate. See `scan_roots_push_frame`.
    scan_prefix_len: usize,
    /// `wide_call_args` capacity when the prefix was last built; a change
    /// means its address may have moved and the prefix must be rebuilt.
    scan_wide_cap: usize,
    /// Length of the published range table, at an address the collector holds.
    /// Boxed so it does not move when the interpreter does.
    scan_len: Box<usize>,
    /// `hlp_gc_set_scan_roots_live`, handed the table and length once.
    fn_gc_set_scan_roots_live: *mut c_void,
    /// Whether the collector already holds the live view.
    scan_live_published: bool,
    /// Marshaled arguments for a call too wide for the inline array in
    /// `call_compiled_function`. Reused, and published to the collector by
    /// `sync_gc_scan_roots` over its whole capacity: boxing a Dynamic
    /// allocates, so a value written here has to already sit inside a
    /// registered range or a collection landing mid-marshal frees it. A plain
    /// local `Vec` is invisible to the collector — its buffer is in neither a
    /// published range nor a GC block.
    wide_call_args: Vec<NanBoxedValue>,
    /// Raw argument words for the same call, in the encoding the backend's
    /// uniform entry decodes. Reused so a wide call allocates nothing.
    wide_call_words: Vec<i64>,
    /// c_type pointers for the primitive kinds, resolved once, used to BOX a
    /// value entering a Dynamic slot. std's `hlt_i32()` and friends are plain
    /// Rust fns rather than `#[no_mangle]` exports, so the native resolver
    /// cannot find them; the bytecode's own type table always carries these
    /// kinds instead. Plain fields rather than a map so they can be copied
    /// out before a `frame` borrow is taken.
    prim_t_i32: *mut c_void,
    prim_t_i64: *mut c_void,
    prim_t_f64: *mut c_void,
    prim_t_bool: *mut c_void,
    prim_t_bytes: *mut c_void,
    prim_t_dyn: *mut c_void,
    /// Resolved stdlib function pointer: hlp_gc_scan_roots_done
    fn_gc_scan_roots_done: *mut c_void,
    /// Resolved stdlib function pointer: hlp_gc_set_stack_top
    fn_gc_set_stack_top: *mut c_void,
    /// Resolved stdlib function pointer: hlp_gc_set_globals
    fn_gc_set_globals: *mut c_void,
    /// Cooperative fiber scheduler safe point. Long-running Haxe event loops
    /// do not necessarily call a blocking primitive, so their worker fibers
    /// need bounded turns from the AIR V2 dispatcher itself.
    fn_fiber_poll: *mut c_void,
    /// `hlp_blocking`, used to excuse this thread from a world stop while it
    /// prepares a body. See `CompileBlocking`.
    fn_blocking: *mut c_void,
    /// AIR V2 work units remaining before the next fiber scheduling turn.
    fiber_poll_budget: u32,
    /// Whether GC globals/stack top were initialized for this interpreter.
    gc_runtime_initialized: bool,
    /// Scratch space for decoded raw pointer roots (from NaN-boxed registers).
    /// Cache of UTF-16 null-terminated strings (string index → owned buffer).
    /// HashLink uses UTF-16 internally; bytecode strings are stored as UTF-8 in Rust.
    utf16_strings: HashMap<usize, Vec<u16>>,
    /// Cache of field name hashes (string index → hash value).
    field_hash_cache: HashMap<usize, i32>,
    /// VM-lifetime storage backing every opaque `hl_symbol` token handed to Haxe.
    /// Exception objects resolve these lazily, long after a newer exception may
    /// have replaced the current stack snapshot.
    stack_symbols_interned: std::collections::HashMap<(usize, i32, i32), Box<[u16]>>,
    /// Whether `ASH_STALL_LOG` armed the watchdog, read once so the dispatch
    /// loops branch on a field rather than an atomic.
    stall_armed: bool,
    /// Counts dispatch steps so the stall watchdog is polled cheaply, and so
    /// a report can quote throughput. See `report_stall_if_asked`.
    stall_tick: u32,
    stall_tick_reported: u32,
    stall_reported_at: std::time::Instant,
    /// Opaque `hl_symbol` tokens backing the most recent call-stack query.
    call_stack_symbols: Vec<usize>,
    /// Stack captured at the most recent non-rethrow exception origin.
    exception_stack_symbols: Vec<usize>,
    /// The same frames as `call_stack_symbols`, before they were named.
    call_stack_sites: Vec<stack::TraceSite>,
    /// Those frames, named, as the trace renderer wants them.
    ///
    /// A throw out of compiled code captures here and lands at a native trap
    /// boundary once the longjmp has run, by which point its frames are gone
    /// and the boundary has no bytecode to name them against either. Rendering
    /// at the capture is what lets that boundary report a stack at all.
    call_stack_frames: Vec<std::sync::Arc<stack::TraceFrame>>,
    /// Recursion OSR probes, to throttle entry-build retries.
    recursion_osr_probes: u64,
    /// Optional tiered runtime (hybrid mode).
    tiered_runtime: Option<TieredRuntime>,
}

impl Drop for HLInterpreter {
    fn drop(&mut self) {
        // Beadie's broker drains its whole queue on Drop (Shutdown is FIFO
        // behind any queued compile jobs). Invalidate every bead first so
        // still-queued jobs fail the mark_compiling gate and are skipped —
        // no LLVM compiles for a process that is exiting.
        if let Some(tiered) = self.tiered_runtime.as_mut() {
            for bound in tiered.beads.iter().flatten() {
                bound.bead().invalidate();
            }
        }
    }
}

impl HLInterpreter {
    /// Report how wide the program's call signatures get, so the two
    /// marshalling ceilings can be sized against a real workload rather than
    /// guessed: `call_compiled_function` for promoted bytecode functions and
    /// `call_native` for HDLL entry points.
    ///
    /// Set `ASH_DUMP_ARITY=1`. Prints once, before anything runs.
    fn dump_arity_report(bytecode: &DecodedBytecode) {
        // Alias-typed, never a fixed-width integer: bindgen gives
        // `hl_type_kind` u32 under clang and i32 under MSVC.
        let arity_of = |type_idx: usize| -> Option<Vec<hl::hl_type_kind>> {
            bytecode.types[type_idx]
                .fun
                .as_ref()
                .map(|f| f.args.iter().map(|a| bytecode.types[a.0].kind).collect())
        };
        let report = |label: &str, limit: usize, rows: Vec<(String, Vec<hl::hl_type_kind>)>| {
            let mut hist = std::collections::BTreeMap::<usize, usize>::new();
            for (_, kinds) in &rows {
                *hist.entry(kinds.len()).or_default() += 1;
            }
            let max = hist.keys().copied().max().unwrap_or(0);
            eprintln!(
                "[arity] {label}: {} entries, max {max} args, bridge limit {limit}",
                rows.len()
            );
            let widest: Vec<String> = hist
                .iter()
                .rev()
                .take(6)
                .map(|(n, c)| format!("{n}:{c}"))
                .collect();
            eprintln!(
                "[arity] {label}: widest buckets (args:count) {}",
                widest.join(" ")
            );
            // List the widest signatures whether or not they clear the limit:
            // a shape just under it still has to be marshalled, and the float
            // dispatcher's coverage is per-shape, not per-arity.
            let mut over: Vec<&(String, Vec<hl::hl_type_kind>)> = rows
                .iter()
                .filter(|(_, k)| k.len() > limit.min(8))
                .collect();
            over.sort_by_key(|(_, k)| std::cmp::Reverse(k.len()));
            for (name, kinds) in over.iter().take(40) {
                let ks: Vec<String> = kinds.iter().map(|k| format!("{k}")).collect();
                eprintln!(
                    "[arity] {label}: OVER {:>2} args {name} kinds=[{}]",
                    kinds.len(),
                    ks.join(",")
                );
            }
            eprintln!("[arity] {label}: {} over the limit", over.len());
        };

        report(
            "bytecode",
            8,
            bytecode
                .functions
                .iter()
                .filter_map(|f| arity_of(f.type_.0).map(|k| (f.name().to_string(), k)))
                .collect(),
        );
        report(
            "native",
            12,
            bytecode
                .natives
                .iter()
                .filter_map(|n| arity_of(n.type_.0).map(|k| (format!("{}@{}", n.lib, n.name), k)))
                .collect(),
        );
    }

    pub fn new(bytecode: &DecodedBytecode, native_resolver: &NativeFunctionResolver) -> Self {
        if env_flag!("ASH_DUMP_ARITY") {
            Self::dump_arity_report(bytecode);
        }
        // Build the dense findex table. Sized to the largest findex actually
        // seen rather than to functions.len() + natives.len(): the two share
        // one numbering, and nothing guarantees it has no gaps.
        let max_findex = bytecode
            .functions
            .iter()
            .map(|f| f.findex)
            .chain(bytecode.natives.iter().map(|n| n.findex))
            .max()
            .unwrap_or(-1);
        let mut targets = vec![CallTarget::Missing; (max_findex + 1).max(0) as usize];
        for (i, f) in bytecode.functions.iter().enumerate() {
            targets[f.findex as usize] = CallTarget::Func(i as u32);
        }
        for (i, n) in bytecode.natives.iter().enumerate() {
            targets[n.findex as usize] = CallTarget::Native(i as u32);
        }

        // Initialize globals
        let globals = vec![NanBoxedValue::null(); bytecode.globals.len()];

        // Create C-level type structures for native interop
        let c_type_factory = CTypeFactory::new(bytecode);
        // Resolved once: see `box_for_dynamic_slot`.
        let mut c_type_factory = c_type_factory;
        let find_prim = |f: &mut CTypeFactory, k: hl::hl_type_kind| -> usize {
            match bytecode.types.iter().position(|t| t.kind == k) {
                Some(i) => f.get(i) as usize,
                None => 0,
            }
        };
        let prim_t_i32 = find_prim(&mut c_type_factory, hl::hl_type_kind_HI32);
        let prim_t_i64 = find_prim(&mut c_type_factory, hl::hl_type_kind_HI64);
        let prim_t_f64 = find_prim(&mut c_type_factory, hl::hl_type_kind_HF64);
        let prim_t_bool = find_prim(&mut c_type_factory, hl::hl_type_kind_HBOOL);
        let prim_t_bytes = find_prim(&mut c_type_factory, hl::hl_type_kind_HBYTES);
        let prim_t_dyn = find_prim(&mut c_type_factory, hl::hl_type_kind_HDYN);

        // How a dynamic write to a null object should fail is a property of
        // the PROGRAM, not of the runtime: bytecode built with debug info is
        // being debugged, so it gets HashLink's throw and the trace that now
        // comes with it; bytecode built for release has no trace to give, so
        // the write is dropped rather than killing a shipped game. The
        // runtime owns the switch because the AOT path has no interpreter.
        if let Ok(set_policy) = native_resolver.resolve_function("std", "hlp_set_null_write_raises")
            && !set_policy.is_null()
        {
            type FnPolicy = unsafe extern "C" fn(bool);
            unsafe {
                std::mem::transmute::<*mut std::ffi::c_void, FnPolicy>(set_policy)(
                    bytecode.has_debug,
                )
            };
        }

        // Resolve internal stdlib function pointers for object operations
        let fn_alloc_obj = native_resolver
            .resolve_function("std", "hlp_alloc_obj")
            .unwrap_or(std::ptr::null_mut());
        let fn_get_obj_rt = native_resolver
            .resolve_function("std", "hlp_get_obj_rt")
            .unwrap_or(std::ptr::null_mut());
        let fn_make_dyn = native_resolver
            .resolve_function("std", "hlp_make_dyn")
            .unwrap_or(std::ptr::null_mut());
        let fn_note_throw_site = native_resolver
            .resolve_function("std", "hlp_note_throw_site")
            .unwrap_or(std::ptr::null_mut());
        let fn_alloc_array = native_resolver
            .resolve_function("std", "hlp_alloc_array")
            .unwrap_or(std::ptr::null_mut());
        let fn_fun_var_args = native_resolver
            .resolve_function("std", "_fun_var_args")
            .unwrap_or(std::ptr::null_mut());
        let fn_fun_record = native_resolver
            .resolve_function("std", "_fun_record")
            .unwrap_or(std::ptr::null_mut());
        let fn_alloc_enum = native_resolver
            .resolve_function("std", "hlp_alloc_enum")
            .unwrap_or(std::ptr::null_mut());
        let fn_alloc_dynobj = native_resolver
            .resolve_function("std", "hlp_alloc_dynobj")
            .unwrap_or(std::ptr::null_mut());
        let fn_alloc_virtual = native_resolver
            .resolve_function("std", "hlp_alloc_virtual")
            .unwrap_or(std::ptr::null_mut());
        let fn_to_virtual = native_resolver
            .resolve_function("std", "hl_to_virtual")
            .unwrap_or(std::ptr::null_mut());
        let fn_vcall_dyn = native_resolver
            .resolve_function("std", "hlp_vcall_dyn")
            .unwrap_or(std::ptr::null_mut());
        let fn_alloc_closure_void = native_resolver
            .resolve_function("std", "hlp_alloc_closure_void")
            .unwrap_or(std::ptr::null_mut());
        let fn_alloc_closure_ptr = native_resolver
            .resolve_function("std", "hlp_alloc_closure_ptr")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_getd = native_resolver
            .resolve_function("std", "hlp_dyn_getd")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_getf = native_resolver
            .resolve_function("std", "hlp_dyn_getf")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_geti64 = native_resolver
            .resolve_function("std", "hlp_dyn_geti64")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_geti = native_resolver
            .resolve_function("std", "hlp_dyn_geti")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_getp = native_resolver
            .resolve_function("std", "hlp_dyn_getp")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_castp = native_resolver
            .resolve_function("std", "hlp_dyn_castp")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_setd = native_resolver
            .resolve_function("std", "hlp_dyn_setd")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_setf = native_resolver
            .resolve_function("std", "hlp_dyn_setf")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_seti64 = native_resolver
            .resolve_function("std", "hlp_dyn_seti64")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_seti = native_resolver
            .resolve_function("std", "hlp_dyn_seti")
            .unwrap_or(std::ptr::null_mut());
        let fn_dyn_setp = native_resolver
            .resolve_function("std", "hlp_dyn_setp")
            .unwrap_or(std::ptr::null_mut());
        let fn_hash_gen = native_resolver
            .resolve_function("std", "hlp_hash_gen")
            .unwrap_or(std::ptr::null_mut());
        let fn_setup_trap_jit = native_resolver
            .resolve_function("std", "hlp_setup_trap_jit")
            .unwrap_or(std::ptr::null_mut());
        let fn_remove_trap_jit = native_resolver
            .resolve_function("std", "hlp_remove_trap_jit")
            .unwrap_or(std::ptr::null_mut());
        let fn_get_exc_value = native_resolver
            .resolve_function("std", "hlp_get_exc_value")
            .unwrap_or(std::ptr::null_mut());
        let fn_clear_exc_value = native_resolver
            .resolve_function("std", "hlp_clear_exc_value")
            .unwrap_or(std::ptr::null_mut());
        let fn_obj_get_field = native_resolver
            .resolve_function("std", "hlp_obj_get_field")
            .unwrap_or(std::ptr::null_mut());
        let fn_value_to_string = native_resolver
            .resolve_function("std", "hlp_value_to_string")
            .unwrap_or(std::ptr::null_mut());
        let fn_type_name = native_resolver
            .resolve_function("std", "hlp_type_name")
            .unwrap_or(std::ptr::null_mut());
        let fn_type_str = native_resolver
            .resolve_function("std", "hlp_type_str")
            .unwrap_or(std::ptr::null_mut());
        let fn_gc_clear_scan_roots = native_resolver
            .resolve_function("std", "hlp_gc_clear_scan_roots")
            .unwrap_or(std::ptr::null_mut());
        let fn_gc_scan_roots_done = native_resolver
            .resolve_function("std", "hlp_gc_scan_roots_done")
            .unwrap_or(std::ptr::null_mut());
        let fn_gc_add_scan_root = native_resolver
            .resolve_function("std", "hlp_gc_add_scan_root")
            .unwrap_or(std::ptr::null_mut());
        let fn_gc_set_scan_roots_live = native_resolver
            .resolve_function("std", "hlp_gc_set_scan_roots_live")
            .unwrap_or(std::ptr::null_mut());
        if crate::frame::stale_check() {
            let probe = |name: &str| {
                native_resolver
                    .resolve_function("std", name)
                    .unwrap_or(std::ptr::null_mut()) as usize
            };
            crate::frame::install_probes(crate::frame::StaleProbes {
                collections: probe("hlp_gc_collections"),
                line_recycled_at: probe("hlp_gc_line_recycled_at"),
                allocation_start: probe("hlp_gc_allocation_start"),
                allocation_code: probe("hlp_gc_allocation_code"),
                object_type_name: probe("hlp_gc_object_type_name"),
            });
        }
        let fn_gc_set_scan_roots = native_resolver
            .resolve_function("std", "hlp_gc_set_scan_roots")
            .unwrap_or(std::ptr::null_mut());
        let fn_gc_set_stack_top = native_resolver
            .resolve_function("std", "hlp_gc_set_stack_top")
            .unwrap_or(std::ptr::null_mut());
        let fn_gc_set_globals = native_resolver
            .resolve_function("std", "hlp_gc_set_globals")
            .unwrap_or(std::ptr::null_mut());
        let fn_fiber_poll = native_resolver
            .resolve_function("std", "hlp_fiber_poll")
            .unwrap_or(std::ptr::null_mut());
        let fn_blocking = native_resolver
            .resolve_function("std", "hlp_blocking")
            .unwrap_or(std::ptr::null_mut());
        HLInterpreter {
            globals,
            stack: Vec::with_capacity(64),
            fiber_stacks: HashMap::new(),
            jit_bridge_callers: Vec::new(),
            max_stack_depth: 1000,
            llvm_forced: std::collections::HashSet::new(),
            demand_local: Vec::new(),
            targets,
            code_addr_findex: HashMap::new(),
            reg_pool: Vec::new(),
            called_large: std::collections::HashSet::new(),
            host_modules: bytecode.host_modules.clone(),
            arg_pool: Vec::new(),
            osr_attached: std::collections::HashMap::new(),
            hot_loops: std::collections::HashSet::new(),
            late_pending: std::collections::HashSet::new(),
            compiled_only_deps_ready: std::collections::HashSet::new(),
            reloaded_bytecode: None,
            air: AirCache::default(),
            ssa: SsaCache::default(),
            native_fn_cache: vec![std::ptr::null_mut(); bytecode.natives.len()],
            native_ctx_cache: vec![0; bytecode.natives.len()],
            native_record_cache: vec![false; bytecode.natives.len()],
            c_type_factory,
            fn_alloc_obj,
            fn_get_obj_rt,
            fn_make_dyn,
            fn_note_throw_site,
            fn_alloc_array,
            fn_fun_var_args,
            fn_fun_record,
            fn_alloc_enum,
            fn_alloc_dynobj,
            fn_alloc_virtual,
            fn_to_virtual,
            fn_vcall_dyn,
            fn_alloc_closure_void,
            fn_alloc_closure_ptr,
            fn_dyn_getd,
            fn_dyn_getf,
            fn_dyn_geti64,
            fn_dyn_geti,
            fn_dyn_getp,
            fn_dyn_castp,
            fn_dyn_setd,
            fn_dyn_setf,
            fn_dyn_seti64,
            fn_dyn_seti,
            fn_dyn_setp,
            fn_hash_gen,
            fn_setup_trap_jit,
            fn_remove_trap_jit,
            fn_get_exc_value,
            fn_clear_exc_value,
            fn_obj_get_field,
            fn_value_to_string,
            fn_type_name,
            fn_type_str,
            fn_gc_clear_scan_roots,
            fn_gc_add_scan_root,
            fn_gc_set_scan_roots,
            scan_range_buf: Vec::new(),
            scan_prefix_len: 0,
            scan_wide_cap: 0,
            scan_len: Box::new(0),
            fn_gc_set_scan_roots_live,
            scan_live_published: false,
            wide_call_args: Vec::new(),
            wide_call_words: Vec::new(),
            prim_t_i32: prim_t_i32 as *mut c_void,
            prim_t_i64: prim_t_i64 as *mut c_void,
            prim_t_f64: prim_t_f64 as *mut c_void,
            prim_t_bool: prim_t_bool as *mut c_void,
            prim_t_bytes: prim_t_bytes as *mut c_void,
            prim_t_dyn: prim_t_dyn as *mut c_void,
            fn_gc_scan_roots_done,
            fn_gc_set_stack_top,
            fn_gc_set_globals,
            fn_fiber_poll,
            fn_blocking,
            fiber_poll_budget: FIBER_POLL_WORK,
            gc_runtime_initialized: false,
            utf16_strings: HashMap::new(),
            field_hash_cache: HashMap::new(),
            stack_symbols_interned: std::collections::HashMap::new(),
            stall_armed: std::env::var_os("ASH_STALL_LOG").is_some(),
            stall_tick: 0,
            stall_tick_reported: 0,
            stall_reported_at: std::time::Instant::now(),
            call_stack_symbols: Vec::new(),
            exception_stack_symbols: Vec::new(),
            call_stack_sites: Vec::new(),
            call_stack_frames: Vec::new(),
            recursion_osr_probes: 0,
            tiered_runtime: None,
        }
    }

    /// Let the program at `hl_path` reload in place: the walker lowers
    /// without inlining, so a frame it keeps across a reload calls the new
    /// bodies; the reload context holds the program as loaded and the
    /// function table as it is now; the standard library gets the path
    /// for `hl.Api.checkReload` and the callback that flags a reload. A
    /// host flags one with `ash_core::reload::stage_reload`, and the
    /// interpreter applies it when it next returns from a native call.
    /// `enable_tiered` calls this under `TieredConfig::hot_reload`; a
    /// program without tiers calls it itself.
    pub fn enable_reload(
        &mut self,
        hl_path: &Path,
        native_resolver: &NativeFunctionResolver,
    ) -> Result<()> {
        ash_core::air_pipeline::set_hot_reload(true);
        // Register the bytecode path for hot-reload mtime detection
        match native_resolver.resolve_function("std", "hlp_setup_reload_check") {
            Ok(setup_fn) => {
                let path_str = hl_path.to_string_lossy();
                let mut utf16: Vec<u16> = path_str.encode_utf16().collect();
                utf16.push(0);
                type FnSetup = unsafe extern "C" fn(*const u16);
                let setup: FnSetup = unsafe { std::mem::transmute(setup_fn) };
                unsafe { setup(utf16.as_ptr()) };
            }
            Err(e) => {
                eprintln!(
                    "[hot-reload] warning: could not register reload check: {}",
                    e
                );
            }
        }
        // The function table as it is now, sized by the program's highest
        // findex, function or native.
        // With the host's registrations, or the baseline every reload is
        // diffed against is a program with fewer natives than the one running.
        let mut old_bc = ash_core::bytecode::BytecodeDecoder::decode(hl_path)?;
        old_bc.register_host_modules_of(&self.host_modules)?;
        let max_findex = old_bc
            .functions
            .iter()
            .map(|f| f.findex as usize)
            .chain(old_bc.natives.iter().map(|n| n.findex as usize))
            .max()
            .map_or(0, |m| m + 1);
        // Room for the functions reloads add. Compiled code reads the module
        // context's tables in place, so they are sized now and never move.
        self.c_type_factory
            .reserve_function_slots(max_findex.max(RELOAD_SPARE_SLOTS));
        let shared = self.shared_handles();
        let module_ctx = shared.module_ctx;
        let fptrs: Vec<*mut std::ffi::c_void> = (0..max_findex)
            .map(|i| unsafe {
                if !module_ctx.is_null() && !(*module_ctx).functions_ptrs.is_null() {
                    *(*module_ctx).functions_ptrs.add(i)
                } else {
                    std::ptr::null_mut()
                }
            })
            .collect();
        ash_core::reload::init_reload_context(hl_path.to_path_buf(), old_bc, fptrs, shared);
        if let Ok(set_cb_fn) = native_resolver.resolve_function("std", "hlp_set_reload_callback") {
            type FnSetCb = unsafe extern "C" fn(unsafe extern "C" fn(*const u16) -> bool);
            let set_cb: FnSetCb = unsafe { std::mem::transmute(set_cb_fn) };
            unsafe { set_cb(ash_core::reload::reload_callback) };
        }
        Ok(())
    }

    pub fn enable_tiered(
        &mut self,
        hl_path: &Path,
        _native_resolver: &NativeFunctionResolver,
        bytecode: &Arc<DecodedBytecode>,
        mut config: TieredConfig,
    ) -> Result<()> {
        if config.tier_mode == TierMode::Off {
            eprintln!("[tiered] disabled (--jit-tier=off)");
            self.tiered_runtime = None;
            return Ok(());
        }
        // Under hot reload every tier runs as usual: both call bytecode
        // functions through their functions_ptrs slots, a reload puts a
        // changed function's slot back on the interpreter, and the tiers
        // are pointed at the new program to promote it again.
        if config.hot_reload {
            self.enable_reload(hl_path, _native_resolver)?;
        }
        config.enabled = true;

        let log_promotions = config.log_promotions;
        #[cfg(feature = "llvm")]
        let hot_reload = config.hot_reload;
        let hl_path = hl_path.to_path_buf();

        let shared = self.shared_handles();
        let globals_data_ptr = shared.globals_data_ptr;
        // Pre-warm the tiered JIT module ON THE MAIN THREAD, before any
        // bytecode runs. Module init GC-allocates (constants via
        // hlp_alloc_obj + hlp_gc_register_root, obj runtimes via
        // hlp_get_obj_rt, enum marks via hlp_init_enum) — doing it lazily on
        // the broker thread mid-program both froze the main thread (GC lock
        // held across the whole multi-second init) and let a broker-side
        // collection scan the wrong stack, reclaiming objects live only in
        // main-thread frames. Compilation itself (pure LLVM + MCJIT
        // finalization) stays on the broker thread, same as before.
        // Startup narration, gated: stderr is compared against an oracle's by
        // the parity harness, and no oracle narrates ash's tiering.
        #[cfg(feature = "llvm")]
        if config.log_promotions {
            eprintln!("[tiered] pre-warming JIT module on main thread (one-time startup cost)...");
        }
        // Global runtime setup: main thread, once, before any module exists.
        // This is the half that cannot move -- it picks and initializes the
        // runtime, dlopens the HDLLs and registers the dynamic-call hook, all
        // process-wide and all ordered against the host's own startup.
        // Everything after it is per-module LLVM work with no global effect,
        // which is what lets the build move off the startup path.
        if let Err(e) = ash_core::runtime_init::prepare_process_globals(
            &hl_path,
            &bytecode.natives,
            &mut NativeFunctionResolver::new(),
        ) {
            eprintln!("[tiered] process-global setup failed: {e}; tier promotion disabled");
        }
        // The LLVM module is built on a BACKGROUND thread: a developer's first
        // measure of a VM is how fast it starts, and this was 4-7ms of LLVM
        // setup ahead of every run on a fresh binary.
        //
        // When it starts depends on the ladder. With Cranelift below it, the
        // first promotion request starts it and the first LLVM compile joins
        // it, so a program that promotes nothing never initialises LLVM, and
        // one that does has the module long before its first LLVM compile.
        // When the first promotion IS an LLVM compile -- compiled-only mode,
        // or an LLVM-only ladder -- it starts now: building it only when that
        // compile arrived left nothing promoting promptly.
        //
        // Safe now that `prepare_process_globals` has run: what remains is
        // LLVM engine creation, native DECLARATIONS and findex tables, none of
        // which allocates through the GC or touches process-global state.
        // Doing it concurrently BEFORE that split raced the global runtime
        // init and truncated programs with no crash to point at.
        // A ladder with only Cranelift on it never compiles with LLVM, so
        // nothing builds the module and a reload has none to rebuild.
        #[cfg(feature = "llvm")]
        let llvm_unreachable = !config.compiled_only && config.tier_mode == TierMode::Cranelift;
        #[cfg(feature = "llvm")]
        let llvm_state = {
            let seed = crate::tiering::LlvmSeed {
                path: hl_path.clone(),
                shared: shared.clone(),
                hot_reload,
                compiled_only: config.compiled_only,
            };
            if config.compiled_only || config.tier_mode == TierMode::Llvm {
                crate::tiering::build_llvm_module(&seed, Arc::clone(bytecode), "ash-jit-prewarm")
            } else if llvm_unreachable {
                LlvmState::Unavailable
            } else {
                LlvmState::Deferred(seed)
            }
        };

        // Beadie owns the per-tier hotness policies and one broker thread per
        // tier. Queue-ahead submits the tier-0 compile job slightly before the
        // threshold so code is ready by the time the function is truly hot;
        // the LLVM tier fires two orders of magnitude later, once a function
        // has proven worth the heavier compile.
        // Compiled-only mode installs tier 0 synchronously on first reach.
        // Keeping the primary broker's threshold unreachable prevents a
        // duplicate asynchronous baseline compile racing that install.
        let threshold = if config.compiled_only {
            u32::MAX
        } else {
            u32::try_from(config.jit_threshold).unwrap_or(u32::MAX)
        };
        let queue_ahead = (threshold / 5).max(1);
        // The LLVM rung was `threshold * 100`, which made the two rungs
        // impossible to tune apart: lowering the LLVM threshold to see whether
        // the top tier pays also dropped Cranelift to promoting on the first
        // call. ASH_TIER1 sets it independently; the default is unchanged, so
        // this is a knob rather than a policy change until a measurement says
        // otherwise.
        // The API value is the source of truth; ASH_TIER1 overrides it so a
        // harness can sweep the rung without rebuilding.
        #[cfg(feature = "llvm")]
        let tier1 = std::env::var("ASH_TIER1")
            .ok()
            .and_then(|v| v.trim().parse::<u32>().ok())
            .unwrap_or_else(|| u32::try_from(config.opt_threshold).unwrap_or(u32::MAX));
        let tier0: Box<dyn HotnessPolicy> =
            Box::new(ThresholdPolicy::new(threshold).queue_ahead(queue_ahead));
        // tier-1 gets the same head start as tier-0. An LLVM compile is the
        // long one, so submitting it only once the count is reached means the
        // code lands after the run that wanted it -- which is what made the
        // rung look unreachable and got a speculative compile bolted on beside
        // it. Queueing ahead is the mechanism for that, and it is the reason
        // the ladder can now carry the top tier by itself.
        #[cfg(feature = "llvm")]
        let tier1_ahead = (tier1 / 5).max(1);
        let policies: Vec<Box<dyn HotnessPolicy>> = match config.tier_mode {
            #[cfg(feature = "llvm")]
            TierMode::Auto => vec![
                tier0,
                Box::new(ThresholdPolicy::new(tier1).queue_ahead(tier1_ahead)),
            ],
            _ => vec![tier0],
        };
        let workers = tier0_workers();
        let adapter = Arc::new(TieredAdapter::with_workers(
            policies,
            beadie::TieredDeoptPolicy::default(),
            workers,
        ));
        if config.log_promotions {
            eprintln!("[tiered] tier0 workers={workers}");
            eprintln!(
                "[tiered] ladder: mode={} tier0={} {}",
                config.tier_mode.name(),
                threshold,
                match config.tier_mode {
                    #[cfg(feature = "llvm")]
                    TierMode::Auto => format!("tier1={} (llvm)", tier1),
                    _ => "single tier".to_string(),
                }
            );
        }

        let published_bytecode = Arc::clone(bytecode);
        // A max_findex of 0 silently disables the functions_ptrs update in
        // install_function_address, and every virtual dispatch from compiled
        // code then falls back to the interpreter bridge.
        let published_max_findex = published_bytecode
            .functions
            .iter()
            .map(|f| f.findex as usize)
            .chain(published_bytecode.natives.iter().map(|n| n.findex as usize))
            .max()
            .map(|m| m + 1)
            .unwrap_or(0);
        let shared_ctx = Arc::new(TieredSharedCtx {
            log_promotions,
            tier_log: log_promotions || std::env::var("ASH_TIER_LOG").is_ok(),
            mode: config.tier_mode,
            compiled_only: config.compiled_only,
            llvm: Mutex::new({
                #[cfg(feature = "llvm")]
                {
                    llvm_state
                }
                #[cfg(not(feature = "llvm"))]
                LlvmState::Unavailable
            }),
            cranelift: Mutex::new(None),
            tables: Mutex::new(crate::tiering::RuntimeTables::of(&shared)),
            arrays: SharedArrayHandles {
                globals_data: globals_data_ptr as usize,
                functions_ptrs: unsafe {
                    if shared.module_ctx.is_null() {
                        0
                    } else {
                        (*shared.module_ctx).functions_ptrs as usize
                    }
                },
            },
            bytecode: Mutex::new(published_bytecode),
            reload_generation: std::sync::atomic::AtomicU64::new(0),
            #[cfg(feature = "llvm")]
            llvm_seed: Mutex::new((hot_reload && !llvm_unreachable).then(|| {
                crate::tiering::LlvmSeed {
                    path: hl_path.clone(),
                    shared: shared.clone(),
                    hot_reload: true,
                    compiled_only: config.compiled_only,
                }
            })),
            #[cfg(feature = "llvm")]
            llvm_stale: std::sync::atomic::AtomicBool::new(false),
            max_findex: std::sync::atomic::AtomicUsize::new(published_max_findex),
            llvm_done: Mutex::new(HashSet::new()),
            llvm_failed: Mutex::new(HashSet::new()),
            hot_loop_pcs: Mutex::new(HashMap::new()),
            live_frame: Mutex::new(std::collections::HashSet::new()),
            called_from_loop: Mutex::new(std::collections::HashSet::new()),
            handoff: Default::default(),
            vtable_slots: Mutex::new(None),
            pending_osr: Mutex::new(HashMap::new()),
            osr_image_regs: Mutex::new(HashMap::new()),
            uniform_entries: Mutex::new(HashMap::new()),
            worker_beads: Mutex::new(HashMap::new()),
            hot_bounds: Mutex::new(HashMap::new()),
            loops_proposed: Mutex::new(HashSet::new()),
            hot_reload: config.hot_reload,
            promotions: Default::default(),
            // Loop iterations before a function is proposed for the top tier.
            // ASH_LOOP_THRESHOLD overrides the configured value; safe at any value.
            loop_threshold: std::env::var("ASH_LOOP_THRESHOLD")
                .ok()
                .and_then(|v| v.parse().ok())
                .or(config.loop_threshold)
                .unwrap_or(config.opt_threshold),
            adapter: Arc::downgrade(&adapter),
            worker_compile_lock: Mutex::new(()),
            worker_closure_deps: Mutex::new(HashMap::new()),
            worker_closure_deps_changed: Condvar::new(),
            attempted: std::sync::atomic::AtomicU64::new(0),
            failed: std::sync::atomic::AtomicU64::new(0),
            cranelift_promotions: std::sync::atomic::AtomicU64::new(0),
            llvm_promotions: std::sync::atomic::AtomicU64::new(0),
        });

        self.tiered_runtime = Some(TieredRuntime {
            config,
            adapter,
            beads: Vec::new(),
            gate_checked: Vec::new(),
            entries: Vec::new(),
            sigs: Vec::new(),
            calls: Vec::new(),
            ledger: CallLedger::default(),
            shared_ctx,
            stats: TieredStats::default(),
            late_entries: None,
        });
        Ok(())
    }

    /// Check the compile-time layout oracle against the runtime's own answers.
    ///
    /// [`ash_core::layout`] exists so field access can become a constant-offset load
    /// instead of a call, which is only safe if it reproduces
    /// `hlp_get_obj_rt` exactly — a disagreement is silent memory corruption
    /// rather than a wrong answer. This forces every `HOBJ`/`HSTRUCT` runtime
    /// object to be built and compares all of them.
    ///
    /// Run via `ASH_VERIFY_LAYOUT=1`. Not on by default: building every runtime
    /// object costs startup time and allocates for types the program may never
    /// touch.
    pub fn verify_layout_oracle(
        &self,
        bytecode: &DecodedBytecode,
        native_resolver: &NativeFunctionResolver,
    ) -> Result<Vec<ash_core::layout::LayoutMismatch>> {
        type GetObjRt = unsafe extern "C" fn(
            *mut ash_core::hl_bindings::hl_type,
        ) -> *mut ash_core::hl_bindings::hl_runtime_obj;
        let addr = native_resolver
            .resolve_function("std", "hlp_get_obj_rt")
            .map_err(|e| anyhow!("cannot verify layout without hlp_get_obj_rt: {e}"))?;
        let get_obj_rt: GetObjRt = unsafe { std::mem::transmute(addr) };

        Ok(unsafe {
            ash_core::layout::verify_against_runtime(&bytecode.types, |ti| {
                let t = self.c_type_factory.get(ti);
                if t.is_null() {
                    return None;
                }
                Some(get_obj_rt(t))
            })
        })
    }

    /// Stop promoting, and wait out any compile already running.
    ///
    /// Call once the entrypoint has returned, before the process exits. LLVM
    /// registers its own `atexit` handlers, and they tear down state a
    /// promotion in flight is still using: observed as a SIGSEGV inside
    /// `SelectionDAGISel` on the broker while the main thread sat in
    /// `~GDBJITRegistrationListener`, roughly one free_call run in thirty.
    ///
    /// Only stops what has not started. A compile already running is left
    /// alone and ended with the process, which is sound because the caller
    /// leaves through `_exit` -- no `atexit` handler runs, so nothing is torn
    /// down underneath it. Waiting for it instead costs the rest of the
    /// compile for a result nothing can call.
    pub fn quiesce_promotions(&self) {
        retier_abandon();
    }

    /// How each function's calls split around the arrival of its compiled code, from what
    /// the interpreter dispatched. `None` when the run has no tiered runtime.
    pub fn call_summary(&self) -> Option<CallSummary> {
        let t = self.tiered_runtime.as_ref()?;
        Some(t.ledger.summary(&t.calls, t.config.jit_threshold))
    }

    pub fn tiered_stats(&self) -> Option<TieredStats> {
        use std::sync::atomic::Ordering;
        self.tiered_runtime.as_ref().map(|t| {
            let mut stats = t.stats.clone();
            stats.attempted_promotions += t.shared_ctx.attempted.load(Ordering::Relaxed);
            stats.failed_promotions += t.shared_ctx.failed.load(Ordering::Relaxed);
            stats.cranelift_promotions = t.shared_ctx.cranelift_promotions.load(Ordering::Relaxed);
            stats.llvm_promotions = t.shared_ctx.llvm_promotions.load(Ordering::Relaxed);
            stats
        })
    }

    #[inline(always)]
    fn current_stack_addr() -> usize {
        // Portable stack probe: address of a local variable approximates current SP.
        let marker = 0u8;
        (&marker as *const u8) as usize
    }

    /// Get the base (highest address) of the current thread's stack.
    /// Used for GC conservative scanning — scans from stack base down to current SP.
    fn thread_stack_base() -> usize {
        #[cfg(any(target_os = "macos", target_os = "ios"))]
        {
            unsafe {
                let thread = libc::pthread_self();
                let addr = libc::pthread_get_stackaddr_np(thread) as usize;
                if addr != 0 {
                    return addr;
                }
            }
        }
        // Android is its own `target_os`. An app thread's stack is small, so
        // the guess below would send the collector past its end.
        #[cfg(any(target_os = "linux", target_os = "android"))]
        {
            // pthread_getattr_np, NOT pthread_attr_init: init creates a
            // FRESH default attr whose stack fields are null, so the old
            // code returned 0 — which zeroed stack_top, which disabled
            // every triggered collection (only the exhaustion backstop ever
            // ran: mandelbrot parked at 590MB RSS) AND skipped the
            // conservative machine-stack scan entirely on Linux, a
            // soundness hole the short corpus only survived because interp
            // snapshots and globals happened to cover it.
            unsafe {
                let mut attr: libc::pthread_attr_t = std::mem::zeroed();
                if libc::pthread_getattr_np(libc::pthread_self(), &mut attr) == 0 {
                    let mut stack_addr: *mut libc::c_void = std::ptr::null_mut();
                    let mut stack_size: libc::size_t = 0;
                    let ok = libc::pthread_attr_getstack(&attr, &mut stack_addr, &mut stack_size)
                        == 0
                        && !stack_addr.is_null()
                        && stack_size != 0;
                    libc::pthread_attr_destroy(&mut attr);
                    if ok {
                        // getstack returns the LOWEST address; the top is
                        // base + size (stacks grow down).
                        return stack_addr as usize + stack_size;
                    }
                }
            }
        }
        #[cfg(windows)]
        {
            // Ask the OS rather than fabricate. A default Windows stack is
            // 1 MB, so the 8 MB guess below lands far past the guard page and
            // the conservative scan walks unmapped memory -- an access
            // violation at whatever moment the next collection happens to
            // come, which is why it presents as a crash at a random time
            // rather than a reproducible one.
            unsafe {
                let mut low: usize = 0;
                let mut high: usize = 0;
                windows_sys::Win32::System::Threading::GetCurrentThreadStackLimits(
                    &mut low, &mut high,
                );
                if high != 0 {
                    return high;
                }
            }
        }
        // Fallback: use a high local address
        Self::current_stack_addr() + 8 * 1024 * 1024 // assume 8MB stack
    }

    fn ensure_gc_runtime_initialized(&mut self) {
        if self.gc_runtime_initialized {
            return;
        }
        if self.fn_gc_set_globals.is_null() || self.fn_gc_set_stack_top.is_null() {
            return;
        }
        // The whole array, spare slots included: a reload fills them.
        let (globals_ptr, _) = self.c_type_factory.globals_data();
        let globals_len = self.c_type_factory.global_slots();
        if globals_ptr.is_null() {
            return;
        }
        type FnSetGlobals = unsafe extern "C" fn(*const *mut c_void, usize);
        type FnSetStackTop = unsafe extern "C" fn(usize);
        let set_globals: FnSetGlobals = unsafe { std::mem::transmute(self.fn_gc_set_globals) };
        let set_stack_top: FnSetStackTop = unsafe { std::mem::transmute(self.fn_gc_set_stack_top) };
        unsafe {
            set_globals(globals_ptr as *const *mut c_void, globals_len);
            // Set stack top to the thread's stack base (highest address),
            // not the current frame. On ARM/x86 stacks grow downward,
            // so the GC scans from stack_top down to current SP.
            let stack_top = Self::thread_stack_base();
            set_stack_top(stack_top);
        }
        self.gc_runtime_initialized = true;
    }

    /// Publish the frame just pushed, without revisiting the ones below it.
    ///
    /// The full rebuild leaves this stack's frames as a suffix of
    /// `scan_range_buf`, so a call appends one range and a return drops one.
    /// Falls back to the full rebuild whenever the prefix could have moved --
    /// a fiber switch replaces the stack wholesale, and a grown
    /// `wide_call_args` has a new address.
    fn scan_roots_push_frame(&mut self) {
        if self.fn_gc_set_scan_roots.is_null()
            || self.wide_call_args.capacity() != self.scan_wide_cap
        {
            self.sync_gc_scan_roots();
            return;
        }
        let Some(frame) = self.stack.last() else {
            self.sync_gc_scan_roots();
            return;
        };
        let regs = frame.registers.as_slice();
        if regs.is_empty() {
            return;
        }
        let entry = (regs.as_ptr() as usize, std::mem::size_of_val(regs));
        // Growing would move the table the collector is reading, so hand that
        // case back to the full rebuild, which re-reserves and re-publishes.
        if self.scan_range_buf.len() == self.scan_range_buf.capacity() {
            self.sync_gc_scan_roots();
            return;
        }
        self.scan_range_buf.push(entry);
        if self.scan_live_published {
            // The entry is written before the length that reveals it, and a
            // world stop only lands at a safepoint -- never between the two.
            *self.scan_len = self.scan_range_buf.len();
            return;
        }
        type FnSet = unsafe extern "C" fn(*const (usize, usize), usize);
        let set: FnSet = unsafe { std::mem::transmute(self.fn_gc_set_scan_roots) };
        unsafe { set(self.scan_range_buf.as_ptr(), self.scan_range_buf.len()) };
    }

    /// The root table the collector reads, published if it is not already
    /// live. Frame pushes and pops keep the live table current, so a call
    /// into code that can collect needs no rebuild unless the table was
    /// never published or the wide-argument buffer moved. The rebuild
    /// re-registers the table under the GC lock and the mutator lock, which
    /// on a call-heavy program is most of what the runtime did per call.
    fn ensure_scan_roots_published(&mut self) {
        if !self.scan_live_published || self.wide_call_args.capacity() != self.scan_wide_cap {
            self.sync_gc_scan_roots();
        }
    }

    /// Drop the range for a frame about to be popped, if it published one.
    fn scan_roots_pop_frame(&mut self, published: bool) {
        if !published {
            return;
        }
        if self.fn_gc_set_scan_roots.is_null() || self.scan_range_buf.len() <= self.scan_prefix_len
        {
            self.sync_gc_scan_roots();
            return;
        }
        self.scan_range_buf.pop();
        if self.scan_live_published {
            *self.scan_len = self.scan_range_buf.len();
            return;
        }
        type FnSet = unsafe extern "C" fn(*const (usize, usize), usize);
        let set: FnSet = unsafe { std::mem::transmute(self.fn_gc_set_scan_roots) };
        unsafe { set(self.scan_range_buf.as_ptr(), self.scan_range_buf.len()) };
    }

    /// Publish interpreter register memory as conservative GC scan ranges.
    /// This keeps live values held in bytecode registers visible to the std GC.
    fn sync_gc_scan_roots(&mut self) {
        if self.fn_gc_clear_scan_roots.is_null() || self.fn_gc_add_scan_root.is_null() {
            return;
        }
        type FnClear = unsafe extern "C" fn();
        type FnAdd = unsafe extern "C" fn(*const c_void, usize);
        let clear: FnClear = unsafe { std::mem::transmute(self.fn_gc_clear_scan_roots) };
        let add: FnAdd = unsafe { std::mem::transmute(self.fn_gc_add_scan_root) };

        // One call, one lock hold, when std offers the batched entry point.
        // The per-frame loop below is O(depth) cross-dylib calls each taking
        // and dropping the GC lock, and the interpreter publishes twice per
        // call — so root publication was quadratic in call depth.
        if !self.fn_gc_set_scan_roots.is_null() {
            type FnSet = unsafe extern "C" fn(*const (usize, usize), usize);
            let set: FnSet = unsafe { std::mem::transmute(self.fn_gc_set_scan_roots) };
            let mut buf = std::mem::take(&mut self.scan_range_buf);
            buf.clear();
            // Everything that is not this stack's frames goes first, so the
            // frames occupy a suffix that a call can extend and a return can
            // truncate. Rebuilding the whole thing per call was O(depth), and
            // the interpreter does it twice per call: 60% of a fib run.
            for frame in self.fiber_stacks.values().flatten() {
                let regs = frame.registers.as_slice();
                if !regs.is_empty() {
                    buf.push((regs.as_ptr() as usize, std::mem::size_of_val(regs)));
                }
            }
            // Whole capacity, not just the filled prefix: the wide marshal
            // loop writes into this range while it boxes, and boxing collects.
            if self.wide_call_args.capacity() > 0 {
                buf.push((
                    self.wide_call_args.as_ptr() as usize,
                    self.wide_call_args.capacity() * std::mem::size_of::<NanBoxedValue>(),
                ));
            }
            self.scan_prefix_len = buf.len();
            self.scan_wide_cap = self.wide_call_args.capacity();
            for frame in self.stack.iter() {
                let regs = frame.registers.as_slice();
                if !regs.is_empty() {
                    buf.push((regs.as_ptr() as usize, std::mem::size_of_val(regs)));
                }
            }
            // Reserved once, to a bound the stack cannot exceed, so the table
            // never moves and the collector's view of it stays valid.
            let want = self.max_stack_depth + self.scan_prefix_len + 64;
            if buf.capacity() < want {
                buf.reserve_exact(want - buf.len());
            }
            *self.scan_len = buf.len();
            if !self.fn_gc_set_scan_roots_live.is_null() {
                type FnLive = unsafe extern "C" fn(*const (usize, usize), *const usize);
                let live: FnLive = unsafe { std::mem::transmute(self.fn_gc_set_scan_roots_live) };
                unsafe { live(buf.as_ptr(), &*self.scan_len as *const usize) };
                self.scan_live_published = true;
            } else {
                unsafe { set(buf.as_ptr(), buf.len()) };
            }
            self.scan_range_buf = buf;
            return;
        }

        unsafe { clear() };
        // Register each frame's LIVE register buffer, not a filtered copy.
        // The copy was a point-in-time snapshot: any value written to a
        // register after the last sync existed nowhere the collector could
        // see, and a collection landing in that window freed it — the same
        // one-world disease as the constants bug and the Reflect shadow
        // maps, this time in the root set itself. The buffers hold
        // NaN-boxed words; the conservative scanner decodes the box pattern
        // (see conservative_scan_range), so scanning them directly is
        // sound, always-current, and cheaper than rebuilding a Vec per
        // sync.
        for frame in self
            .stack
            .iter()
            .chain(self.fiber_stacks.values().flatten())
        {
            let regs = frame.registers.as_slice();
            if !regs.is_empty() {
                let ptr = regs.as_ptr() as *const c_void;
                let size = std::mem::size_of_val(regs);
                unsafe { add(ptr, size) };
            }
        }
        // The set is complete — a deferred collection is honored HERE, never
        // mid-registration against a half-built set.
        if !self.fn_gc_scan_roots_done.is_null() {
            type FnDone = unsafe extern "C" fn();
            let done: FnDone = unsafe { std::mem::transmute(self.fn_gc_scan_roots_done) };
            unsafe { done() };
        }
    }

    fn decode_utf16_chars(ptr: *const u16, len: i32) -> String {
        if ptr.is_null() || len <= 0 {
            return String::new();
        }
        let slice = unsafe { std::slice::from_raw_parts(ptr, len as usize) };
        String::from_utf16_lossy(slice)
    }

    fn value_to_string(&self, dyn_ptr: *mut hl::vdynamic) -> Option<String> {
        if self.fn_value_to_string.is_null() || dyn_ptr.is_null() {
            return None;
        }
        let f: FnValueToString = unsafe { std::mem::transmute(self.fn_value_to_string) };
        let mut len: i32 = 0;
        let out = unsafe { f(dyn_ptr, &mut len as *mut i32) };
        if out.is_null() || len <= 0 {
            None
        } else {
            Some(Self::decode_utf16_chars(out as *const u16, len))
        }
    }

    fn hash_literal_name(&self, name: &str) -> i32 {
        let mut utf16: Vec<u16> = name.encode_utf16().collect();
        utf16.push(0);
        if !self.fn_hash_gen.is_null() {
            let f: FnHashGen = unsafe { std::mem::transmute(self.fn_hash_gen) };
            return unsafe { f(utf16.as_ptr(), true) };
        }
        let mut h: i32 = 0;
        for c in &utf16[..utf16.len() - 1] {
            h = h.wrapping_mul(223).wrapping_add(*c as i32);
        }
        h.wrapping_rem(0x1FFFFF7B)
    }

    fn resolve_typed_field_hash(
        bytecode: &DecodedBytecode,
        obj_type_idx: usize,
        field_idx: usize,
    ) -> Option<i32> {
        let ty = bytecode.types.get(obj_type_idx)?;
        if let Some(obj) = ty.obj.as_ref()
            && let Some(f) = obj.fields.get(field_idx)
            && f.hashed_name != 0
        {
            return Some(f.hashed_name);
        }
        if let Some(virt) = ty.virt.as_ref()
            && let Some(f) = virt.fields.get(field_idx)
            && f.hashed_name != 0
        {
            return Some(f.hashed_name);
        }
        None
    }

    /// The slot `field_idx` of the virtual at `obj_ptr` reads and writes
    /// through: the entry in the field pointer table laid out after the
    /// header. `None` sends the access through the dynamic accessors by
    /// hash, as HashLink does: the wrapped object lacks the field (null
    /// entry), or the field is a method on a wrapped virtual, whose entry is
    /// a raw function entry rather than a slot address.
    unsafe fn virtual_field_address(obj_ptr: *mut u8, field_idx: usize) -> Option<*mut u8> {
        unsafe {
            if obj_ptr.is_null() {
                return None;
            }
            // Trust the runtime header: ToVirtual is a bare register copy, so an
            // HVIRTUAL-typed register may hold a raw object.
            let hdr = *(obj_ptr as *const *const hl_type);
            if hdr.is_null()
                || !(hdr as usize).is_multiple_of(std::mem::align_of::<usize>())
                || (*hdr).kind != hl::hl_type_kind_HVIRTUAL
            {
                return None;
            }
            let virt = (*hdr).__bindgen_anon_1.virt;
            if virt.is_null() || field_idx >= (*virt).nfields as usize {
                return None;
            }
            let table = obj_ptr.add(std::mem::size_of::<hl::vvirtual>()) as *const *mut u8;
            let slot = *table.add(field_idx);
            if slot.is_null() {
                return None;
            }
            if !(*(obj_ptr as *const hl::vvirtual)).value.is_null() {
                let ft = (*(*virt).fields.add(field_idx)).t;
                if !ft.is_null()
                    && matches!((*ft).kind, hl::hl_type_kind_HFUN | hl::hl_type_kind_HMETHOD)
                {
                    return None;
                }
            }
            Some(slot)
        }
    }

    /// Box a primitive on its way into a Dynamic slot.
    ///
    /// A Dynamic in MEMORY is a pointer to a box (`vdynamic*`); HashLink reads
    /// every such slot that way. A Dynamic in a REGISTER may hold an unboxed
    /// primitive, which is a deliberate in-register optimisation — so the box
    /// has to be created at the crossing, not maintained throughout.
    ///
    /// Writing a raw primitive into an 8-byte slot leaves the upper bytes
    /// stale and the next read of that slot yields a torn pointer.
    #[allow(clippy::too_many_arguments)]
    fn box_for_dynamic_slot(
        fn_make_dyn: *mut c_void,
        t_i32: *mut c_void,
        t_f64: *mut c_void,
        t_bool: *mut c_void,
        dst_kind: hl::hl_type_kind,
        val: NanBoxedValue,
    ) -> NanBoxedValue {
        if !matches!(
            dst_kind,
            hl::hl_type_kind_HDYN | hl::hl_type_kind_HNULL | hl::hl_type_kind_HDYNOBJ
        ) {
            return val;
        }
        if fn_make_dyn.is_null() || val.is_null() || val.is_void() {
            return val;
        }
        let (t, mut data): (*mut c_void, i64) = if val.is_i32() {
            (t_i32, val.as_i32() as i64)
        } else if val.is_bool() {
            (t_bool, val.as_bool() as i64)
        } else if val.is_f64() {
            (t_f64, val.as_f64().to_bits() as i64)
        } else {
            return val; // already a pointer
        };
        if t.is_null() {
            return val;
        }
        let make_dyn: unsafe extern "C" fn(*mut c_void, *mut c_void) -> *mut c_void =
            unsafe { std::mem::transmute(fn_make_dyn) };
        let boxed = unsafe { make_dyn(&mut data as *mut i64 as *mut c_void, t) };
        if boxed.is_null() {
            val
        } else {
            NanBoxedValue::from_ptr(boxed as usize)
        }
    }

    /// Materialize the interpreter's unboxed Dynamic register value at a
    /// compiled ABI boundary (argument or return).
    ///
    /// AIR V2 native code represents `HDYN`/`HNULL` as `vdynamic*`. The
    /// interpreter deliberately keeps primitive values unboxed while they
    /// remain in registers, so forwarding their numeric payload as an i64
    /// turns values such as `5` into pointer `0x5`. Box exactly at this
    /// boundary; already self-describing heap values pass through unchanged.
    fn box_for_compiled_dynamic_value(&self, val: NanBoxedValue) -> NanBoxedValue {
        if self.fn_make_dyn.is_null() || val.is_null() || val.is_void() || val.is_ptr() {
            return val;
        }

        let (t, mut data): (*mut c_void, i64) = if val.is_i32() {
            (self.prim_t_i32, val.as_i32() as i64)
        } else if val.is_i64() {
            (self.prim_t_i64, val.as_i64_lossy())
        } else if val.is_bool() {
            (self.prim_t_bool, val.as_bool() as i64)
        } else if val.is_f64() {
            (self.prim_t_f64, val.as_f64().to_bits() as i64)
        } else if val.is_bytes() {
            (self.prim_t_bytes, val.as_ptr() as i64)
        } else {
            // Function-index sentinels should already have been materialized
            // by StaticClosure before a Dynamic call. Preserve the value if a
            // future representation reaches this boundary instead of making
            // up a vdynamic header for it.
            return val;
        };
        if t.is_null() {
            return val;
        }

        let make_dyn: unsafe extern "C" fn(*mut c_void, *mut c_void) -> *mut c_void =
            unsafe { std::mem::transmute(self.fn_make_dyn) };
        let boxed = unsafe { make_dyn((&mut data as *mut i64).cast(), t) };
        if boxed.is_null() {
            val
        } else {
            NanBoxedValue::from_ptr(boxed as usize)
        }
    }

    #[inline]
    fn is_primitive_or_bytes_kind(kind: hl::hl_type_kind) -> bool {
        matches!(
            kind,
            hl::hl_type_kind_HI32
                | hl::hl_type_kind_HUI8
                | hl::hl_type_kind_HUI16
                | hl::hl_type_kind_HI64
                | hl::hl_type_kind_HF32
                | hl::hl_type_kind_HF64
                | hl::hl_type_kind_HBOOL
        )
    }

    /// Kinds where a pointer return should be unboxed from vdynamic.
    /// HBYTES is excluded — bytes pointers are raw buffers, not boxed primitives.
    fn is_unboxable_primitive_kind(kind: hl::hl_type_kind) -> bool {
        matches!(
            kind,
            hl::hl_type_kind_HI32
                | hl::hl_type_kind_HUI8
                | hl::hl_type_kind_HUI16
                | hl::hl_type_kind_HI64
                | hl::hl_type_kind_HF32
                | hl::hl_type_kind_HF64
                | hl::hl_type_kind_HBOOL
        )
    }

    #[inline]
    fn is_numeric_or_bool_kind(kind: hl::hl_type_kind) -> bool {
        matches!(
            kind,
            hl::hl_type_kind_HI32
                | hl::hl_type_kind_HUI8
                | hl::hl_type_kind_HUI16
                | hl::hl_type_kind_HI64
                | hl::hl_type_kind_HF32
                | hl::hl_type_kind_HF64
                | hl::hl_type_kind_HBOOL
        )
    }

    fn box_value_as_dynamic_with_type(
        &self,
        val: NanBoxedValue,
        field_t: *mut hl_type,
    ) -> NanBoxedValue {
        if val.is_null() || val.is_void() {
            return NanBoxedValue::null();
        }
        if field_t.is_null() {
            return if val.is_ptr() {
                NanBoxedValue::from_ptr(val.as_ptr())
            } else {
                NanBoxedValue::null()
            };
        }
        let kind = unsafe { (*field_t).kind };
        if !Self::is_primitive_or_bytes_kind(kind) {
            // A Dynamic-typed source says nothing about what it holds, but the
            // value's own tag does, and a tagged primitive must still become a
            // real box before it lands in Dynamic STORAGE: upstream's contract
            // is that an HDYN slot always holds a vdynamic*, and every reader
            // (hl_dyn_casti and friends) dereferences it unconditionally.
            // Returning the payload as a pointer here wrote the integer itself
            // into the array, and the first compiled reader faulted on it.
            if !val.is_ptr() {
                return self.box_for_compiled_dynamic_value(val);
            }
            return NanBoxedValue::from_ptr(val.as_ptr());
        }
        if self.fn_make_dyn.is_null() {
            return val;
        }
        let mut data: i64 = match kind {
            hl::hl_type_kind_HI32 | hl::hl_type_kind_HUI8 | hl::hl_type_kind_HUI16 => {
                val.as_i32() as i64
            }
            hl::hl_type_kind_HI64 => val.as_i64_lossy(),
            // hlp_make_dyn reads the slot at the type's width.
            hl::hl_type_kind_HF32 => (val.as_f64() as f32).to_bits() as i64,
            hl::hl_type_kind_HF64 => val.as_f64().to_bits() as i64,
            hl::hl_type_kind_HBOOL => {
                if val.as_bool() {
                    1
                } else {
                    0
                }
            }
            hl::hl_type_kind_HBYTES => val.as_ptr() as i64,
            _ => val.as_ptr() as i64,
        };
        let make_dyn: unsafe extern "C" fn(*mut c_void, *mut c_void) -> *mut c_void =
            unsafe { std::mem::transmute(self.fn_make_dyn) };
        let dyn_ptr =
            unsafe { make_dyn(&mut data as *mut i64 as *mut c_void, field_t as *mut c_void) };
        if dyn_ptr.is_null() {
            NanBoxedValue::null()
        } else {
            NanBoxedValue::from_ptr(dyn_ptr as usize)
        }
    }

    #[inline]
    /// `findex`'s result as a register of `dst_kind` holds it. A call through
    /// a Dynamic closure lands the callee's primitive result in a Dynamic
    /// register, so it is boxed by the callee's return type, as HashLink's
    /// dynamic call does; anything else is coerced to the register's kind.
    pub(super) fn call_result_for(
        &self,
        bytecode: &DecodedBytecode,
        findex: usize,
        ret: NanBoxedValue,
        dst_kind: hl::hl_type_kind,
    ) -> NanBoxedValue {
        let bytecode = self.current(bytecode);
        let ret = if matches!(dst_kind, hl::hl_type_kind_HDYN | hl::hl_type_kind_HNULL) {
            match func_of(&self.targets, findex)
                .and_then(|i| bytecode.functions.get(i))
                .and_then(|f| bytecode.types[f.type_.0].fun.as_ref())
            {
                Some(callee) => self.box_for_dynamic(bytecode, ret, callee.ret.0),
                None => ret,
            }
        } else {
            ret
        };
        Self::coerce_value_for_static_kind(ret, dst_kind)
    }

    fn coerce_value_for_static_kind(
        val: NanBoxedValue,
        dst_kind: hl::hl_type_kind,
    ) -> NanBoxedValue {
        if val.is_ptr()
            && !val.is_null()
            && val.as_ptr() != 0
            && Self::is_unboxable_primitive_kind(dst_kind)
        {
            // Only attempt unboxing if the pointer looks like a valid vdynamic:
            // aligned, non-tiny address, and type pointer field also looks valid.
            let addr = val.as_ptr();
            if addr > 0x10000 && addr.is_multiple_of(std::mem::align_of::<usize>()) {
                let d = addr as *const hl::vdynamic;
                let t = unsafe { (*d).t };
                if !t.is_null() && (t as usize).is_multiple_of(std::mem::align_of::<usize>()) {
                    let kind = unsafe { (*t).kind };
                    // Only unbox if the source type IS a boxed primitive
                    if Self::is_unboxable_primitive_kind(kind) {
                        return unsafe {
                            Self::unbox_dynamic_to_kind(addr as *mut hl::vdynamic, dst_kind)
                                .unwrap_or(val)
                        };
                    }
                }
            }
        }
        if val.is_null() {
            return match dst_kind {
                hl::hl_type_kind_HI32 | hl::hl_type_kind_HUI8 | hl::hl_type_kind_HUI16 => {
                    NanBoxedValue::from_i32(0)
                }
                hl::hl_type_kind_HI64 => NanBoxedValue::from_i64(0),
                hl::hl_type_kind_HF32 | hl::hl_type_kind_HF64 => NanBoxedValue::from_f64(0.0),
                hl::hl_type_kind_HBOOL => NanBoxedValue::from_bool(false),
                _ => val,
            };
        }

        // Dynamic registers deliberately keep primitives unboxed.  When one
        // crosses back into a statically typed primitive register, however,
        // its NanBox tag must agree with that destination.  Leaving I32(5) in
        // an HF64 register makes the next float comparison see unlike value
        // representations even though both operands are numerically 5.  This
        // mirrors hl_dyn_cast{ i, i64, f, d } for the in-register form that
        // never reaches those pointer-based helpers.
        let as_i64 = if val.is_i32() {
            Some(val.as_i32() as i64)
        } else if val.is_i64() {
            Some(val.as_i64_lossy())
        } else if val.is_f64() {
            Some(val.as_f64() as i64)
        } else if val.is_bool() {
            Some(if val.as_bool() { 1 } else { 0 })
        } else {
            None
        };
        let as_f64 = if val.is_i32() {
            Some(val.as_i32() as f64)
        } else if val.is_i64() {
            Some(val.as_i64_lossy() as f64)
        } else if val.is_f64() {
            Some(val.as_f64())
        } else if val.is_bool() {
            Some(if val.as_bool() { 1.0 } else { 0.0 })
        } else {
            None
        };
        match dst_kind {
            hl::hl_type_kind_HI32 => as_i64
                .map(|v| NanBoxedValue::from_i32(v as i32))
                .unwrap_or(val),
            hl::hl_type_kind_HUI8 => as_i64
                .map(|v| NanBoxedValue::from_i32(v as u8 as i32))
                .unwrap_or(val),
            hl::hl_type_kind_HUI16 => as_i64
                .map(|v| NanBoxedValue::from_i32(v as u16 as i32))
                .unwrap_or(val),
            hl::hl_type_kind_HI64 => as_i64.map(NanBoxedValue::from_i64).unwrap_or(val),
            hl::hl_type_kind_HF32 => as_f64
                .map(|v| NanBoxedValue::from_f64(v as f32 as f64))
                .unwrap_or(val),
            hl::hl_type_kind_HF64 => as_f64.map(NanBoxedValue::from_f64).unwrap_or(val),
            hl::hl_type_kind_HBOOL => as_i64
                .map(|v| NanBoxedValue::from_bool(v != 0))
                .unwrap_or(val),
            _ => val,
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn dyn_get_field_by_hash(
        obj_ptr: *mut c_void,
        hfield: i32,
        dst_kind: hl::hl_type_kind,
        dst_type_ptr: *mut c_void,
        fn_dyn_getd: *mut c_void,
        fn_dyn_getf: *mut c_void,
        fn_dyn_geti64: *mut c_void,
        fn_dyn_geti: *mut c_void,
        fn_dyn_getp: *mut c_void,
    ) -> NanBoxedValue {
        match dst_kind {
            hl::hl_type_kind_HF64 => {
                if fn_dyn_getd.is_null() {
                    NanBoxedValue::null()
                } else {
                    let f: FnDynGetD = unsafe { std::mem::transmute(fn_dyn_getd) };
                    NanBoxedValue::from_f64(unsafe { f(obj_ptr, hfield) })
                }
            }
            hl::hl_type_kind_HF32 => {
                if fn_dyn_getf.is_null() {
                    NanBoxedValue::null()
                } else {
                    let f: FnDynGetF = unsafe { std::mem::transmute(fn_dyn_getf) };
                    NanBoxedValue::from_f64(unsafe { f(obj_ptr, hfield) as f64 })
                }
            }
            hl::hl_type_kind_HI64 => {
                if fn_dyn_geti64.is_null() {
                    NanBoxedValue::null()
                } else {
                    let f: FnDynGetI64 = unsafe { std::mem::transmute(fn_dyn_geti64) };
                    NanBoxedValue::from_i64(unsafe { f(obj_ptr, hfield) })
                }
            }
            hl::hl_type_kind_HI32
            | hl::hl_type_kind_HBOOL
            | hl::hl_type_kind_HUI8
            | hl::hl_type_kind_HUI16 => {
                if fn_dyn_geti.is_null() {
                    NanBoxedValue::null()
                } else {
                    let f: FnDynGetI = unsafe { std::mem::transmute(fn_dyn_geti) };
                    let i = unsafe { f(obj_ptr, hfield, dst_type_ptr) };
                    if dst_kind == hl::hl_type_kind_HBOOL {
                        NanBoxedValue::from_bool(i != 0)
                    } else {
                        NanBoxedValue::from_i32(i)
                    }
                }
            }
            _ => {
                if fn_dyn_getp.is_null() {
                    NanBoxedValue::null()
                } else {
                    let f: FnDynGetP = unsafe { std::mem::transmute(fn_dyn_getp) };
                    let p = unsafe { f(obj_ptr, hfield, dst_type_ptr) };
                    if p.is_null() {
                        NanBoxedValue::null()
                    } else {
                        NanBoxedValue::from_ptr(p as usize)
                    }
                }
            }
        }
    }

    /// Read a dynamic field through the runtime, under a trap.
    ///
    /// The runtime raises through `hlp_error` when the stored value cannot be
    /// cast to the requested type, and a raise with no trap armed aborts the
    /// process; this is the boundary a native call gets, so the raise becomes
    /// an interpreter exception the program can catch.
    fn dyn_get_field_checked(
        &mut self,
        bytecode: &DecodedBytecode,
        obj_ptr: *mut c_void,
        hfield: i32,
        dst_kind: hl::hl_type_kind,
        dst_type_ptr: *mut c_void,
    ) -> Result<NanBoxedValue> {
        let stack_depth = self.stack.len();
        let (getd, getf, geti64, geti, getp) = (
            self.fn_dyn_getd,
            self.fn_dyn_getf,
            self.fn_dyn_geti64,
            self.fn_dyn_geti,
            self.fn_dyn_getp,
        );
        let mut out = NanBoxedValue::null();
        let jumped = run_with_hl_trap(self.fn_setup_trap_jit, self.fn_remove_trap_jit, || {
            out = Self::dyn_get_field_by_hash(
                obj_ptr,
                hfield,
                dst_kind,
                dst_type_ptr,
                getd,
                getf,
                geti64,
                geti,
                getp,
            );
        });
        if jumped != 0 {
            return Err(self.longjmp_error(
                Some(bytecode),
                stack_depth,
                "Runtime longjmp without exception value: dyn_get".to_string(),
            ));
        }
        Ok(out)
    }

    /// Store into a dynamic field through the runtime, under a trap.
    ///
    /// The runtime raises through `hlp_error` when the object has no such
    /// field, and a raise with no trap armed aborts the process; this is the
    /// same boundary a native call gets, so the raise becomes an interpreter
    /// exception the program can catch.
    fn dyn_set_field_checked(
        &mut self,
        bytecode: &DecodedBytecode,
        obj_ptr: *mut c_void,
        hfield: i32,
        src_val: NanBoxedValue,
        src_kind: hl::hl_type_kind,
        src_type_ptr: *mut c_void,
    ) -> Result<()> {
        let stack_depth = self.stack.len();
        let (setd, setf, seti64, seti, setp) = (
            self.fn_dyn_setd,
            self.fn_dyn_setf,
            self.fn_dyn_seti64,
            self.fn_dyn_seti,
            self.fn_dyn_setp,
        );
        let jumped = run_with_hl_trap(self.fn_setup_trap_jit, self.fn_remove_trap_jit, || {
            Self::dyn_set_field_by_hash(
                obj_ptr,
                hfield,
                src_val,
                src_kind,
                src_type_ptr,
                setd,
                setf,
                seti64,
                seti,
                setp,
            );
        });
        if jumped != 0 {
            return Err(self.longjmp_error(
                Some(bytecode),
                stack_depth,
                "Runtime longjmp without exception value: dyn_set".to_string(),
            ));
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn dyn_set_field_by_hash(
        obj_ptr: *mut c_void,
        hfield: i32,
        src_val: NanBoxedValue,
        src_kind: hl::hl_type_kind,
        src_type_ptr: *mut c_void,
        fn_dyn_setd: *mut c_void,
        fn_dyn_setf: *mut c_void,
        fn_dyn_seti64: *mut c_void,
        fn_dyn_seti: *mut c_void,
        fn_dyn_setp: *mut c_void,
    ) {
        match src_kind {
            hl::hl_type_kind_HF64 => {
                if !fn_dyn_setd.is_null() {
                    let f: FnDynSetD = unsafe { std::mem::transmute(fn_dyn_setd) };
                    unsafe { f(obj_ptr, hfield, src_val.as_f64()) };
                }
            }
            hl::hl_type_kind_HF32 => {
                if !fn_dyn_setf.is_null() {
                    let f: FnDynSetF = unsafe { std::mem::transmute(fn_dyn_setf) };
                    unsafe { f(obj_ptr, hfield, src_val.as_f64() as f32) };
                }
            }
            hl::hl_type_kind_HI64 => {
                if !fn_dyn_seti64.is_null() {
                    let f: FnDynSetI64 = unsafe { std::mem::transmute(fn_dyn_seti64) };
                    unsafe { f(obj_ptr, hfield, src_val.as_i64_lossy()) };
                }
            }
            hl::hl_type_kind_HI32
            | hl::hl_type_kind_HBOOL
            | hl::hl_type_kind_HUI8
            | hl::hl_type_kind_HUI16 => {
                if !fn_dyn_seti.is_null() {
                    let f: FnDynSetI = unsafe { std::mem::transmute(fn_dyn_seti) };
                    let i = if src_kind == hl::hl_type_kind_HBOOL {
                        if src_val.as_bool() { 1 } else { 0 }
                    } else {
                        src_val.as_i32()
                    };
                    unsafe { f(obj_ptr, hfield, src_type_ptr, i) };
                }
            }
            _ => {
                if !fn_dyn_setp.is_null() {
                    let f: FnDynSetP = unsafe { std::mem::transmute(fn_dyn_setp) };
                    let p = if src_val.is_null() || src_val.is_void() {
                        std::ptr::null_mut()
                    } else {
                        src_val.as_ptr() as *mut c_void
                    };
                    unsafe { f(obj_ptr, hfield, src_type_ptr, p) };
                }
            }
        }
    }

    /// Upstream `hl_type_str` of a bytecode type: the text compiled code puts
    /// in "Can't cast X to Y", so the interpreter's message is byte-identical.
    /// Falls back to the kind's name if the runtime function is unresolved.
    fn type_str(&mut self, bytecode: &DecodedBytecode, type_idx: usize) -> String {
        if !self.fn_type_str.is_null() {
            let t = self.c_type_factory.get(type_idx);
            if !t.is_null() {
                type FnTypeStr = unsafe extern "C" fn(*mut hl::hl_type) -> *const u16;
                let f: FnTypeStr = unsafe { std::mem::transmute(self.fn_type_str) };
                let p = unsafe { f(t) };
                if !p.is_null() {
                    let mut n = 0usize;
                    while n < 4096 && unsafe { *p.add(n) } != 0 {
                        n += 1;
                    }
                    return String::from_utf16_lossy(unsafe { std::slice::from_raw_parts(p, n) });
                }
            }
        }
        format!("{:?}", bytecode.types[type_idx].kind)
    }

    fn dynamic_type_name(&self, d: *mut hl::vdynamic) -> Option<String> {
        if d.is_null() || self.fn_type_name.is_null() {
            return None;
        }
        let t = unsafe { (*d).t };
        if t.is_null() {
            return None;
        }
        let f: FnTypeName = unsafe { std::mem::transmute(self.fn_type_name) };
        let name_ptr = unsafe { f(t as *const hl::hl_type) };
        if name_ptr.is_null() {
            return None;
        }
        // hlp_type_name returns the type's UTF-16 uchar* name (obj.name /
        // tenum.name / abs_name — HashLink convention). Reading it as a
        // UTF-8 C string truncated every name to its first character (the
        // second byte of UTF-16LE 'S' is NUL), so "Strength",
        // "ScaleConstraint" and "StayConstraint" all reported "S" — which
        // the equality paths treat as String and then content-compare
        // arbitrary objects as if they had bytes/length fields. Decode the
        // full UTF-16 name instead.
        let name_u16 = name_ptr as *const u16;
        let mut n = 0usize;
        // 4096 chars is far beyond any real type name; bail rather than walk
        // an unterminated buffer.
        while n < 4096 && unsafe { *name_u16.add(n) } != 0 {
            n += 1;
        }
        let slice = unsafe { std::slice::from_raw_parts(name_u16, n) };
        Some(String::from_utf16_lossy(slice))
    }

    /// Turn a stub-bridge failure into a real HL exception on the native trap
    /// chain. **Never returns.**
    ///
    /// The bridge runs *inside* a JIT frame, so its return value is consumed
    /// as a raw word of the callee's declared return type. Reporting a failure
    /// by returning `0` therefore hands compiled code a null it immediately
    /// uses — the reported crash was a field load at offset 0x10 off that
    /// null, one JIT instruction after the bridge returned. There is no safe
    /// poison value, so every failure leaves through `hlp_throw`:
    ///
    /// * A propagating HL exception (`Throw`/`Rethrow` with a real value)
    ///   rethrows unchanged.
    /// * An interpreter-internal failure — a `NullCheck`'s "Null access", an
    ///   unknown findex — carries no throwable `vdynamic`, so one is minted
    ///   from the message exactly the way HashLink's `hl_error` does (a bytes
    ///   dynamic). Haxe sees what it would in interpreter mode, and heaps'
    ///   `catch(e:Dynamic)` in `runMainLoop` handles it identically.
    ///
    /// The throw longjmps to the `setjmp` in `call_compiled_function`, which
    /// restores the interpreter frame stack (the Rust frames between here and
    /// there are abandoned without unwinding) and returns the exception to the
    /// interpreted caller.
    ///
    /// Aborting is the last resort, used only when the stdlib offers no way to
    /// raise at all.
    ///
    /// # Safety
    /// Must be called from the stub bridge, i.e. with a trap armed by
    /// `call_compiled_function` somewhere up the stack.
    unsafe fn raise_stub_bridge_failure(
        resolver: &NativeFunctionResolver,
        findex: usize,
        err: anyhow::Error,
    ) -> ! {
        unsafe {
            // The exception itself is the report; this is the tier's own trace
            // of the hand-off, once per findex, under `ASH_TIER_LOG` (`--jit-log`).
            if env_flag!("ASH_TIER_LOG") {
                static REPORTED: OnceLock<Mutex<HashSet<usize>>> = OnceLock::new();
                let first = REPORTED
                    .get_or_init(|| Mutex::new(HashSet::new()))
                    .lock()
                    .map(|mut s| s.insert(findex))
                    .unwrap_or(true);
                if first {
                    eprintln!(
                        "[tier] stub bridge: findex {} failed, raising into the HL trap chain: {:#}",
                        findex, err
                    );
                }
            }

            let throw_fn = resolver
                .resolve_function("std", "hlp_throw")
                .unwrap_or(std::ptr::null_mut());
            if let Some(hl_exc) = err.downcast_ref::<HLExceptionPropagation>() {
                let val = hl_exc.value;
                if val.is_ptr() && val.as_ptr() != 0 && !throw_fn.is_null() {
                    type FnThrow = unsafe extern "C" fn(*mut c_void) -> !;
                    let f: FnThrow = std::mem::transmute(throw_fn);
                    f(val.as_ptr() as *mut c_void);
                }
            }

            // No throwable value: mint one from the message, as `hl_error` does.
            let error_fn = resolver
                .resolve_function("std", "hlp_error")
                .unwrap_or(std::ptr::null_mut());
            if !error_fn.is_null() {
                let msg = Self::interned_utf16_message(&format!("{:#}", err));
                // `hlp_error` is variadic (`printf`-style), but it is called here
                // with only its fixed argument, and on AAPCS64 the fixed argument
                // lands in x0 either way — the variadic tail lives on the stack.
                type FnError = unsafe extern "C" fn(*const u16) -> !;
                let f: FnError = std::mem::transmute(error_fn);
                f(msg);
            }

            eprintln!(
                "[ash] FATAL: stub bridge cannot raise for findex {} (hlp_throw/hlp_error \
             unresolvable); aborting rather than returning a poison value: {:#}",
                findex, err
            );
            std::process::abort();
        }
    }

    /// Intern `msg` as a leaked, NUL-terminated UTF-16 buffer.
    ///
    /// `hl_error`-style exception values keep a borrowed `uchar*`, so the
    /// buffer has to outlive the throw. Interning bounds the leak by the
    /// number of distinct messages instead of the number of throws.
    fn interned_utf16_message(msg: &str) -> *const u16 {
        static MESSAGES: OnceLock<Mutex<HashMap<String, &'static [u16]>>> = OnceLock::new();
        let map = MESSAGES.get_or_init(|| Mutex::new(HashMap::new()));
        let mut guard = match map.lock() {
            Ok(g) => g,
            Err(poisoned) => poisoned.into_inner(),
        };
        let buf = *guard.entry(msg.to_string()).or_insert_with(|| {
            let mut utf16: Vec<u16> = msg.encode_utf16().collect();
            utf16.push(0);
            &*Box::leak(utf16.into_boxed_slice())
        });
        // Drop the guard before returning: the caller longjmps out of its
        // frame, which would otherwise strand the lock held forever.
        drop(guard);
        buf.as_ptr()
    }

    /// Mint the `vdynamic(HBYTES)` value HashLink's `hl_error` would throw.
    ///
    /// Interpreter-only failures cannot call `hl_error` because it longjmps
    /// across Rust frames. They still need a real non-null Haxe value: catch
    /// wrapping uses it to distinguish a native exception (whose saved stack
    /// comes from `exception_stack_raw`) from an ordinary Exception constructor
    /// (whose stack starts inside `ValueException.new`).
    fn internal_exception_value(&self, message: &str) -> NanBoxedValue {
        if self.fn_make_dyn.is_null() || self.prim_t_bytes.is_null() {
            return NanBoxedValue::null();
        }
        let mut bytes = Self::interned_utf16_message(message) as *mut c_void;
        let make_dyn: unsafe extern "C" fn(*mut c_void, *mut c_void) -> *mut c_void =
            unsafe { std::mem::transmute(self.fn_make_dyn) };
        let value = unsafe {
            make_dyn(
                &mut bytes as *mut *mut c_void as *mut c_void,
                self.prim_t_bytes,
            )
        };
        if value.is_null() {
            NanBoxedValue::null()
        } else {
            NanBoxedValue::from_ptr(value as usize)
        }
    }

    /// Allocate a bound closure (`InstanceClosure` / `VirtualClosure`) whose
    /// `fun` field is the interpreter's stub sentinel (`findex + 1`).
    ///
    /// `closure_type` is the destination register's declared type — the
    /// signature *without* the bound `this`, which is exactly what a
    /// `vclosure.t` must carry. It must be non-null: `hl_dyn_castp` reads the
    /// source type out of the value's header and bails on null, so a null
    /// here makes every later cast of the closure yield null and the
    /// following `NullCheck` raise "Null access".
    ///
    /// Allocation goes through `hlp_alloc_closure_ptr`, the same helper the JIT
    /// uses, so the closure lives in the GC heap and the bound value stays
    /// traceable. The leaked `Box` fallback only runs if the stdlib helper is
    /// unresolvable.
    ///
    /// # Safety
    /// `alloc_closure_ptr`, when non-null, must be `hlp_alloc_closure_ptr`.
    unsafe fn alloc_bound_closure(
        alloc_closure_ptr: *mut c_void,
        closure_type: *mut hl_type,
        findex: usize,
        value: *mut c_void,
    ) -> NanBoxedValue {
        unsafe {
            let fun = (findex + 1) as *mut c_void;
            if !alloc_closure_ptr.is_null() {
                type FnAllocClosurePtr =
                    unsafe extern "C" fn(*mut hl_type, *mut c_void, *mut c_void) -> *mut _vclosure;
                let f: FnAllocClosurePtr = std::mem::transmute(alloc_closure_ptr);
                let c = f(closure_type, fun, value);
                if !c.is_null() {
                    return NanBoxedValue::from_ptr(c as usize);
                }
            }
            let closure = Box::new(_vclosure {
                t: closure_type,
                fun,
                hasValue: 1,
                stackCount: 0,
                value,
            });
            NanBoxedValue::from_ptr(Box::into_raw(closure) as usize)
        }
    }

    fn format_hl_exception(&self, val: NanBoxedValue) -> HLExceptionPropagation {
        let msg = if val.is_null() || val.is_void() {
            None
        } else {
            let dyn_ptr = val.as_ptr() as *mut hl::vdynamic;
            // Primitive exceptions such as the HBYTES value produced by
            // `hl_error` have no fields. Record that before string conversion,
            // which may allocate and retire this short-lived native exception.
            let has_fields = unsafe {
                let t = (*dyn_ptr).t;
                !t.is_null()
                    && matches!(
                        (*t).kind,
                        hl::hl_type_kind_HOBJ
                            | hl::hl_type_kind_HVIRTUAL
                            | hl::hl_type_kind_HDYNOBJ
                            | hl::hl_type_kind_HSTRUCT
                    )
            };
            let base = self.value_to_string(dyn_ptr);
            if has_fields && !self.fn_obj_get_field.is_null() {
                let get_field: FnObjGetField =
                    unsafe { std::mem::transmute(self.fn_obj_get_field) };
                let mut extracted: Option<String> = None;
                for field_name in ["__exceptionMessage", "message"] {
                    let h = self.hash_literal_name(field_name);
                    let msg_dyn = unsafe { get_field(dyn_ptr, h) };
                    if let Some(inner) = self.value_to_string(msg_dyn)
                        && !inner.is_empty()
                        && inner != "null"
                    {
                        extracted = Some(inner);
                        break;
                    }
                }
                if let Some(inner) = extracted {
                    if let Some(base) = base.as_ref() {
                        if !inner.is_empty() && inner != *base {
                            Some(format!("{}: {}", base, inner))
                        } else {
                            Some(base.clone())
                        }
                    } else if !inner.is_empty() {
                        Some(inner)
                    } else {
                        base
                    }
                } else {
                    base
                }
            } else {
                base
            }
        };
        HLExceptionPropagation {
            value: val,
            message: msg,
            stack: Vec::new(),
        }
    }

    /// Intern a bytecode string as null-terminated UTF-16 and return a stable pointer.
    fn intern_utf16_string(
        &mut self,
        bytecode: &DecodedBytecode,
        str_idx: usize,
    ) -> Option<*const u16> {
        if let Some(cached) = self.utf16_strings.get(&str_idx) {
            return Some(cached.as_ptr());
        }
        let s = bytecode.strings.get(str_idx)?;
        let mut utf16: Vec<u16> = s.encode_utf16().collect();
        utf16.push(0);
        self.utf16_strings.insert(str_idx, utf16);
        Some(self.utf16_strings[&str_idx].as_ptr())
    }

    /// Execute starting from the bytecode entrypoint.
    pub fn execute_entrypoint(
        &mut self,
        bytecode: &DecodedBytecode,
        native_resolver: &NativeFunctionResolver,
    ) -> Result<NanBoxedValue> {
        self.ensure_gc_runtime_initialized();
        instrument::arm_stall_watchdog();
        // Initialize constants (pre-populated globals) before running
        self.init_constants(bytecode, native_resolver)?;
        self.init_host_classes(bytecode)?;

        // Register the fiber closure runner: ash_std's thread_create runs
        // Haxe thread bodies on krio fibers, and their vclosure fun pointers
        // are interpreter stubs (findex+1) natives cannot call — this shim
        // re-enters the interpreter for them. Raw-pointer context is safe:
        // fibers run on this same OS thread, strictly within
        // execute_entrypoint's dynamic extent.
        struct ClosureRunCtx {
            interp: *mut HLInterpreter,
            bytecode: *const DecodedBytecode,
            resolver: *const NativeFunctionResolver,
            fiber_is_root_closure: *mut c_void,
            fiber_is_worker_lane: *mut c_void,
            jit_closure_runner: *mut c_void,
            /// `hlp_capturing_exception`: whether a capture callback is for
            /// a throw, whose trace `haxe.CallStack.exceptionStack()` on a
            /// walker frame reads back later.
            capturing_exception: *mut c_void,
            compiled_stub_ctx: Option<Arc<TieredSharedCtx>>,
        }
        static mut CLOSURE_RUN_CTX: Option<ClosureRunCtx> = None;
        static INTERPRETER_THREAD: OnceLock<std::thread::ThreadId> = OnceLock::new();
        unsafe extern "C" fn fiber_closure_runner(
            c: *mut c_void,
            args: *mut *mut c_void,
            nargs: i32,
        ) -> *mut c_void {
            unsafe {
                let Some(ctx) = (&raw const CLOSURE_RUN_CTX).as_ref().unwrap().as_ref() else {
                    return std::ptr::null_mut();
                };
                let cl = c as *const hl::_vclosure;
                if cl.is_null() {
                    return std::ptr::null_mut();
                }
                let fun = (*cl).fun as usize;
                if fun == 0 {
                    eprintln!("[ash] fiber runner: null closure function");
                    return std::ptr::null_mut();
                }
                if fun >= ash_core::stub_bridge::STUB_SENTINEL_LIMIT as usize {
                    if ctx.jit_closure_runner.is_null() {
                        eprintln!("[ash] fiber runner: compiled closure bridge unavailable");
                        return std::ptr::null_mut();
                    }
                    type JitClosureRunner =
                        unsafe extern "C" fn(*mut c_void, *mut *mut c_void, i32) -> *mut c_void;
                    let run: JitClosureRunner = std::mem::transmute(ctx.jit_closure_runner);
                    return run(c, args, nargs);
                }
                let findex = fun.wrapping_sub(1);
                // A worker lane has no interpreter of its own: the one
                // `HLInterpreter` belongs to the main scheduler, so the body
                // is compiled and run natively instead of re-entered.
                if !ctx.fiber_is_worker_lane.is_null() && !ctx.jit_closure_runner.is_null() {
                    let is_worker: unsafe extern "C" fn() -> bool =
                        std::mem::transmute(ctx.fiber_is_worker_lane);
                    if is_worker() {
                        let compiled = ctx
                            .compiled_stub_ctx
                            .as_ref()
                            .map_or(std::ptr::null_mut(), |shared| {
                                resolve_worker_stub(shared, findex, true)
                            });
                        if compiled.is_null() {
                            eprintln!(
                                "[ash] worker fiber cannot compile closure function {findex}; refusing interpreter re-entry"
                            );
                            return std::ptr::null_mut();
                        }
                        type JitClosureRunner =
                            unsafe extern "C" fn(*mut c_void, *mut *mut c_void, i32) -> *mut c_void;
                        let run: JitClosureRunner = std::mem::transmute(ctx.jit_closure_runner);
                        let mut compiled_cl = std::ptr::read(cl);
                        compiled_cl.fun = compiled.cast();
                        return run((&raw mut compiled_cl).cast(), args, nargs);
                    }
                }
                let is_fiber_root = if ctx.fiber_is_root_closure.is_null() {
                    false
                } else {
                    let is_root: unsafe extern "C" fn(*mut c_void) -> bool =
                        std::mem::transmute(ctx.fiber_is_root_closure);
                    is_root(c)
                };
                let mut args_v = Vec::new();
                if (*cl).hasValue != 0 {
                    args_v.push(HLInterpreter::bound_arg((*cl).value));
                }
                let interp = &mut *ctx.interp;
                let bytecode = interp.current(&*ctx.bytecode);
                // Marshal the caller's arguments. These were dropped outright
                // until now — the parameters were literally named `_args` and
                // `_nargs` — so every stub closure invoked from native code ran
                // with `this` and nothing else, and the callee saw uninitialised
                // parameters. ArrayDyn.__cast(t) compares `t` against a type and
                // returned null for want of ever receiving one, which is what
                // made Array<Dynamic> -> Array<Int> casts fail under the
                // interpreter.
                //
                // The bridge contract is an array of `vdynamic*`, so each word is
                // converted against the callee's declared parameter kind — the
                // same rule try_handle_call_method_native applies.
                let n = nargs.max(0) as usize;
                // Stable backing for HREF arguments. The compiled/interpreted call
                // is synchronous, so keeping these boxes alive through
                // `call_function` gives the callee a real addressable cell.
                let mut ref_cells: Vec<Box<u64>> = Vec::new();
                if n > 0 && !args.is_null() {
                    let declared: Vec<usize> = func_of(&interp.targets, findex)
                        .and_then(|fi| {
                            bytecode.types[bytecode.functions[fi].type_.0]
                                .fun
                                .as_ref()
                                .map(|f| f.args.iter().map(|a| a.0).collect())
                        })
                        .unwrap_or_default();
                    if env_flag!("ASH_DBG_FIBER") {
                        let kinds: Vec<_> =
                            declared.iter().map(|&ty| bytecode.types[ty].kind).collect();
                        eprintln!(
                            "[fiber-runner] findex={findex} has_value={} nargs={n} declared={kinds:?}",
                            (*cl).hasValue
                        );
                    }
                    // `this` already occupies slot 0 when the closure carries a
                    // value, so the caller's first argument is declared arg 1.
                    let shift = args_v.len();
                    for i in 0..n {
                        let raw = *(args as *mut *mut hl::vdynamic).add(i);
                        let expected_type_idx = declared.get(i + shift).copied();
                        let kind = expected_type_idx
                            .map(|ty| bytecode.types[ty].kind)
                            .unwrap_or(hl::hl_type_kind_HDYN);
                        if env_flag!("ASH_DBG_FIBER") {
                            let raw_kind = if raw.is_null() || (*raw).t.is_null() {
                                None
                            } else {
                                Some((*(*raw).t).kind)
                            };
                            eprintln!(
                                "[fiber-runner] arg={i} raw={raw:p} raw_kind={raw_kind:?} expected={kind}"
                            );
                        }
                        let value = if kind == hl::hl_type_kind_HNULL && !raw.is_null() {
                            // Nullable parameters consume the vdynamic box itself;
                            // its nullness is the default-argument discriminator.
                            NanBoxedValue::from_ptr(raw as usize)
                        } else if kind == hl::hl_type_kind_HREF && !raw.is_null() {
                            if !(*raw).t.is_null() && (*(*raw).t).kind == hl::hl_type_kind_HREF {
                                let cell = (*raw).v.ptr as usize;
                                if cell == 0 {
                                    NanBoxedValue::null()
                                } else {
                                    NanBoxedValue::from_ptr(cell)
                                }
                            } else {
                                let inner_kind = expected_type_idx
                                    .and_then(|ty| bytecode.types[ty].tparam.as_ref())
                                    .map(|ty| bytecode.types[ty.0].kind)
                                    .unwrap_or(hl::hl_type_kind_HDYN);
                                let inner = interp.dynamic_to_value_for_kind(raw, inner_kind);
                                let mut cell = Box::new(0u64);
                                HLInterpreter::write_value_to_ptr(
                                    (&mut *cell as *mut u64).cast::<u8>(),
                                    inner,
                                    inner_kind,
                                );
                                let cell_ptr = (&mut *cell as *mut u64) as usize;
                                ref_cells.push(cell);
                                NanBoxedValue::from_ptr(cell_ptr)
                            }
                        } else if kind == hl::hl_type_kind_HOBJ
                            && !raw.is_null()
                            && !interp.fn_dyn_castp.is_null()
                        {
                            // Native dynamic dispatch supplies a vdynamic*, but
                            // an HOBJ parameter needs an exact object-type cast,
                            // not merely a kind match. In particular,
                            // Reflect.callMethod can pass ArrayDyn to a method
                            // specialized for ArrayBytes<Int>; its __cast builds
                            // the representation whose field layout the callee
                            // uses. The ordinary interpreter CallMethod path does
                            // this already; the native closure runner must honor
                            // the same contract before entering compiled AIR V2.
                            let target_type = expected_type_idx
                                .map(|ty| interp.c_type_factory.get(ty))
                                .unwrap_or(std::ptr::null_mut());
                            let source_type = (*raw).t;
                            if source_type == target_type
                                || source_type.is_null()
                                || target_type.is_null()
                            {
                                NanBoxedValue::from_ptr(raw as usize)
                            } else if (*source_type).kind != hl::hl_type_kind_HOBJ {
                                interp.dynamic_to_value_for_kind(raw, kind)
                            } else {
                                type FnCastp = unsafe extern "C" fn(
                                    *mut c_void,
                                    *mut c_void,
                                    *mut c_void,
                                )
                                    -> *mut c_void;
                                let castp: FnCastp = std::mem::transmute(interp.fn_dyn_castp);
                                let mut data = raw as *mut c_void;
                                let casted = castp(
                                    &mut data as *mut _ as *mut c_void,
                                    source_type.cast(),
                                    target_type.cast(),
                                );
                                if casted.is_null() {
                                    NanBoxedValue::null()
                                } else {
                                    NanBoxedValue::from_ptr(casted as usize)
                                }
                            }
                        } else {
                            interp.dynamic_to_value_for_kind(raw, kind)
                        };
                        args_v.push(value);
                    }
                }
                match interp.call_function(bytecode, &*ctx.resolver, findex, &args_v) {
                    Ok(v) => {
                        let ret_idx = func_of(&interp.targets, findex)
                            .and_then(|fi| {
                                bytecode.types[bytecode.functions[fi].type_.0]
                                    .fun
                                    .as_ref()
                                    .map(|f| f.ret.0)
                            })
                            .unwrap_or(0);
                        let kind = bytecode.types[ret_idx].kind;
                        let scalar = matches!(
                            kind,
                            hl::hl_type_kind_HI32
                                | hl::hl_type_kind_HUI8
                                | hl::hl_type_kind_HUI16
                                | hl::hl_type_kind_HI64
                                | hl::hl_type_kind_HF32
                                | hl::hl_type_kind_HF64
                                | hl::hl_type_kind_HBOOL
                        );
                        // Box the result as a vdynamic* for the native caller.
                        // Thread bodies ignore it, but the virtual-dispatch
                        // fallback (hlp_vcall_virtual_hashed) needs real values —
                        // silently returning null turned hasNext() into false.
                        // Pointer-shaped return types remain raw: notably HBYTES
                        // is carried by NanBox's distinct bytes tag, so testing
                        // `is_ptr()` alone boxed an `__string` result and made the
                        // buffer interpret the vdynamic header as UTF-16.
                        if v.is_void() || v.is_null() {
                            std::ptr::null_mut()
                        } else if !scalar {
                            v.as_ptr() as *mut c_void
                        } else {
                            // Primitive: box via hlp_make_dyn with the callee's
                            // declared return type.
                            // hlp_make_dyn reads the bytes its type names: an
                            // HF32 box takes an f32, not the f64 a value holds.
                            let mut raw = if kind == hl::hl_type_kind_HF32 {
                                (v.as_f64() as f32).to_bits() as i64
                            } else {
                                interp.value_to_i64(v, kind)
                            };
                            let c_t = interp.c_type_factory.get(ret_idx) as *mut c_void;
                            if interp.fn_make_dyn.is_null() || c_t.is_null() {
                                std::ptr::null_mut()
                            } else {
                                let make_dyn: unsafe extern "C" fn(
                                    *mut c_void,
                                    *mut c_void,
                                )
                                    -> *mut c_void = std::mem::transmute(interp.fn_make_dyn);
                                make_dyn(&mut raw as *mut i64 as *mut c_void, c_t)
                            }
                        }
                    }
                    Err(e) => {
                        if is_fiber_root {
                            eprintln!("[ash] fiber thread uncaught exception: {:#}", e);
                            std::ptr::null_mut()
                        } else {
                            // Native virtual/dynamic helpers re-enter AIR V2
                            // through this same runner. Their call_native boundary
                            // has an HL trap armed, so preserve normal Haxe
                            // exception semantics instead of silently converting
                            // the exception to null.
                            HLInterpreter::raise_stub_bridge_failure(&*ctx.resolver, findex, e)
                        }
                    }
                }
            }
        }
        unsafe extern "C" fn fiber_switch_runner(from: u32, to: u32) {
            unsafe {
                let Some(ctx) = (&raw const CLOSURE_RUN_CTX).as_ref().unwrap().as_ref() else {
                    return;
                };
                let interp = &mut *ctx.interp;
                let outgoing = std::mem::take(&mut interp.stack);
                if !outgoing.is_empty() {
                    let replaced = interp.fiber_stacks.insert(from, outgoing);
                    debug_assert!(
                        replaced.is_none(),
                        "fiber {from} already had a suspended stack"
                    );
                }
                interp.stack = interp.fiber_stacks.remove(&to).unwrap_or_default();
                interp.sync_gc_scan_roots();
            }
        }
        unsafe extern "C" fn resolve_stack_symbol(
            symbol: *mut c_void,
            _buffer: *mut u8,
            buffer_len: *mut i32,
        ) -> *mut u8 {
            unsafe {
                if symbol.is_null() {
                    return std::ptr::null_mut();
                }
                let symbol = symbol.cast::<u16>();
                let mut len = 0usize;
                while *symbol.add(len) != 0 {
                    len += 1;
                }
                if !buffer_len.is_null() {
                    *buffer_len = len.min(i32::MAX as usize) as i32;
                }
                symbol.cast::<u8>()
            }
        }
        unsafe extern "C" fn capture_stack_runner(output: *mut *mut c_void, capacity: i32) -> i32 {
            unsafe {
                let Some(ctx) = (&raw const CLOSURE_RUN_CTX).as_ref().unwrap().as_ref() else {
                    return 0;
                };
                // `prepare_call_stack` owns scratch Vecs on the one
                // `HLInterpreter`. Compiled AIR V2 workers have native frames and
                // may throw concurrently, so touching that main-lane scratch
                // storage here races both the interpreter and other workers.
                // Returning an empty interpreted stack is correct for this lane;
                // the native trap/JIT frames remain available to the ordinary
                // exception machinery.
                if !ctx.fiber_is_worker_lane.is_null() {
                    let is_worker: unsafe extern "C" fn() -> bool =
                        std::mem::transmute(ctx.fiber_is_worker_lane);
                    if is_worker() {
                        return 0;
                    }
                }
                let interp = &mut *ctx.interp;
                if output.is_null() {
                    let frame_hint = (&*ctx.resolver)
                        .resolve_function("std", "hlp_call_stack_frame")
                        .ok()
                        .filter(|address| !address.is_null())
                        .map_or(std::ptr::null(), |address| {
                            let get_frame: unsafe extern "C" fn() -> *const usize =
                                std::mem::transmute(address);
                            get_frame()
                        });
                    let count =
                        interp.prepare_call_stack(interp.current(&*ctx.bytecode), frame_hint) as i32;
                    // A throw's trace is also what `exceptionStack()` answers
                    // with, on a walker frame that catches a compiled callee's
                    // throw; the walker's own throws fill it directly.
                    if !ctx.capturing_exception.is_null() {
                        let capturing: unsafe extern "C" fn() -> bool =
                            std::mem::transmute(ctx.capturing_exception);
                        if capturing() {
                            interp.exception_stack_symbols = interp.call_stack_symbols.clone();
                        }
                    }
                    count
                } else {
                    interp.write_call_stack(output, capacity)
                }
            }
        }
        unsafe {
            let worker_compilation = self.tiered_runtime.is_some();
            let fiber_is_root_closure = native_resolver
                .resolve_function("std", "hlp_fiber_is_root_closure")
                .unwrap_or(std::ptr::null_mut());
            let fiber_is_worker_lane = native_resolver
                .resolve_function("std", "hlp_fiber_is_worker_lane")
                .unwrap_or(std::ptr::null_mut());
            let jit_closure_runner = native_resolver
                .resolve_function("std", "hlp_jit_closure_runner")
                .unwrap_or(std::ptr::null_mut());
            let capturing_exception = native_resolver
                .resolve_function("std", "hlp_capturing_exception")
                .unwrap_or(std::ptr::null_mut());
            CLOSURE_RUN_CTX = Some(ClosureRunCtx {
                interp: self as *mut _,
                bytecode: bytecode as *const _,
                resolver: native_resolver as *const _,
                fiber_is_root_closure,
                fiber_is_worker_lane,
                jit_closure_runner,
                capturing_exception,
                compiled_stub_ctx: self
                    .tiered_runtime
                    .as_ref()
                    .map(|tiered| Arc::clone(&tiered.shared_ctx)),
            });
            let set = native_resolver
                .resolve_function("std", "hlp_set_closure_runner")
                .unwrap_or(std::ptr::null_mut());
            if !set.is_null() {
                type SetRunner = unsafe extern "C" fn(
                    unsafe extern "C" fn(*mut c_void, *mut *mut c_void, i32) -> *mut c_void,
                );
                let f: SetRunner = std::mem::transmute(set);
                f(fiber_closure_runner);
            }
            let set_boundary = native_resolver
                .resolve_function("std", "hlp_set_trap_boundary")
                .unwrap_or(std::ptr::null_mut());
            if !set_boundary.is_null() {
                type SetBoundary = unsafe extern "C" fn(
                    unsafe extern "C" fn(
                        Option<FnTrapSetup>,
                        Option<FnTrapRemove>,
                        Option<FnTrapCallback>,
                        *mut c_void,
                    ) -> i32,
                );
                let f: SetBoundary = std::mem::transmute(set_boundary);
                f(ash_interp_run_with_hl_trap);
            }
            let set_switch = native_resolver
                .resolve_function("std", "hlp_set_fiber_switch_hook")
                .unwrap_or(std::ptr::null_mut());
            if !set_switch.is_null() {
                type SetSwitch = unsafe extern "C" fn(unsafe extern "C" fn(u32, u32));
                let f: SetSwitch = std::mem::transmute(set_switch);
                f(fiber_switch_runner);
            }
            let set_worker_mode = native_resolver
                .resolve_function("std", "hlp_set_compiled_worker_mode")
                .unwrap_or(std::ptr::null_mut());
            if !set_worker_mode.is_null() {
                let set_mode: unsafe extern "C" fn(bool) = std::mem::transmute(set_worker_mode);
                set_mode(worker_compilation);
            }
            let set_llvm_stack_mode = native_resolver
                .resolve_function("std", "hlp_set_llvm_fiber_stack_mode")
                .unwrap_or(std::ptr::null_mut());
            if !set_llvm_stack_mode.is_null() {
                let set_mode: unsafe extern "C" fn(bool) = std::mem::transmute(set_llvm_stack_mode);
                let llvm_can_compile_in_fiber = cfg!(feature = "llvm")
                    && self.tiered_runtime.as_ref().is_some_and(|tiered| {
                        matches!(tiered.config.tier_mode, TierMode::Auto | TierMode::Llvm)
                    });
                set_mode(llvm_can_compile_in_fiber);
            }
            let set_stub_resolver = native_resolver
                .resolve_function("std", "hlp_set_stub_resolver")
                .unwrap_or(std::ptr::null_mut());
            if !set_stub_resolver.is_null() {
                let set_resolver: unsafe extern "C" fn(unsafe extern "C" fn(i32) -> *mut ()) =
                    std::mem::transmute(set_stub_resolver);
                set_resolver(jit_stub_resolver);
            }
            let set_thread_root_resolver = native_resolver
                .resolve_function("std", "hlp_set_thread_root_resolver")
                .unwrap_or(std::ptr::null_mut());
            if !set_thread_root_resolver.is_null() {
                let set_resolver: unsafe extern "C" fn(unsafe extern "C" fn(i32) -> *mut ()) =
                    std::mem::transmute(set_thread_root_resolver);
                set_resolver(jit_thread_root_resolver);
            }
            let setup_exception = native_resolver
                .resolve_function("std", "hlp_setup_exception")
                .unwrap_or(std::ptr::null_mut());
            if !setup_exception.is_null() {
                type SetupException = unsafe extern "C" fn(
                    unsafe extern "C" fn(*mut c_void, *mut u8, *mut i32) -> *mut u8,
                    unsafe extern "C" fn(*mut *mut c_void, i32) -> i32,
                );
                let setup: SetupException = std::mem::transmute(setup_exception);
                setup(resolve_stack_symbol, capture_stack_runner);
            }
        }

        // Register the JIT stub-call bridge: tiered/promoted code guards every
        // indirect call against interpreter stub sentinels (findex+1) left in
        // shared functions_ptrs/vtable/closure slots and re-enters the
        // interpreter through this bridge instead of SIGBUSing on them.
        // Args/result are raw i64 words per the callee's declared bytecode
        // signature (see ash_core::stub_bridge for the encoding contract).
        // Same raw-pointer-context justification as the closure runner above:
        // JIT code only runs within execute_entrypoint's dynamic extent, on
        // this OS thread.
        unsafe extern "C" fn jit_stub_resolver(findex: i32) -> *mut () {
            unsafe {
                if findex < 0 {
                    return std::ptr::null_mut();
                }
                let Some(ctx) = (&raw const CLOSURE_RUN_CTX).as_ref().unwrap().as_ref() else {
                    return std::ptr::null_mut();
                };
                let Some(shared) = ctx.compiled_stub_ctx.as_ref() else {
                    return std::ptr::null_mut();
                };
                // The mutator must not park behind a broker's compile. A worker
                // lane has no interpreter to fall back to, so it still waits.
                let is_worker = if ctx.fiber_is_worker_lane.is_null() {
                    false
                } else {
                    let is_worker: unsafe extern "C" fn() -> bool =
                        std::mem::transmute(ctx.fiber_is_worker_lane);
                    is_worker()
                };
                // With an interpreter to fall back to, a callee that is not
                // compiled yet is run there and promoted by the ladder like
                // any other; compiling it here would put a tier-0 compile on
                // the mutator for every cold callee compiled code reaches.
                if !is_worker && !shared.compiled_only && !stub_compile_enabled() {
                    return std::ptr::null_mut();
                }
                resolve_worker_stub(shared, findex as usize, is_worker)
            }
        }

        /// Apply a staged reload from the native `hl.Api.checkReload` that
        /// compiled code called. Only on the thread of the interpreter: a
        /// reload staged by another stays staged until its next poll.
        unsafe extern "C" fn apply_reload_from_compiled() {
            unsafe {
                if INTERPRETER_THREAD.get() != Some(&std::thread::current().id()) {
                    return;
                }
                let Some(ctx) = (&raw const CLOSURE_RUN_CTX).as_ref().unwrap().as_ref() else {
                    return;
                };
                (&mut *ctx.interp).poll_reload(&*ctx.resolver);
            }
        }

        unsafe extern "C" fn jit_thread_root_resolver(findex: i32) -> *mut () {
            unsafe {
                let Some(ctx) = (&raw const CLOSURE_RUN_CTX).as_ref().unwrap().as_ref() else {
                    return std::ptr::null_mut();
                };
                let Some(shared) = ctx.compiled_stub_ctx.as_ref() else {
                    return std::ptr::null_mut();
                };
                let Ok(findex) = usize::try_from(findex) else {
                    return std::ptr::null_mut();
                };
                resolve_worker_stub(shared, findex, true)
            }
        }

        unsafe extern "C" fn jit_stub_call_bridge(
            findex: i32,
            caller_findex: i32,
            args: *const i64,
            nargs: i32,
        ) -> i64 {
            unsafe {
                let Some(ctx) = (&raw const CLOSURE_RUN_CTX).as_ref().unwrap().as_ref() else {
                    // Without the context there is no resolver to throw through
                    // and no interpreter to run the callee: the only honest
                    // outcomes are abort or a poison return, and a poison return
                    // is a delayed crash somewhere else.
                    eprintln!(
                        "[ash] FATAL: stub bridge called for findex {} with no interpreter \
                     context registered; aborting rather than returning a poison value",
                        findex
                    );
                    std::process::abort();
                };
                if !ctx.fiber_is_worker_lane.is_null() {
                    let is_worker: unsafe extern "C" fn() -> bool =
                        std::mem::transmute(ctx.fiber_is_worker_lane);
                    if is_worker() {
                        HLInterpreter::raise_stub_bridge_failure(
                            &*ctx.resolver,
                            findex.max(0) as usize,
                            anyhow!(
                                "compiled worker reached unprepared JIT sentinel for findex {}",
                                findex
                            ),
                        );
                    }
                }
                let interp = &mut *ctx.interp;
                let bytecode = interp.current(&*ctx.bytecode);
                let resolver = &*ctx.resolver;
                let findex = findex as usize;

                // The callee's declared signature drives raw-word decoding.
                let type_idx = if let Some(fi) = func_of(&interp.targets, findex) {
                    bytecode.functions[fi].type_.0
                } else if let Some(ni) = native_of(&interp.targets, findex) {
                    bytecode.natives[ni].type_.0
                } else {
                    HLInterpreter::raise_stub_bridge_failure(
                        resolver,
                        findex,
                        anyhow!("stub bridge: unknown findex {}", findex),
                    );
                };
                let Some(fun) = bytecode.types[type_idx].fun.as_ref() else {
                    HLInterpreter::raise_stub_bridge_failure(
                        resolver,
                        findex,
                        anyhow!("stub bridge: findex {} has no function type", findex),
                    );
                };

                let nargs = nargs.max(0) as usize;
                let raw_args: &[i64] = if nargs == 0 || args.is_null() {
                    &[]
                } else {
                    std::slice::from_raw_parts(args, nargs)
                };
                let mut vals: Vec<NanBoxedValue> = Vec::with_capacity(raw_args.len());
                for (i, &raw) in raw_args.iter().enumerate() {
                    let kind = fun
                        .args
                        .get(i)
                        .map(|a| bytecode.types[a.0].kind)
                        .unwrap_or(hl::hl_type_kind_HDYN);
                    vals.push(interp.wrap_native_result(raw, kind));
                }
                let ret_kind = bytecode.types[fun.ret.0].kind;

                let caller = usize::try_from(caller_findex)
                    .ok()
                    .and_then(|caller| func_of(&interp.targets, caller));
                if let Some(caller) = caller {
                    interp.jit_bridge_callers.push(caller);
                }
                interp.note_entered_from_compiled(findex);
                let result = interp.call_function(bytecode, resolver, findex, &vals);
                if caller.is_some() {
                    interp.jit_bridge_callers.pop();
                }

                match result {
                    Ok(v) => {
                        // The bridge is the inverse of `call_compiled_function`:
                        // interpreter Dynamic registers may carry primitives
                        // inline, but compiled AIR V2 consumes and returns a
                        // `vdynamic*`. Returning integer 2 as word 0x2 makes the
                        // first compiled SafeCast dereference address 0x2.
                        let v = if matches!(
                            ret_kind,
                            hl::hl_type_kind_HDYN
                                | hl::hl_type_kind_HNULL
                                | hl::hl_type_kind_HDYNOBJ
                        ) {
                            interp.box_for_compiled_dynamic_value(v)
                        } else {
                            v
                        };
                        if crate::tiering::env_flag!("ASH_DBG_STUB") {
                            eprintln!(
                                "[stub] call findex={findex} ret_kind={ret_kind} value={v:?}"
                            );
                        }
                        interp.value_to_i64(v, ret_kind)
                    }
                    // Every failure leaves through the native trap chain — see
                    // `raise_stub_bridge_failure`. Returning a value here would
                    // hand compiled code a word it is about to use as a pointer.
                    Err(e) => HLInterpreter::raise_stub_bridge_failure(resolver, findex, e),
                }
            }
        }
        ash_core::stub_bridge::set_stub_resolver(jit_stub_resolver);
        ash_core::stub_bridge::set_stub_call_bridge(jit_stub_call_bridge);
        let _ = INTERPRETER_THREAD.set(std::thread::current().id());
        if let Ok(set_apply) = native_resolver.resolve_function("std", "hlp_set_reload_apply") {
            type FnSetApply = unsafe extern "C" fn(unsafe extern "C" fn());
            let set_apply: FnSetApply = unsafe { std::mem::transmute(set_apply) };
            unsafe { set_apply(apply_reload_from_compiled) };
        }

        let entry_findex = bytecode.entrypoint as usize;
        let result = self.call_function(bytecode, native_resolver, entry_findex, &[]);

        // After main() returns, run the VM event loop.
        // haxe.MainLoop registers its tick function via hlp_sys_set_loop.
        // The HashLink VM calls this in a loop after the entrypoint returns.
        // This is what drives callbacks, timers, and the render loop.
        let get_loop = native_resolver
            .resolve_function("std", "hlp_sys_get_loop")
            .unwrap_or(std::ptr::null_mut());
        // Diagnostic, not output. It was unconditional, so every run printed a
        // pointer to stderr -- which the parity harness compares against an
        // oracle that will never print it.
        if env_flag!("ASH_TRACE_NATIVE") {
            eprintln!("[ash] Post-main: hlp_sys_get_loop={:p}", get_loop);
        }
        if !get_loop.is_null() {
            type FnGetLoop = unsafe extern "C" fn() -> *mut c_void;
            let get: FnGetLoop = unsafe { std::mem::transmute(get_loop) };
            let loop_fn = unsafe { get() };
            if !loop_fn.is_null() {
                // The loop function is a vclosure — extract findex from stub pointer
                let cl = loop_fn as *const hl::_vclosure;
                let loop_fun = unsafe { (*cl).fun as usize };
                let findex = if (loop_fun as u64) < ash_core::stub_bridge::STUB_SENTINEL_LIMIT {
                    loop_fun.wrapping_sub(1)
                } else {
                    // `hlp_sys_set_loop` was called from compiled code, so
                    // the closure carries a real entry address.
                    match self.findex_for_code_addr(loop_fun) {
                        Some(fi) => fi,
                        None => {
                            return Err(anyhow!(
                                "VM event loop closure has an unknown compiled target"
                            ));
                        }
                    }
                };
                let bound = unsafe {
                    if (*cl).hasValue != 0 {
                        Some(HLInterpreter::bound_arg((*cl).value))
                    } else {
                        None
                    }
                };
                eprintln!("[ash] Entering VM event loop (findex={})", findex);
                // SDL pumping + frame pacing lives in the stdlib (lock_wait is a
                // pure counter check per HashLink !HL_THREADS semantics), so the
                // VM loop drives it: one pump + ~16ms sleep per tick.
                let pump = native_resolver
                    .resolve_function("std", "hlp_pump_and_sleep")
                    .unwrap_or(std::ptr::null_mut());
                type FnPump = unsafe extern "C" fn();
                loop {
                    // Between frames the program is in no native, so a reload a host staged is
                    // applied here; a frame compiled all the way through returns into no call of
                    // the interpreter's own that would apply it.
                    self.apply_pending_reload(native_resolver);
                    let mut args = Vec::new();
                    if let Some(v) = bound {
                        args.push(v);
                    }
                    // The callee has copied the arguments into its own
                    // registers by the time this returns, so the buffer can go
                    // back before the result is even examined.
                    let call_result = self.call_function(bytecode, native_resolver, findex, &args);
                    if self.arg_pool.len() < POOL_CAP {
                        args.clear();
                        self.arg_pool.push(args);
                    }
                    match call_result {
                        Ok(_) => {}
                        Err(e) => {
                            eprintln!("[ash] VM event loop error: {:#}", e);
                            break;
                        }
                    }
                    if !pump.is_null() {
                        unsafe {
                            let f: FnPump = std::mem::transmute(pump);
                            f();
                        }
                    }
                }
            }
        }

        result
    }

    /// Initialize bytecode constants into the globals array.
    /// Constants are pre-allocated global type singletons that must be
    /// initialized before the entrypoint runs.
    /// The C `hl_type` of type index `ti`, for a host that allocates
    /// instances of a class it registered (`hlp_alloc_obj` takes it).
    pub fn c_type_of(&self, ti: usize) -> *mut c_void {
        self.c_type_factory.get(ti) as *mut c_void
    }

    /// Give every host-registered class its class object, the way a
    /// program's static init does for its own: allocate the `$Class`
    /// companion, store it in the class's global slot (which is where
    /// `hlp_type_get_global` reads), and fill `__type__` and `__name__`.
    /// Bound fields -- `__constructor__` when the class has a ctor -- are
    /// closures `hlp_alloc_obj` creates from the companion's bindings.
    fn init_host_classes(&mut self, bytecode: &DecodedBytecode) -> Result<()> {
        if bytecode.host_classes.is_empty() {
            return Ok(());
        }
        if self.fn_alloc_obj.is_null() || self.fn_get_obj_rt.is_null() {
            return Err(anyhow!(
                "host classes need hlp_alloc_obj and hlp_get_obj_rt from ash_std"
            ));
        }
        let alloc: FnAllocObj = unsafe { std::mem::transmute(self.fn_alloc_obj) };
        let get_rt: FnGetObjRt = unsafe { std::mem::transmute(self.fn_get_obj_rt) };
        // Flat field index -> byte offset, per `hlp_get_obj_rt`, which counts
        // every ancestor's fields first.
        let field_offset = |rt: *const hl_runtime_obj, index: usize| -> Option<usize> {
            if rt.is_null() || index >= unsafe { (*rt).nfields } as usize {
                return None;
            }
            Some(unsafe { *(*rt).fields_indexes.add(index) } as usize)
        };
        let flat_field = |ti: usize, name: &str| -> Option<usize> {
            let mut chain = Vec::new();
            let mut cur = Some(ti);
            while let Some(i) = cur {
                let obj = bytecode.types.get(i)?.obj.as_ref()?;
                chain.push(obj);
                cur = obj.super_.as_ref().map(|s| s.0);
            }
            let mut base = 0;
            for obj in chain.iter().rev() {
                if let Some(p) = obj.fields.iter().position(|f| f.name == name) {
                    return Some(base + p);
                }
                base += obj.fields.len();
            }
            None
        };
        let string_type = bytecode.type_index_of("String");
        let (gd, nglobals) = self.c_type_factory.globals_data();

        for entry in &bytecode.host_classes {
            let class_t = self.c_type_factory.get(entry.type_index) as *mut c_void;
            let companion_t = self.c_type_factory.get(entry.companion_index) as *mut c_void;
            if class_t.is_null() || companion_t.is_null() {
                return Err(anyhow!(
                    "host class `{}` has no C type; was it registered before the interpreter was built?",
                    entry.name
                ));
            }
            let class_obj = unsafe { alloc(companion_t) };
            if class_obj.is_null() {
                return Err(anyhow!(
                    "could not allocate the class object of `{}`",
                    entry.name
                ));
            }
            // Both stores, as `init_constants` does: the Vec the interpreter
            // reads and the C array the GC scans and `global_value` points at.
            if entry.global_index < self.globals.len() {
                self.globals[entry.global_index] = NanBoxedValue::from_ptr(class_obj as usize);
            }
            if !gd.is_null() && entry.global_index < nglobals {
                unsafe { *gd.add(entry.global_index) = class_obj };
            }

            let rt = unsafe { get_rt(companion_t) } as *const hl_runtime_obj;
            if let Some(off) =
                flat_field(entry.companion_index, "__type__").and_then(|i| field_offset(rt, i))
            {
                unsafe { *((class_obj as *mut u8).add(off) as *mut *mut c_void) = class_t };
            }
            let name_slot =
                flat_field(entry.companion_index, "__name__").and_then(|i| field_offset(rt, i));
            if let (Some(off), Some(st)) = (name_slot, string_type) {
                let string_t = self.c_type_factory.get(st) as *mut c_void;
                let string_rt = unsafe { get_rt(string_t) } as *const hl_runtime_obj;
                let name_obj = unsafe { alloc(string_t) };
                let bytes_off = flat_field(st, "bytes").and_then(|i| field_offset(string_rt, i));
                let length_off = flat_field(st, "length").and_then(|i| field_offset(string_rt, i));
                if let (false, Some(b), Some(l)) = (name_obj.is_null(), bytes_off, length_off) {
                    let mut utf16: Vec<u16> = entry.name.encode_utf16().collect();
                    let length = utf16.len() as i32;
                    utf16.push(0);
                    let bytes = utf16.as_ptr();
                    std::mem::forget(utf16);
                    unsafe {
                        *((name_obj as *mut u8).add(b) as *mut *const u16) = bytes;
                        *((name_obj as *mut u8).add(l) as *mut i32) = length;
                        *((class_obj as *mut u8).add(off) as *mut *mut c_void) = name_obj;
                    }
                }
            }
        }
        Ok(())
    }

    fn init_constants(
        &mut self,
        bytecode: &DecodedBytecode,
        native_resolver: &NativeFunctionResolver,
    ) -> Result<()> {
        if bytecode.constants.is_empty() {
            return Ok(());
        }

        // Resolve hlp_alloc_closure_void for function-typed constant fields
        let fn_alloc_closure_void = native_resolver
            .resolve_function("std", "hlp_alloc_closure_void")
            .unwrap_or(std::ptr::null_mut());

        for constant in &bytecode.constants {
            let global_idx = constant.global as usize;
            if global_idx >= bytecode.globals.len() {
                continue;
            }

            let type_idx = bytecode.globals[global_idx].0;
            let hl_type_rust = &bytecode.types[type_idx];
            let c_type_ptr = self.c_type_factory.get(type_idx);

            if c_type_ptr.is_null() {
                continue;
            }

            let kind = hl_type_rust.kind;

            if kind == hl::hl_type_kind_HOBJ || kind == hl::hl_type_kind_HSTRUCT {
                let obj_data = match hl_type_rust.obj.as_ref() {
                    Some(o) => o,
                    None => continue,
                };

                // Allocate the object via hlp_alloc_obj
                let alloc_fn = self.fn_alloc_obj;
                if alloc_fn.is_null() {
                    continue;
                }

                let f: FnAllocObj = unsafe { std::mem::transmute(alloc_fn) };
                let obj_ptr = unsafe { f(c_type_ptr as *mut c_void) };
                if obj_ptr.is_null() {
                    continue;
                }

                // Store in globals — BOTH stores, like the SetGlobal opcode.
                //
                // `self.globals` is a Rust Vec: malloc memory the conservative
                // scanner never sees. `globals_data` is the C array registered
                // as a GC root. A constant written only to the Vec — which is
                // what this did, with a comment warning about descriptor
                // slots that actually concerns `(*obj).global_value`, a
                // DIFFERENT pointer — has no root at all: it survives only
                // while some scanned register happens to reference it, and
                // any collection in a gap reclaims it. That was this
                // codebase's oldest intermittent corruption: string constants
                // (every string literal is one) dying under ASH_GC_STRESS,
                // and the map tests' nondeterminism reading freed keys.
                self.globals[global_idx] = NanBoxedValue::from_ptr(obj_ptr as usize);
                {
                    let (gd, nglobals) = self.c_type_factory.globals_data();
                    if !gd.is_null() && global_idx < nglobals {
                        unsafe { *gd.add(global_idx) = obj_ptr };
                    }
                }

                // Update the global_value slot ONLY when this constant IS the class descriptor
                // for its type (i.e., global_idx == type.obj.global_value - 1).
                // Do NOT update for regular instances (e.g., String constants), which would
                // overwrite the class descriptor slot with a plain data object.
                unsafe {
                    let obj = (*c_type_ptr).__bindgen_anon_1.obj;
                    if !obj.is_null() && !(*obj).global_value.is_null() {
                        let (gd, _) = self.c_type_factory.globals_data();
                        let slot_offset = (*obj).global_value.offset_from(gd as *const *mut c_void);
                        if slot_offset >= 0 && slot_offset as usize == global_idx {
                            *(*obj).global_value = obj_ptr;
                        }
                    }
                }

                // Get runtime object to compute field offsets
                let get_rt = self.fn_get_obj_rt;
                if get_rt.is_null() || constant.fields.is_empty() {
                    continue;
                }

                let rt = unsafe {
                    let get_rt_fn: FnGetObjRt = std::mem::transmute(get_rt);
                    get_rt_fn(c_type_ptr as *mut c_void) as *const hl_runtime_obj
                };

                if rt.is_null() {
                    continue;
                }

                // Calculate field start offset (skip parent fields)
                let start = unsafe { (*rt).nfields as usize - obj_data.fields.len() };

                // Get module context for function pointer stubs
                let module_ctx = self.c_type_factory.module_ctx();

                // Fill in constant fields
                for (j, &field_value) in constant.fields.iter().enumerate() {
                    if j >= obj_data.fields.len() {
                        break;
                    }

                    let field_type_idx = obj_data.fields[j].type_.0;
                    let field_kind = bytecode.types[field_type_idx].kind;
                    let field_c_type = self.c_type_factory.get(field_type_idx);

                    let field_offset = unsafe { *(*rt).fields_indexes.add(j + start) };
                    let field_addr = unsafe { (obj_ptr as *mut u8).add(field_offset as usize) };

                    match field_kind {
                        hl::hl_type_kind_HFUN | hl::hl_type_kind_HMETHOD => {
                            // field_value is a findex - create closure
                            if !fn_alloc_closure_void.is_null() {
                                let findex = field_value as usize;
                                let func_ptr = unsafe {
                                    if !module_ctx.is_null()
                                        && !(*module_ctx).functions_ptrs.is_null()
                                    {
                                        *(*module_ctx).functions_ptrs.add(findex)
                                    } else {
                                        (findex + 1) as *mut c_void
                                    }
                                };

                                let alloc_cl: FnAllocClosureVoid =
                                    unsafe { std::mem::transmute(fn_alloc_closure_void) };
                                let closure =
                                    unsafe { alloc_cl(field_c_type as *mut c_void, func_ptr) };
                                if !closure.is_null() {
                                    unsafe {
                                        *(field_addr as *mut *mut c_void) = closure;
                                    }
                                }
                            }
                        }
                        k if k == hl::hl_type_kind_HOBJ || k == hl::hl_type_kind_HSTRUCT => {
                            // field_value is a global index reference
                            let ref_global = field_value as usize;
                            if ref_global < self.globals.len() {
                                let ref_val = self.globals[ref_global];
                                unsafe {
                                    *(field_addr as *mut usize) = if ref_val.is_null() {
                                        0
                                    } else {
                                        ref_val.as_ptr()
                                    };
                                }
                            }
                        }
                        hl::hl_type_kind_HBYTES => {
                            // field_value is a string index → convert to UTF-16 pointer
                            let str_idx = field_value as usize;
                            if let Some(ptr) = self.intern_utf16_string(bytecode, str_idx) {
                                unsafe {
                                    *(field_addr as *mut *const u16) = ptr;
                                }
                            }
                        }
                        hl::hl_type_kind_HTYPE => {
                            // field_value is a type index → store c_type pointer (8 bytes)
                            let type_ptr = self.c_type_factory.get(field_value as usize);
                            unsafe {
                                *(field_addr as *mut usize) = type_ptr as usize;
                            }
                        }
                        hl::hl_type_kind_HI32
                        | hl::hl_type_kind_HBOOL
                        | hl::hl_type_kind_HUI8
                        | hl::hl_type_kind_HUI16 => {
                            // field_value is an index into ints table
                            let int_val = bytecode
                                .ints
                                .get(field_value as usize)
                                .copied()
                                .unwrap_or(field_value);
                            unsafe {
                                *(field_addr as *mut i32) = int_val;
                            }
                        }
                        hl::hl_type_kind_HI64 => {
                            let int_val = bytecode
                                .ints
                                .get(field_value as usize)
                                .copied()
                                .unwrap_or(field_value);
                            unsafe {
                                *(field_addr as *mut i64) = int_val as i64;
                            }
                        }
                        hl::hl_type_kind_HF64 => {
                            let float_val = bytecode
                                .floats
                                .get(field_value as usize)
                                .copied()
                                .unwrap_or(0.0);
                            unsafe {
                                *(field_addr as *mut f64) = float_val;
                            }
                        }
                        hl::hl_type_kind_HF32 => {
                            let float_val = bytecode
                                .floats
                                .get(field_value as usize)
                                .copied()
                                .unwrap_or(0.0);
                            unsafe {
                                *(field_addr as *mut f32) = float_val as f32;
                            }
                        }
                        _ => {
                            // All other types are pointer-like (HARRAY, HDYN, HENUM, etc.)
                            // field_value=0 means null; otherwise it's a global index.
                            if field_value == 0 {
                                unsafe {
                                    *(field_addr as *mut usize) = 0;
                                }
                            } else {
                                let ref_global = field_value as usize;
                                if ref_global < self.globals.len() {
                                    let ref_val = self.globals[ref_global];
                                    unsafe {
                                        *(field_addr as *mut usize) = if ref_val.is_null() {
                                            0
                                        } else {
                                            ref_val.as_ptr()
                                        };
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }

        // Reconcile the two global stores into one view.
        //
        // There are two: `self.globals`, which the interpreter reads first, and
        // `globals_data`, the flat C array that native and *compiled* code
        // read. Neither was complete. Native code writes global_value slots
        // during binding setup that the interpreter never saw, and the constant
        // loop above writes `self.globals` for every constant but `globals_data`
        // only for class descriptors -- so a plain constant like the "\n" that
        // `Sys.println` appends lived in one store and was null in the other.
        //
        // The interpreter never noticed, because it falls back to `globals_data`
        // only when its own slot is null. Compiled code has no such fallback:
        // Cranelift's GetGlobal loads the `globals_data` slot address directly,
        // so it read null where the interpreter read a string. That is what kept
        // the tier's field-access gate shut -- the defect was never in the field
        // offsets, it was that admitting Field made these functions eligible at
        // all.
        //
        // Whichever store has a value wins; a slot set in both is left alone.
        let (gd, nglobals) = self.c_type_factory.globals_data();
        if !gd.is_null() {
            let n = nglobals.min(self.globals.len());
            for (i, slot) in self.globals.iter_mut().enumerate().take(n) {
                let raw = unsafe { *gd.add(i) };
                if !raw.is_null() && slot.is_null() {
                    *slot = NanBoxedValue::from_ptr(raw as usize);
                }
            }
            for (i, slot) in self.globals.iter().enumerate().take(n) {
                if unsafe { *gd.add(i) }.is_null() && !slot.is_null() && !slot.is_void() {
                    unsafe { *gd.add(i) = slot.as_ptr() as *mut c_void };
                }
            }
        }

        Ok(())
    }

    /// Call a function by its findex.
    /// Record that `func_idx` has a loop whose header is `header_pc` and which
    /// has gone round enough times to be worth compiling.
    ///
    /// Promotion counts calls, so this is the only signal that reaches a
    /// function invoked once. nbody's `main` is the case: its ten million
    /// iterations live in a single invocation, and the profiler charges 22.7%
    /// of the whole run to `call_function` -- the boundary crossings from that
    /// interpreted loop into compiled `advance`.
    /// Feed a hot loop's back-edges into the ordinary promotion machinery.
    ///
    /// This is the whole of the interpreter's part in OSR. Promotion counts
    /// invocations, so a loop inside a function called once never crosses a
    /// threshold however long it runs -- nbody's `main` is ten million
    /// iterations of a single call. Ticking the bead from a back-edge makes it
    /// promotable on the same terms as any other function: through the ladder,
    /// Cranelift and then LLVM, compiled on the broker.
    ///
    /// It deliberately does not compile anything itself. An earlier version
    /// did, and that was the mistake: OSR is not a way to get code compiled,
    /// it is a way for a frame that is already running to pick up code the
    /// tiering has already produced. Compiling here bypassed the ladder,
    /// ignored `--jit-tier`, blocked the main thread, and left no path to tier
    /// up afterwards -- one error with four symptoms.
    fn note_hot_loop(&mut self, bytecode: &DecodedBytecode, func_idx: usize, header_pc: usize) {
        let findex = self.bytecode_findex_of(bytecode, func_idx);
        self.attach_late_entries();

        // Publish the header before ticking: a tick can be the one that
        // submits the LLVM compile, and the broker reads this map when that
        // compile finishes to know which entries to build.
        if self.hot_loops.insert((findex, header_pc)) {
            if let Some(t) = self.tiered_runtime.as_ref() {
                t.shared_ctx
                    .hot_loop_pcs
                    .lock()
                    .expect("hot_loop_pcs mutex poisoned")
                    .entry(findex)
                    .or_default()
                    .push(header_pc);
            }
            // Under the demand policy this findex has just earned the shared
            // configuration, and the bodies cached for it were prepared under
            // the cheap one. Dropping them here rather than at the next call
            // keeps the decision next to the evidence for it.
            if ash_core::air_pipeline::note_osr_demand(findex as i32) {
                self.ssa.forget(func_idx);
                self.air.forget(func_idx);
            }
            self.report_hot_loop(bytecode, func_idx, findex, header_pc);
            self.late_pending.insert((findex, header_pc));
        }
        // The compiled code reaches `entries` when a tick observes it, and the
        // tick below can come after a header's first notification. The entry
        // is attempted once the code has been seen, not just once.
        if !self.late_pending.is_empty()
            && self.late_pending.contains(&(findex, header_pc))
            && self
                .tiered_runtime
                .as_ref()
                .and_then(|t| t.entries.get(findex))
                .is_some_and(|e| e.is_some())
        {
            self.late_pending.remove(&(findex, header_pc));
            self.late_osr_entry(bytecode, func_idx, findex, header_pc);
        }

        // Tick the bead. The returned entry is the function's *normal* entry
        // point and is deliberately dropped: calling it would restart the
        // function from the top, which is the one thing a mid-loop transfer
        // must not do. Only the tick matters here.
        let _ = self.tiered_on_invoke(bytecode, findex, func_idx, false);
    }

    /// Build and attach ONE OSR entry for a header that turned hot after its
    /// function was already LLVM-promoted.
    ///
    /// The promote-time batch covers headers probed before the code landed;
    /// this covers the other order, which is the common one for the loop
    /// that matters — nbody's probes that drove promotion came from short
    /// init loops, and the 10M-iteration loop was reached only afterwards.
    ///
    /// This is a synchronous LLVM compile on the main thread — the thing the
    /// tiering otherwise never does — accepted here because it is one entry,
    /// once per truly-hot header, for a loop that is by definition still
    /// running: ~80ms of compile against seconds of remaining
    /// interpretation. It does not compile the FUNCTION (the ladder already
    /// did, on the broker); it builds the door into code that already
    /// exists.
    fn late_osr_entry(
        &mut self,
        bytecode: &DecodedBytecode,
        func_idx: usize,
        findex: usize,
        header_pc: usize,
    ) {
        if !osr_transfer_enabled() {
            return;
        }
        let Some(tiered) = self.tiered_runtime.as_ref() else {
            return;
        };
        let ctx = Arc::clone(&tiered.shared_ctx);
        // Some tier must have installed code for this findex — an entry is a
        // door into code that already exists.
        if self
            .tiered_runtime
            .as_ref()
            .and_then(|t| t.entries.get(findex))
            .and_then(|e| e.as_ref())
            .is_none()
        {
            return;
        }
        let llvm_installed = ctx
            .llvm_done
            .lock()
            .expect("llvm_done mutex poisoned")
            .contains(&findex);
        if !ash_core::air_pipeline::air_enabled() {
            return; // raw-opcode mode has no block_pcs to validate against
        }

        let raw = &bytecode.functions[func_idx];
        // Lowered as the interpreter walks it: OSR transfers by position.
        let cfg = ash_core::air_pipeline::interpreter_config_for(raw);
        let m = ash_core::air_pipeline::AshModule::new(bytecode).with_callees(cfg.callees);
        let Ok(opt) = ash_core::air_pipeline::optimized_with_config(&m, raw, cfg) else {
            return;
        };
        let plan = ash_core::osr::analyze(&opt.ir);
        let eligible = plan
            .entry_headers
            .iter()
            .any(|&h| opt.ser.block_pcs.get(h as usize) == Some(&header_pc));
        if !eligible {
            return;
        }

        // Prefer the fast door. A Cranelift entry costs ~1ms — cheap enough
        // to build synchronously right here, which matters because this runs
        // on the MAIN thread mid-loop. The LLVM entry is a promote-sized
        // compile and is only worth that stall when LLVM code is what is
        // installed; and even then, never while a broker holds the module
        // lock — `try_lock`, and a miss just retries on a later probe.
        let entry_addr: u64 = if !llvm_installed {
            let cl = ctx.cranelift.lock().expect("cranelift mutex poisoned");
            let Some(tier) = cl.as_ref().and_then(|o| o.as_ref()).cloned() else {
                return;
            };
            drop(cl);
            let Some(bound) = self
                .tiered_runtime
                .as_ref()
                .and_then(|t| t.beads.get(findex))
                .and_then(|b| b.as_ref())
            else {
                return;
            };
            // Off the mutator: the worker builds it and the probe that finds
            // it finished attaches it. The loop keeps interpreting meanwhile,
            // which is what it did during the compile before, without the
            // compile.
            if !late_entry_sync() {
                let job = LateEntryJob {
                    findex,
                    header_pc,
                    tier,
                    bead: Arc::clone(bound.bead()),
                    opt,
                    cfg,
                };
                let tiered = self.tiered_runtime.as_mut().expect("tiered runtime");
                let worker = tiered
                    .late_entries
                    .get_or_insert_with(LateEntryWorker::spawn);
                if worker.jobs.send(job).is_err() && osr_logging() {
                    eprintln!("[osr] late entry worker is gone; findex={findex} pc={header_pc}");
                }
                return;
            }
            match ash_core::cranelift::codegen::compile_osr_entry(
                &tier.backend,
                &tier.ctx,
                bound.bead(),
                findex,
                &opt,
                header_pc,
            ) {
                Ok((a, positions)) => {
                    ash_core::profile::register_jit_code(
                        findex as u32,
                        ash_core::profile::Tier::Cranelift,
                        a,
                    );
                    ash_core::jit_map::set_positions(a, positions);
                    a as u64
                }
                Err(e) => {
                    if osr_logging() {
                        eprintln!(
                            "[osr] late cranelift entry declined findex={findex} pc={header_pc}: {e:#}"
                        );
                    }
                    return;
                }
            }
        } else if !late_llvm_osr_enabled() {
            // The LLVM entry for a late header is an UPGRADE, not a rescue:
            // the Cranelift door above already took the frame out of the
            // interpreter, and entries for headers probed before the promote
            // are built ahead of it now. Paying a promote-sized compile on the
            // mutator to upgrade a frame that is already in compiled code cost
            // bench_binary_trees 42ms of a 442ms run -- and buying it back is
            // worth 10.3% there, with every other benchmark inside 0.7%.
            // `ASH_LATE_LLVM_OSR=1` restores it for a program that turns a
            // header hot long after its promote and runs there for a while.
            return;
        } else {
            #[cfg(not(feature = "llvm"))]
            {
                return;
            }
            #[cfg(feature = "llvm")]
            {
                let Ok(mut guard) = ctx.llvm.try_lock() else {
                    // A broker is compiling; blocking the interpreter behind it
                    // was 11.5% of nbody's execute. The header stays in
                    // `hot_loops`... which would stop this from retrying, so put
                    // it back on the retry path by forgetting it was seen.
                    self.hot_loops.remove(&(findex, header_pc));
                    return;
                };
                crate::tiering::take_reloaded_module(&ctx, &mut guard);
                let LlvmState::Ready(module) = &mut *guard else {
                    return;
                };
                match module.0.compile_osr_entry(findex, header_pc, &opt) {
                    Ok(a) if a != 0 => a,
                    Ok(_) => return,
                    Err(e) => {
                        if osr_logging() {
                            eprintln!(
                                "[osr] late entry compile failed findex={findex} pc={header_pc}: {e:#}"
                            );
                        }
                        return;
                    }
                }
            }
        };

        let regs = opt.ser.reg_types.len();
        self.attach_late_entry(findex, header_pc, entry_addr as usize, cfg, regs);
    }

    /// Attach an entry the worker finished, if the bead still runs the
    /// Cranelift body it was built for. Called at every hot-loop probe, so
    /// the transfer that follows the probe can take it.
    fn attach_late_entries(&mut self) {
        loop {
            let done = match self
                .tiered_runtime
                .as_ref()
                .and_then(|t| t.late_entries.as_ref())
                .map(|w| w.done.try_recv())
            {
                Some(Ok(done)) => done,
                _ => return,
            };
            let llvm_installed = self.tiered_runtime.as_ref().is_some_and(|t| {
                t.shared_ctx
                    .llvm_done
                    .lock()
                    .expect("llvm_done mutex poisoned")
                    .contains(&done.findex)
            });
            if llvm_installed {
                // The function moved to LLVM while the entry was being built;
                // a door into the Cranelift body would take the frame backwards.
                if osr_logging() {
                    eprintln!(
                        "[osr] late entry dropped, LLVM installed meanwhile findex={} pc={}",
                        done.findex, done.header_pc
                    );
                }
                continue;
            }
            self.attach_late_entry(done.findex, done.header_pc, done.addr, done.cfg, done.regs);
        }
    }

    /// Put `entry_addr` on the bead as the door for `header_pc`. The swap
    /// replaces the whole table, so what is already installed is resent
    /// with the new entry.
    fn attach_late_entry(
        &mut self,
        findex: usize,
        header_pc: usize,
        entry_addr: usize,
        cfg: ash_core::air_pipeline::AirConfigKey,
        regs: usize,
    ) {
        let Some(addr) = self
            .tiered_runtime
            .as_ref()
            .and_then(|t| t.entries.get(findex))
            .and_then(|e| e.as_ref())
            .map(|e| e.fn_addr)
        else {
            return;
        };
        let mut entries = self.osr_attached.get(&findex).cloned().unwrap_or_default();
        let entry = OsrEntry {
            site: header_pc as u64,
            code: entry_addr as *mut (),
        };
        entries.push(entry);
        let Some(bound) = self
            .tiered_runtime
            .as_ref()
            .and_then(|t| t.beads.get(findex))
            .and_then(|b| b.as_ref())
        else {
            return;
        };
        if bound
            .bead()
            .swap_compiled_with_osr(addr as *mut (), entries.clone())
            .is_some()
        {
            if let Some(t) = self.tiered_runtime.as_ref() {
                crate::tiering::record_osr_images(&t.shared_ctx, findex, &[entry], cfg, regs);
            }
            self.osr_attached.insert(findex, entries);
            if osr_logging() {
                eprintln!("[osr] late-attached entry findex={findex} pc={header_pc}");
            }
        }
    }

    /// The once-per-header eligibility log, split out of the probe path.
    fn report_hot_loop(
        &self,
        bytecode: &DecodedBytecode,
        func_idx: usize,
        findex: usize,
        header_pc: usize,
    ) {
        // `osr::analyze` answers from the IR whether a transfer may enter at
        // all: a live trap region or a register whose address escaped means no.
        // Asked of the body the OSR producers build, not of a fixed level.
        if osr_logging() {
            let raw = &bytecode.functions[func_idx];
            let cfg = ash_core::air_pipeline::interpreter_config_for(raw);
            let m = ash_core::air_pipeline::AshModule::new(bytecode).with_callees(cfg.callees);
            let opt = ash_core::air_pipeline::optimized_with_config(&m, raw, cfg).ok();
            match opt.as_ref().map(|o| (o, ash_core::osr::analyze(&o.ir))) {
                Some((o, p))
                    if p.entry_headers
                        .iter()
                        .any(|&h| o.ser.block_pcs.get(h as usize) == Some(&header_pc)) =>
                {
                    eprintln!("[osr] hot loop findex={findex} pc={header_pc} ELIGIBLE")
                }
                Some((_, p)) => eprintln!(
                    "[osr] hot loop findex={findex} pc={header_pc} refused: {:?}",
                    p.refusals
                ),
                None => eprintln!("[osr] hot loop findex={findex} pc={header_pc} refused: no IR"),
            }
        }
    }

    /// Take an OSR entry if the tiering has installed one for this header.
    ///
    /// The entry is looked up on the bead, not compiled here: `Bead::osr_entry`
    /// is a binary search over the table a tier-up installed alongside its
    /// code. beadie only lets entries be attached by `swap_compiled_with_osr`
    /// -- the tier-up path -- and not by the first install, which is the
    /// library saying that OSR belongs between tiers rather than in front of
    /// them.
    ///
    /// Returns the function's result, because the compiled code runs the loop
    /// and everything after it; control does not come back for this
    /// invocation. `None` means no entry is installed yet and the interpreter
    /// should carry on.
    /// Hand a running frame over to an OSR entry, if one is installed here.
    ///
    /// Hand a running frame to an OSR entry, if one is installed for `header_pc`.
    ///
    /// `ssa` is `Some((prepared, header_block))` when the caller is the AIR
    /// walker. Its frame is indexed by SSA value where the entry's buffer is
    /// indexed by register, and the two are only relatable at a program point:
    /// values share registers over a function's life, so the value holding a
    /// register at the header is the one live there. Passing `None` uses the
    /// serialized body, where the indices coincide.
    fn try_osr_transfer(
        &mut self,
        bytecode: &DecodedBytecode,
        func_idx: usize,
        header_pc: usize,
        ssa: Option<(&crate::ssa::Prepared, usize, Option<u32>)>,
    ) -> Result<Option<NanBoxedValue>> {
        if !osr_transfer_enabled() {
            return Ok(None);
        }
        let findex = self.bytecode_findex_of(bytecode, func_idx);

        // Both sides have to have lowered this function the same way, because
        // the entry addresses its slots `value_reg(v) * 8` and reads them with
        // no bounds check. The producer recorded the configuration it built
        // this site's entry under; compare it with the one this frame's body
        // was ACTUALLY prepared under -- recomputing it would re-derive the
        // very assumption under test. An entry nobody recorded is not taken.
        let site = header_pc as u64;
        let mine = match ssa {
            Some((prep, _, _)) => prep.cfg,
            None => ash_core::air_pipeline::interpreter_config_for(&bytecode.functions[func_idx]),
        };
        let built = {
            let records = self
                .tiered_runtime
                .as_ref()
                .and_then(|t| t.shared_ctx.osr_image_regs.lock().ok());
            let Some(records) = records else {
                return Ok(None);
            };
            // A configuration difference usually moves the pcs too, so this
            // site may have no row while its function has rows built under
            // another key. Name that instead of returning quietly.
            if osr_logging()
                && !records.contains_key(&(findex, site))
                && let Some((_, (other, _))) = records
                    .iter()
                    .find(|((f, _), (cfg, _))| *f == findex && *cfg != mine)
            {
                eprintln!(
                    "[osr] REFUSED findex={findex} pc={header_pc}: entries were built under \
                     {other:?}, this frame was prepared under {mine:?}"
                );
            }
            match records.get(&(findex, site)).copied() {
                Some(r) => r,
                None => return Ok(None),
            }
        };
        if built.0 != mine {
            if osr_logging() {
                eprintln!(
                    "[osr] REFUSED findex={findex} pc={header_pc}: entry built under {:?}, \
                     this frame was prepared under {mine:?}",
                    built.0
                );
            }
            return Ok(None);
        }

        let addr = {
            let tiered = self.tiered_runtime.as_ref();
            let Some(bound) = tiered
                .and_then(|t| t.beads.get(findex))
                .and_then(|b| b.as_ref())
            else {
                return Ok(None);
            };
            match bound.bead().osr_entry(site) {
                Some(p) if !p.is_null() => p as u64,
                _ => return Ok(None),
            }
        };

        let body = self.air.body(bytecode, func_idx);
        let Some(fun_ty) = bytecode.types[body.type_.0].fun.as_ref() else {
            return Ok(None);
        };
        let ret_kind = bytecode.types[fun_ty.ret.0].kind;

        let regs: &[ash_core::types::TypeRef] = match ssa {
            Some((prep, _, _)) => prep.osr_reg_types(),
            None => &body.regs,
        };
        // The register-image width is the second witness: a pipeline
        // difference can move a value to another register without changing
        // how many there are, but a differently sized image means the entry
        // would read past the buffer this frame is about to fill.
        let built_regs = built.1;
        if built_regs != regs.len() {
            if osr_logging() {
                eprintln!(
                    "[osr] REFUSED findex={findex} pc={header_pc}: entry was built over \
                         {built_regs} registers, this frame has {}",
                    regs.len()
                );
            }
            return Ok(None);
        }
        // Where each register's value sits in the walker's frame at THIS
        // header. A register no live value carries holds nothing the entry can
        // read before defining it.
        let slot_of_reg: Option<Vec<u32>> = ssa.map(|(prep, header_block, from)| {
            let mut slots = vec![u32::MAX; regs.len()];
            for v in prep
                .liveness()
                .live_in(air::v2::ir::BlockId(header_block as u32))
            {
                let r = prep.ir().value_reg(v) as usize;
                if r < slots.len() {
                    slots[r] = v.idx() as u32;
                }
            }
            // The header's phis are what a loop carries, and they are not
            // live-in -- they are defined at entry, by the edge. The walker
            // tests the back edge before resolving them, so this iteration's
            // incoming values are still in the phi sources for the edge we
            // arrived on, and it is those the entry must resume with.
            if let Some(from) = from {
                for phi in &prep.ir().blocks[header_block].phis {
                    let Some(&(_, src)) = phi
                        .incoming
                        .iter()
                        .find(|(pred, _)| pred.idx() as u32 == from)
                    else {
                        continue;
                    };
                    let r = prep.ir().value_reg(phi.dst) as usize;
                    if r < slots.len() {
                        slots[r] = src.idx() as u32;
                    }
                }
            }
            // Cells last: a pinned register is backed by its cell for the
            // whole function, so the cell owns the register wherever both
            // could claim it.
            for (i, c) in prep.ir().cells.iter().enumerate() {
                let r = c.reg as usize;
                if r < slots.len() {
                    slots[r] = prep.cell_base + i as u32;
                }
            }
            slots
        });
        let mut buf: Vec<u64> = Vec::with_capacity(regs.len());
        {
            let frame = self.stack.last().expect("frame for the running function");
            for (i, reg) in regs.iter().enumerate() {
                let kind = bytecode.types[reg.0].kind;
                let v = match &slot_of_reg {
                    Some(slots) => match slots[i] {
                        u32::MAX => NanBoxedValue::void(),
                        slot => frame.registers.get(slot),
                    },
                    None => frame.registers.get(i as u32),
                };
                buf.push(self.value_to_i64(v, kind) as u64);
            }
        }
        if osr_logging() {
            eprintln!(
                "[osr] entering findex={findex} pc={header_pc} regs={} at {addr:#x}",
                buf.len()
            );
        }

        // A frame stepping through the fast door is the loudest demand signal
        // the ladder gets, and the last one this thread will ever emit for
        // this findex: the transfer ends the interpreted ticks that counter-
        // based proposal runs on, so whether tier 1 was already proposed is a
        // race between the count reaching threshold and the cranelift install
        // -- won locally, lost on CI, which is the whole closure_call mode
        // split (llvm=2 at ~175ms against llvm=1 at ~317ms). Propose it here,
        // explicitly. `force_promote`'s queued CAS makes this a no-op when
        // the counter already got there, and `llvm_done` skips it once the
        // top tier is installed.
        self.force_llvm_for_live_frame(findex, "osr-transfer");

        // Armed exactly as the ordinary call boundary arms one: the compiled
        // code can call something that throws, and a throw crossing this frame
        // needs a live setjmp landing point here.
        let stack_depth = self.stack.len();
        let fn_setup_trap = self.fn_setup_trap_jit;
        let fn_remove_trap = self.fn_remove_trap_jit;
        let mut raw = None;
        let jumped = run_with_hl_trap(fn_setup_trap, fn_remove_trap, || {
            raw = Some(unsafe {
                if matches!(ret_kind, hl::hl_type_kind_HF32 | hl::hl_type_kind_HF64) {
                    type FnF64 = unsafe extern "C" fn(*mut u64) -> f64;
                    let f: FnF64 = std::mem::transmute(addr as usize);
                    f(buf.as_mut_ptr()).to_bits() as i64
                } else {
                    type FnI64 = unsafe extern "C" fn(*mut u64) -> i64;
                    let f: FnI64 = std::mem::transmute(addr as usize);
                    f(buf.as_mut_ptr())
                }
            });
        });
        if jumped != 0 {
            for f in self.stack.drain(stack_depth..) {
                if self.reg_pool.len() < POOL_CAP {
                    self.reg_pool.push(f.into_buffer());
                }
            }
            let fn_get_exc = self.fn_get_exc_value;
            let fn_clear_exc = self.fn_clear_exc_value;
            if !fn_get_exc.is_null() {
                type FnGetExc = unsafe extern "C" fn() -> *mut c_void;
                let exc_ptr =
                    unsafe { (std::mem::transmute::<*mut c_void, FnGetExc>(fn_get_exc))() };
                if !exc_ptr.is_null() {
                    // Preserve the runtime's pending-exception state while
                    // formatting. Clearing it first made the formatter's
                    // follow-up probe race the short-lived native exception
                    // on Darwin and hid the original SQLite error behind a
                    // misleading SIGSEGV.
                    let mut exception =
                        self.format_hl_exception(NanBoxedValue::from_ptr(exc_ptr as usize));
                    exception.stack = self.call_stack_frames.clone();
                    if !fn_clear_exc.is_null() {
                        type FnClearExc = unsafe extern "C" fn();
                        unsafe { (std::mem::transmute::<*mut c_void, FnClearExc>(fn_clear_exc))() };
                    }
                    return Err(anyhow::Error::new(exception));
                }
            }
            return Err(anyhow!(
                "osr transfer longjmp without exception: findex {findex}"
            ));
        }

        ash_core::profile::count("osr transfers", 1);
        self.settle_hand_off(bytecode, findex);
        let raw = raw.ok_or_else(|| anyhow!("osr trap boundary did not run findex {findex}"))?;
        Ok(Some(self.wrap_native_result(raw, ret_kind)))
    }

    /// The findex of a function by its index in `bytecode.functions`.
    ///
    /// `targets` is built as exactly this inversion, so scanning it to undo
    /// the inversion is work the bytecode already answers directly. It ran
    /// twice per 64 back-edges from note_hot_loop and try_osr_transfer — the
    /// interpreter's hottest loop path.
    fn bytecode_findex_of(&self, bytecode: &DecodedBytecode, func_idx: usize) -> usize {
        bytecode
            .functions
            .get(func_idx)
            .map(|f| f.findex as usize)
            .unwrap_or(func_idx)
    }

    /// `ASH_TIERED_SHADOW` membership, parsed once.
    fn shadow_findex(findex: usize) -> bool {
        static V: std::sync::OnceLock<Vec<usize>> = std::sync::OnceLock::new();
        V.get_or_init(|| {
            std::env::var("ASH_TIERED_SHADOW")
                .map(|v| v.split(',').filter_map(|s| s.trim().parse().ok()).collect())
                .unwrap_or_default()
        })
        .contains(&findex)
    }

    pub fn call_function(
        &mut self,
        bytecode: &DecodedBytecode,
        native_resolver: &NativeFunctionResolver,
        findex: usize,
        args: &[NanBoxedValue],
    ) -> Result<NanBoxedValue> {
        self.ensure_gc_runtime_initialized();
        let bytecode = self.current(bytecode);

        // Check if it's a bytecode function or native
        if let Some(func_idx) = func_of(&self.targets, findex) {
            let compiled_only = self
                .tiered_runtime
                .as_ref()
                .is_some_and(|tiered| tiered.config.compiled_only);
            // A body with `$asm` machine code has no interpreter form, so it
            // is compiled before its first call, as in `--mode jit`.
            let needs_code = !compiled_only
                && self.tiered_runtime.is_some()
                && bytecode.functions[func_idx].shape(&bytecode.types).has_asm;
            if compiled_only || needs_code {
                let entry = self
                    .compiled_only_entry(bytecode, findex, func_idx)
                    .map_err(|e| {
                        if needs_code {
                            e.context(format!(
                                "{} uses $asm, which needs the LLVM tier on an x86-64 host",
                                bytecode.functions[func_idx].name()
                            ))
                        } else {
                            e
                        }
                    })?;
                let result = self.call_compiled_function(bytecode, func_idx, findex, &entry, args);
                if result.is_ok()
                    && let Some(tiered) = self.tiered_runtime.as_mut()
                {
                    tiered.stats.compiled_calls += 1;
                }
                // There is deliberately no execute_hl_function fallback in
                // this mode. A lowering or invocation failure is a JIT error
                // (or a propagated Haxe exception), not permission to execute
                // a different engine.
                return result;
            }
            // Hybrid tiered call path: tick the bead and dispatch to compiled
            // code once beadie's broker has installed it.
            if self.tiered_runtime.is_some() {
                // Demand, read off the frame we are about to return into.
                // Both shapes ask the same question -- does that frame still
                // have work left? -- and both are O(1) reads of the caller,
                // taking a lock only on the first sighting of a findex.
                let caller = self.stack.last();
                let live_frame = caller.map(|fr| fr.function_index) == Some(func_idx);
                // A caller past its first HOT_LOOP_BACKEDGES iterations is one
                // the back-edge probe has already called hot; this callee is
                // part of that loop's body.
                let under_loop = caller.is_some_and(|fr| fr.backedges >= HOT_LOOP_BACKEDGES);
                if live_frame && !self.demand_seen(findex, DEMAND_LIVE_FRAME) {
                    self.note_demand(findex, DEMAND_LIVE_FRAME);
                }
                if under_loop && !self.demand_seen(findex, DEMAND_UNDER_LOOP) {
                    self.note_demand(findex, DEMAND_UNDER_LOOP);
                }
                if let Some(entry) = self.tiered_on_invoke(bytecode, findex, func_idx, true) {
                    if live_frame {
                        // This interpreted recursive frame is about to call
                        // compiled code. Its later recursive calls no longer
                        // tick the LLVM threshold, so request tier 1 now.
                        self.force_llvm_for_live_frame(findex, "recursive-entry");
                    }
                    // ASH_TIERED_SHADOW=1,2,3: run the listed findexes through
                    // BOTH the compiled entry and the interpreter, compare the
                    // NaN-boxed results bit for bit, and log any divergence
                    // with the argument bits. Returns the interpreter's answer
                    // so the program's continued behaviour says whether the
                    // divergence is the whole story. Only sound for functions
                    // free of side effects — it executes them twice.
                    if Self::shadow_findex(findex) {
                        let compiled =
                            self.call_compiled_function(bytecode, func_idx, findex, &entry, args);
                        let interp =
                            self.execute_hl_function(bytecode, native_resolver, func_idx, args);
                        match (&compiled, &interp) {
                            (Ok(c), Ok(i)) => {
                                if c.raw_bits() != i.raw_bits() {
                                    eprintln!(
                                        "[shadow] findex={} DIVERGE compiled={:#018x} interp={:#018x} args={:?}",
                                        findex,
                                        c.raw_bits(),
                                        i.raw_bits(),
                                        args.iter().map(|a| a.raw_bits()).collect::<Vec<u64>>()
                                    );
                                }
                            }
                            _ => eprintln!(
                                "[shadow] findex={} compiled_ok={} interp_ok={}",
                                findex,
                                compiled.is_ok(),
                                interp.is_ok()
                            ),
                        }
                        return interp;
                    }
                    match self.call_compiled_function(bytecode, func_idx, findex, &entry, args) {
                        Ok(v) => {
                            if let Some(tiered) = self.tiered_runtime.as_mut() {
                                tiered.stats.compiled_calls += 1;
                            }
                            return Ok(v);
                        }
                        Err(e) if e.is::<CompiledEntryRefused>() => {
                            // Never entered, so nothing has happened yet and
                            // the interpreter may run the body from its first
                            // opcode.
                            self.record_tiered_fallback(
                                findex,
                                format!("compiled entry refused: {}", e),
                            );
                        }
                        Err(e) => {
                            // Entered, so the body may already have allocated,
                            // mutated a field or written output. Running it
                            // again would repeat that, and a Haxe `throw`
                            // crossing a compiled frame arrives here too --
                            // that is the program behaving, not the compiler
                            // failing.
                            return Err(e);
                        }
                    }
                }
            }
            self.execute_hl_function(bytecode, native_resolver, func_idx, args)
        } else if let Some(native_idx) = native_of(&self.targets, findex) {
            self.call_native(bytecode, native_resolver, native_idx, args)
        } else {
            Err(anyhow!("Function findex {} not found", findex))
        }
    }

    /// Whether the given demand bit is already published for this findex.
    fn demand_seen(&self, findex: usize, bit: u8) -> bool {
        self.demand_local.get(findex).is_some_and(|f| f & bit != 0)
    }

    /// A live interpreted frame is about to continue in Cranelift. Once it
    /// does, interpreter-side invocation counts may stop entirely; request
    /// LLVM while the demand signal is still visible. Beadie's queued CAS
    /// coalesces this with a request already made by the call threshold.
    fn force_llvm_for_live_frame(&mut self, findex: usize, reason: &str) {
        let Some(t) = self.tiered_runtime.as_ref() else {
            return;
        };
        if t.config.tier_mode != TierMode::Auto || t.config.compiled_only {
            return;
        }
        if t.shared_ctx
            .llvm_done
            .lock()
            .expect("llvm_done mutex poisoned")
            .contains(&findex)
            || !self.llvm_forced.insert(findex)
        {
            return;
        }
        let Some(bound) = t.beads.get(findex).and_then(|b| b.as_ref()) else {
            return;
        };
        let calls = t.calls.get(findex).copied().unwrap_or(0);
        crate::tiering::submit_promotion(&t.shared_ctx, bound.clone(), findex, calls, true, None);
        if t.shared_ctx.tier_log {
            eprintln!("[tier] {reason} proposes findex={findex} tier=llvm");
        }
    }

    /// Publish demand bits, locally and for the broker.
    ///
    /// Each bit names its own set, so passing more than one publishes to all
    /// of them rather than silently picking a branch.
    fn note_demand(&mut self, findex: usize, bits: u8) {
        if findex >= self.demand_local.len() {
            self.demand_local.resize(findex + 1, 0);
        }
        self.demand_local[findex] |= bits;
        let Some(t) = self.tiered_runtime.as_ref() else {
            return;
        };
        for (bit, shape, set) in [
            (DEMAND_LIVE_FRAME, "live-frame", &t.shared_ctx.live_frame),
            (
                DEMAND_UNDER_LOOP,
                "caller-loop",
                &t.shared_ctx.called_from_loop,
            ),
        ] {
            if bits & bit == 0 {
                continue;
            }
            if t.shared_ctx.tier_log {
                eprintln!("[tier] demand findex={findex} shape={shape}");
            }
            set.lock().expect("demand mutex poisoned").insert(findex);
        }
    }

    /// Give cooperative Haxe worker fibers bounded execution time even when
    /// the main Haxe thread is a non-returning event loop.
    #[inline(always)]
    fn fiber_safe_point(&mut self, work: u32) {
        if self.fiber_poll_budget > work {
            self.fiber_poll_budget -= work;
            return;
        }
        self.fiber_poll_budget = FIBER_POLL_WORK;
        if self.fn_fiber_poll.is_null() {
            return;
        }
        type FnPoll = unsafe extern "C" fn();
        unsafe {
            (std::mem::transmute::<*mut c_void, FnPoll>(self.fn_fiber_poll))();
        }
    }

    /// beadie `TieredAdapter::on_invoke` semantics for one bytecode-function
    /// call: tick the bead, let the adapter submit tier-0 and tier-1 compile
    /// jobs when their policies fire, and return the currently installed code.
    ///
    /// The marshaling entry is rebuilt whenever the installed pointer changes,
    /// which is exactly how a tier-1 upgrade (`swap_compiled`) is observed —
    /// the signature itself comes from the bytecode and is tier-independent.
    /// Returns `Some(entry)` when compiled code should be dispatched, `None`
    /// to keep interpreting.
    fn tiered_on_invoke(
        &mut self,
        bytecode: &DecodedBytecode,
        findex: usize,
        func_idx: usize,
        is_call: bool,
    ) -> Option<CompiledFunctionEntry> {
        // One-time registration gate: untierable findexes get no bead.
        {
            let tiered = self.tiered_runtime.as_mut()?;
            if !tiered.config.enabled {
                return None;
            }
            if findex >= tiered.beads.len() {
                tiered.beads.resize_with(findex + 1, || None);
                tiered.gate_checked.resize(findex + 1, false);
                tiered.entries.resize_with(findex + 1, || None);
                tiered.sigs.resize_with(findex + 1, || None);
                tiered.calls.resize(findex + 1, 0);
            }
            // An entry, as opposed to a back-edge tick.
            if is_call {
                tiered.calls[findex] = tiered.calls[findex].saturating_add(1);
            }
            if !tiered.gate_checked[findex] {
                tiered.gate_checked[findex] = true;
                // The bytecode is published once, by enable_tiered, from an
                // Arc the context owns — not lazily from a borrow here.
                match Self::tierable_reason(bytecode, func_idx, &tiered.config) {
                    Ok(()) => {
                        let bound = tiered.adapter.register(findex as beadie::CoreHandle, None);
                        tiered
                            .shared_ctx
                            .hot_bounds
                            .lock()
                            .expect("hot_bounds mutex poisoned")
                            .insert(findex, bound.clone());
                        tiered.beads[findex] = Some(bound);
                        let f = &bytecode.functions[func_idx];
                        if let Some(tf) = bytecode.types[f.type_.0].fun.as_ref() {
                            let mut arg_kinds = [hl::hl_type_kind_HVOID; 8];
                            for (i, a) in tf.args.iter().take(8).enumerate() {
                                arg_kinds[i] = bytecode.types[a.0].kind;
                            }
                            // Wider than the inline array: keep the whole list,
                            // leaked once, so the entry stays `Copy`.
                            let wide_kinds = (tf.args.len() > 8).then(|| {
                                let all: Vec<hl::hl_type_kind> =
                                    tf.args.iter().map(|a| bytecode.types[a.0].kind).collect();
                                &*Box::leak(all.into_boxed_slice())
                            });
                            tiered.sigs[findex] = Some(CallSignature {
                                arg_kinds,
                                nargs: tf.args.len().min(u8::MAX as usize) as u8,
                                ret_kind: bytecode.types[tf.ret.0].kind,
                                wide_kinds,
                            });
                        }
                    }
                    Err(reason) => {
                        if tiered.config.log_promotions {
                            eprintln!("[tiered] skip findex={} reason={}", findex, reason);
                        } else if reason.starts_with("arg_count_over_limit")
                            && !ash_core::native_lib::quiet()
                        {
                            // Said once: such a function stays on the
                            // interpreter for the whole run, and nothing else
                            // would tell anyone why it is slow.
                            static SAID: std::sync::Once = std::sync::Once::new();
                            SAID.call_once(|| {
                                // `$` marks HashLink's class of statics.
                                let name = ash_core::types::function_names(&bytecode.types)
                                    .remove(&(findex as u32))
                                    .map(|n| n.trim_start_matches('$').to_string())
                                    .unwrap_or_else(|| bytecode.functions[func_idx].name());
                                eprintln!(
                                    "[ash] {name} takes more than {} arguments and stays \
                                     interpreted; raise --jit-max-args to compile it",
                                    tiered.config.max_jit_args
                                );
                            });
                        }
                        return None;
                    }
                }
            }
        }

        // Immutable phase: tick + (possibly) submit compile jobs.
        let code = {
            let tiered = self.tiered_runtime.as_ref()?;
            let bound = tiered.beads[findex].as_ref()?;
            let ctx = Arc::clone(&tiered.shared_ctx);
            let calls = tiered.calls[findex];
            if is_call && calls == 2 {
                crate::tiering::pay_owed_promote(&ctx, &tiered.adapter, bound, findex, calls);
            }
            tiered.adapter.on_invoke(bound, move |tier, bead| {
                tiered_compile_tier(&ctx, tier, findex, bead, true, calls)
            })?
        };

        let addr = code as usize;
        let tiered = self.tiered_runtime.as_mut()?;
        // Steady state: the bead is already compiled and its entry is cached.
        // This is the path ~10M invocations take, so it must be a compare and a
        // copy — nothing refcounted, nothing rebuilt.
        if let Some(entry) = tiered.entries[findex].as_ref()
            && entry.fn_addr == addr
        {
            return Some(*entry);
        }
        // Under hot reload a tier publishes a body to `functions_ptrs`
        // before beadie installs it in the bead. A body the bead offers that
        // the table no longer holds was compiled from the program before a
        // reload, which has since taken the slot back: the bead is put back
        // on the interpreter and the ladder promotes it again from the new
        // program.
        if tiered.config.hot_reload && tiered.shared_ctx.arrays.functions_ptrs != 0 {
            let published =
                unsafe { *(tiered.shared_ctx.arrays.functions_ptrs as *const usize).add(findex) };
            if published != addr {
                if let Some(bound) = tiered.beads[findex].as_ref() {
                    bound.reset_to_interpreter();
                }
                return None;
            }
        }
        // Freshly installed (or newly swapped-in) code.
        let seen = tiered.calls[findex];
        tiered.ledger.note_code(findex, seen);
        // Attach any OSR entries the promote staged. The re-swap with the
        // SAME code pointer is beadie's install path for a table: it bumps
        // the generation, which is what activates the entries — a table
        // installed before the adapter's own install would be orphaned by
        // that install's bump. For a single-invocation hot loop this branch
        // is reached by the loop's own back-edge ticks, so the entries are
        // live within 64 iterations of the code landing.
        if let Some(entries) = tiered
            .shared_ctx
            .pending_osr
            .lock()
            .expect("pending_osr mutex poisoned")
            .remove(&findex)
            && let Some(bound) = tiered.beads[findex].as_ref()
        {
            let n = entries.len();
            if bound
                .bead()
                .swap_compiled_with_osr(addr as *mut (), entries.clone())
                .is_some()
            {
                self.osr_attached.insert(findex, entries);
                if osr_logging() {
                    eprintln!("[osr] attached {n} entries findex={findex}");
                }
            } else if osr_logging() {
                eprintln!("[osr] attach refused findex={findex} (bead not compiled)");
            }
        }
        let sig = tiered.sigs[findex]?;
        let uniform_addr = tiered
            .shared_ctx
            .uniform_entries
            .lock()
            .expect("uniform_entries mutex poisoned")
            .get(&findex)
            .copied()
            .unwrap_or(0);
        let entry = CompiledFunctionEntry {
            fn_addr: addr,
            arg_kinds: sig.arg_kinds,
            nargs: sig.nargs,
            ret_kind: sig.ret_kind,
            uniform_addr,
            wide_kinds: sig.wide_kinds,
        };
        tiered.stats.successful_promotions += 1;
        if tiered.config.log_promotions {
            eprintln!(
                "[tiered] promoted findex={} addr=0x{:x} gen={}",
                findex,
                addr,
                tiered.beads[findex]
                    .as_ref()
                    .map(|b| b.generation())
                    .unwrap_or(0)
            );
        }
        tiered.entries[findex] = Some(entry);
        // Once entry-only code is installed, the fallback body need not stay
        // pinned. Running SSA calls keep their own Rc; a future fallback
        // prepares again. Loop bodies keep their canonical OSR coordinates.
        let f = &bytecode.functions[func_idx];
        if !self.osr_attached.contains_key(&findex) && !f.shape(&bytecode.types).back_edge {
            self.ssa.forget(func_idx);
        }
        Some(entry)
    }

    /// Return native code for a reached Haxe function without ever executing
    /// its bytecode in the interpreter.
    ///
    /// Tier 0 is compiled synchronously so the caller has a body to enter.
    /// In auto mode, a baseline with a real re-tier site is then submitted to
    /// the existing LLVM promotion broker; Cranelift keeps running while LLVM
    /// compiles and its AIR V2 OSR entries are published into those slots.
    fn compiled_only_entry(
        &mut self,
        bytecode: &DecodedBytecode,
        findex: usize,
        func_idx: usize,
    ) -> Result<CompiledFunctionEntry> {
        let config = self
            .tiered_runtime
            .as_ref()
            .ok_or_else(|| anyhow!("compiled-only runtime is not enabled"))?
            .config
            .clone();
        Self::tierable_reason(bytecode, func_idx, &config).map_err(|reason| {
            anyhow!(
                "JIT cannot compile findex {} ({}): {}",
                findex,
                bytecode.functions[func_idx].name(),
                reason
            )
        })?;

        // `tiered_on_invoke` owns the one-time bead registration and cached
        // ABI metadata. Its primary threshold is unreachable in this mode,
        // so this first call can only register and tick.
        let _ = self.tiered_on_invoke(bytecode, findex, func_idx, true);

        let (ctx, bead) = {
            let tiered = self
                .tiered_runtime
                .as_ref()
                .ok_or_else(|| anyhow!("compiled-only runtime disappeared"))?;
            let bound = tiered
                .beads
                .get(findex)
                .and_then(|bound| bound.as_ref())
                .ok_or_else(|| anyhow!("JIT did not register findex {}", findex))?;
            (Arc::clone(&tiered.shared_ctx), Arc::clone(bound.bead()))
        };

        if bead.compiled().is_none() {
            let code = tiered_compile_tier(&ctx, 0, findex, &bead, true, u32::MAX);
            if code.is_null() {
                return Err(anyhow!(
                    "JIT tier 0 failed to compile findex {} ({})",
                    findex,
                    bytecode.functions[func_idx].name()
                ));
            }
            if !bead.eager_install(code) && bead.compiled().is_none() {
                return Err(anyhow!(
                    "JIT tier 0 could not install findex {} ({})",
                    findex,
                    bytecode.functions[func_idx].name()
                ));
            }
        }

        // Observe the eager install through the ordinary cache path. This
        // builds the typed call entry and keeps all pointer-change handling in
        // one place.
        let entry = self
            .tiered_on_invoke(bytecode, findex, func_idx, true)
            .ok_or_else(|| anyhow!("JIT installed no callable entry for findex {}", findex))?;

        // A direct or closure call made by compiled code can use the guarded
        // stub bridge and trigger compilation at the call boundary. A closure
        // handed to native code cannot: HashLink's native ABI calls
        // `vclosure.fun` directly, and an uncompiled findex sentinel (for
        // example 0x11b in Array.sort) is an instruction-address crash.
        //
        // Compile only closure bodies materialized by THIS optimized AIR V2
        // function. This preserves lazy per-function compilation while making
        // every closure that can escape from the body natively callable before
        // the body starts. Reading the IR directly is important: O3 may inline
        // the closure-producing callee, and serializing AIR back into HL
        // opcodes here would recreate the legacy architecture we removed.
        if self.compiled_only_deps_ready.insert(findex) {
            let closure_targets = {
                let tiered = self
                    .tiered_runtime
                    .as_ref()
                    .ok_or_else(|| anyhow!("compiled-only runtime disappeared"))?;
                // The Cranelift tier's module when the ladder has one; with
                // `--jit-tier llvm` there is no tier 0 and the interpreter's
                // own cached module serves. Both are the callees-visible
                // view, so the optimized cache answers for either.
                let tier = tiered
                    .shared_ctx
                    .cranelift
                    .lock()
                    .expect("cranelift mutex poisoned")
                    .as_ref()
                    .and_then(|tier| tier.as_ref())
                    .cloned();
                let module: &ash_core::air_pipeline::AshModule<'static> = match &tier {
                    Some(tier) => tier.ctx.air_module(),
                    None => self.air.shared_module(bytecode),
                };
                let raw = &bytecode.functions[func_idx];
                let optimized = ash_core::air_pipeline::optimized(module, raw)
                    .map_err(|e| anyhow!("AIR V2 closure scan failed: {}", e.brief()))?;
                let mut targets = Vec::new();
                for block in &optimized.ir.blocks {
                    for instr in &block.instrs {
                        let target = match instr {
                            air::v2::Instr::StaticClosure { fun, .. }
                            | air::v2::Instr::InstanceClosure { fun, .. } => Some(*fun),
                            _ => None,
                        };
                        if let Some(target) = target
                            && !targets.contains(&target)
                        {
                            targets.push(target);
                        }
                    }
                }
                targets
            };
            for target in closure_targets {
                let Some(target_idx) = func_of(&self.targets, target) else {
                    continue; // native closures already carry native pointers
                };
                self.compiled_only_entry(bytecode, target, target_idx)
                    .with_context(|| {
                        format!("JIT closure dependency {target} reached from findex {findex}")
                    })?;
            }
        }

        let queued = {
            let tiered = self
                .tiered_runtime
                .as_ref()
                .ok_or_else(|| anyhow!("compiled-only runtime disappeared"))?;
            let bound = tiered.beads[findex]
                .as_ref()
                .ok_or_else(|| anyhow!("JIT lost bead for findex {}", findex))?;
            queue_llvm_promotion(&ctx, &tiered.adapter, bound, findex)
        };
        if queued == Some(false) && config.log_promotions {
            eprintln!("[tiered] LLVM queue busy for findex={findex}; keeping Cranelift");
        }

        Ok(entry)
    }

    /// One-time tierability gate, run at bead registration (not per call).
    fn tierable_reason(
        bytecode: &DecodedBytecode,
        func_idx: usize,
        config: &TieredConfig,
    ) -> std::result::Result<(), String> {
        if !config.strict_mode {
            return Err("non_strict_mode".to_string());
        }
        let func = &bytecode.functions[func_idx];
        // Debug escape hatch: ASH_TIERED_SKIP_FINDEXES=1,2,3 excludes specific
        // findexes from promotion (for bisecting a miscompiled hot function).
        {
            static SKIP: std::sync::OnceLock<Vec<usize>> = std::sync::OnceLock::new();
            let skip = SKIP.get_or_init(|| {
                std::env::var("ASH_TIERED_SKIP_FINDEXES")
                    .map(|v| v.split(',').filter_map(|s| s.trim().parse().ok()).collect())
                    .unwrap_or_default()
            });
            if skip.contains(&(func.findex as usize)) {
                return Err("skipped_by_env".to_string());
            }
        }
        // The inverse gate: ASH_TIERED_ONLY_FINDEXES=1,2,3 promotes ONLY the
        // listed findexes. Skip-lists cannot bisect promotion defects — every
        // exclusion lets the next-hottest function promote instead, so the
        // tested set never converges. This pins it exactly.
        {
            static ONLY: std::sync::OnceLock<Vec<usize>> = std::sync::OnceLock::new();
            let only = ONLY.get_or_init(|| {
                std::env::var("ASH_TIERED_ONLY_FINDEXES")
                    .map(|v| v.split(',').filter_map(|s| s.trim().parse().ok()).collect())
                    .unwrap_or_default()
            });
            if !only.is_empty() && !only.contains(&(func.findex as usize)) {
                return Err("not_in_only_set".to_string());
            }
        }
        // Static signature arg count. `call_compiled_function` marshals eight
        // inline and reaches anything wider through the backend's uniform
        // entry, so only an explicit --jit-max-args caps this now.
        let nargs = bytecode.types[func.type_.0]
            .fun
            .as_ref()
            .map(|f| f.args.len())
            .unwrap_or(0);
        if nargs > config.max_jit_args {
            let kinds: Vec<String> = bytecode.types[func.type_.0]
                .fun
                .as_ref()
                .map(|f| {
                    f.args
                        .iter()
                        .map(|a| format!("{:?}", bytecode.types[a.0].kind))
                        .collect()
                })
                .unwrap_or_default();
            return Err(format!(
                "arg_count_over_limit nargs={nargs} max={} kinds=[{}]",
                config.max_jit_args,
                kinds.join(",")
            ));
        }
        let func_name = func.name();
        if !config.compiled_only
            && (func_name == "init"
                || func_name == "main"
                || func_name == "__constructor__"
                || func_name.starts_with("__"))
        {
            return Err("name_blacklisted".to_string());
        }
        if config.min_ops_for_promotion > 0 && func.op_count() < config.min_ops_for_promotion {
            return Err("op_count_below_min".to_string());
        }
        // The shape decides without decoding the body; the ops are read only
        // to name the one refused.
        if !config.compiled_only
            && func.shape(&bytecode.types).jit_unsupported
            && let Some(bad) = func.ops().iter().find(|op| !Self::is_v1_tierable_opcode(op))
        {
            return Err(format!("unsupported_opcode op={:?}", bad));
        }
        // Do not run the classic opcode lowerer's gate here, even in
        // Cranelift-only mode. The mandatory AIR V2 path accepts operations
        // (Type and StaticClosure are common examples) that the legacy flat
        // opcode emitter rejects. `tiered_compile_tier` asks AIR V2 first and
        // reports a null result if both Cranelift lowering paths genuinely
        // decline; pre-screening on HashLink opcodes would reject valid AIR
        // before the compiler sees it.
        Ok(())
    }

    fn is_v1_tierable_opcode(op: &Opcode) -> bool {
        // Allow all opcodes the full JIT supports. The v1 whitelist was too
        // conservative — it blocked GetThis/GetGlobal/Call/Field etc., preventing
        // any real Heaps functions from being promoted.
        !matches!(op, Opcode::Prefetch { .. })
    }

    /// Deopt after a compiled invoke failed: invalidate the bead (permanent
    /// Deopt via beadie) and drop the cached marshaling entry so the function
    /// falls back to the interpreter.
    fn record_tiered_fallback(&mut self, findex: usize, reason: String) {
        if let Some(tiered) = self.tiered_runtime.as_mut() {
            tiered.stats.fallback_calls += 1;
            tiered.stats.failed_promotions += 1;
            if let Some(slot) = tiered.entries.get_mut(findex) {
                *slot = None;
            }
            if let Some(bound) = tiered.beads.get(findex).and_then(|b| b.as_ref()) {
                bound.bead().invalidate();
            }
            if tiered.config.log_promotions {
                eprintln!("[tiered] fallback findex={} reason={}", findex, reason);
            }
        }
    }

    /// Restore interpreter-owned state after an HL longjmp and turn the
    /// runtime's pending value into the Rust error used by the call paths.
    fn longjmp_error(
        &mut self,
        bytecode: Option<&DecodedBytecode>,
        stack_depth: usize,
        fallback: String,
    ) -> anyhow::Error {
        // BEFORE the drain below: a Haxe `throw` reaches hl_throw as a native
        // longjmp and lands here, and the frames it was thrown from are the
        // ones about to be discarded. Capturing after would leave the trace
        // holding only the entrypoint, which is what it used to report.
        let stack = bytecode
            .map(|bc| self.capture_call_stack(bc))
            .unwrap_or_default();
        for frame in self.stack.drain(stack_depth..) {
            if self.reg_pool.len() < POOL_CAP {
                self.reg_pool.push(frame.into_buffer());
            }
        }
        self.sync_gc_scan_roots();

        if !self.fn_get_exc_value.is_null() {
            type FnGetExc = unsafe extern "C" fn() -> *mut c_void;
            let exc_ptr =
                unsafe { (std::mem::transmute::<*mut c_void, FnGetExc>(self.fn_get_exc_value))() };
            if !exc_ptr.is_null() {
                // Formatting may allocate, so preserve the pending runtime
                // exception until its Rust representation is complete.
                let mut exception =
                    self.format_hl_exception(NanBoxedValue::from_ptr(exc_ptr as usize));
                exception.stack = stack;
                if !self.fn_clear_exc_value.is_null() {
                    type FnClearExc = unsafe extern "C" fn();
                    unsafe {
                        (std::mem::transmute::<*mut c_void, FnClearExc>(self.fn_clear_exc_value))()
                    };
                }
                return anyhow::Error::new(exception);
            }
        }

        anyhow!(fallback)
    }

    /// Call `findex`'s compiled entry from the interpreter.
    ///
    /// A `Ref` made by the interpreter points at a register slot, which holds
    /// a `NanBoxedValue` rather than HL's own layout for the pointee (an f32
    /// is boxed as f64 there). Compiled code dereferences a ref at the
    /// pointee's native width, so each such argument is staged in a word of
    /// that layout for the call and copied back into its slot afterwards.
    fn call_compiled_function(
        &mut self,
        bytecode: &DecodedBytecode,
        func_idx: usize,
        findex: usize,
        entry: &CompiledFunctionEntry,
        args: &[NanBoxedValue],
    ) -> Result<NanBoxedValue> {
        let arg_kinds = entry.args();
        if !arg_kinds.contains(&hl::hl_type_kind_HREF) {
            return self.call_compiled_entry(findex, entry, args);
        }
        let Some(tf) = bytecode
            .functions
            .get(func_idx)
            .and_then(|f| bytecode.types[f.type_.0].fun.as_ref())
        else {
            return self.call_compiled_entry(findex, entry, args);
        };

        const MAX_STAGED: usize = 8;
        // On the native stack, which the GC scans, like `marshaled_args`: a
        // pointer the callee stores through a ref stays reachable until it is
        // copied back into the register slot.
        let mut scratch = [0u64; MAX_STAGED];
        let mut staged: [(usize, hl::hl_type_kind); MAX_STAGED] =
            [(0, hl::hl_type_kind_HVOID); MAX_STAGED];
        let mut nstaged = 0;
        let mut inline_args = [NanBoxedValue::null(); 8];
        let mut wide_args = Vec::new();
        let rewritten: &mut [NanBoxedValue] = if args.len() <= inline_args.len() {
            inline_args[..args.len()].copy_from_slice(args);
            &mut inline_args[..args.len()]
        } else {
            wide_args.extend_from_slice(args);
            &mut wide_args[..]
        };

        for (i, &kind) in arg_kinds.iter().enumerate().take(args.len()) {
            if kind != hl::hl_type_kind_HREF {
                continue;
            }
            let slot = args[i].as_ptr();
            if slot == 0 || !self.ref_targets_register(slot) {
                continue;
            }
            if nstaged == MAX_STAGED {
                return Err(anyhow::Error::new(CompiledEntryRefused(format!(
                    "Compiled call {findex} passes more than {MAX_STAGED} register refs"
                ))));
            }
            let pointee = tf
                .args
                .get(i)
                .map(|t| ref_target_kind(bytecode, &bytecode.types[t.0]))
                .unwrap_or(hl::hl_type_kind_HVOID);
            let mut value = unsafe { *(slot as *const NanBoxedValue) };
            if matches!(
                pointee,
                hl::hl_type_kind_HDYN | hl::hl_type_kind_HNULL | hl::hl_type_kind_HDYNOBJ
            ) {
                value = self.box_for_compiled_dynamic_value(value);
            }
            let word = &mut scratch[nstaged] as *mut u64 as *mut u8;
            unsafe { write_raw_kind(word, pointee, value) };
            rewritten[i] = NanBoxedValue::from_ptr(word as usize);
            staged[nstaged] = (slot, pointee);
            nstaged += 1;
        }

        if nstaged == 0 {
            return self.call_compiled_entry(findex, entry, args);
        }

        let result = self.call_compiled_entry(findex, entry, rewritten);

        // Also after a throw: the callee may have written through the ref first.
        for (n, &(slot, pointee)) in staged[..nstaged].iter().enumerate() {
            let word = &scratch[n] as *const u64 as *const u8;
            let value = unsafe { read_raw_kind(word, pointee) };
            unsafe { *(slot as *mut NanBoxedValue) = value };
        }
        result
    }

    fn call_compiled_entry(
        &mut self,
        findex: usize,
        entry: &CompiledFunctionEntry,
        args: &[NanBoxedValue],
    ) -> Result<NanBoxedValue> {
        // A call may leave out the trailing parameters that accept null. The
        // compiled body reads a register for each, so each is passed as null.
        let padded: Vec<NanBoxedValue>;
        let args: &[NanBoxedValue] = {
            let kinds = entry.args();
            if args.len() < kinds.len()
                && kinds[args.len()..]
                    .iter()
                    .all(|kind| *kind >= hl::hl_type_kind_HBYTES)
            {
                padded = args
                    .iter()
                    .copied()
                    .chain(std::iter::repeat_n(
                        NanBoxedValue::null(),
                        kinds.len() - args.len(),
                    ))
                    .collect();
                &padded
            } else {
                args
            }
        };

        // A signature the fixed-arity ladder below cannot express is called
        // through the uniform entry the backend emitted for it: one word per
        // argument, unpacked and re-applied with the real ABI by code that
        // knew the exact arity at compile time.
        let uniform_addr = entry.uniform_addr;
        if uniform_addr == 0 && args.len() > 8 {
            return Err(anyhow::Error::new(CompiledEntryRefused(format!(
                "Compiled call {} has {} args (max 8, no uniform entry)",
                findex,
                args.len()
            ))));
        }

        self.ensure_scan_roots_published();

        let func_ptr = entry.fn_addr as *mut c_void;
        // `args()`, not the raw array: the array is fixed at eight slots and
        // only the first `nargs` are real. Iterating the whole thing would put
        // trailing zero kinds into the float mask and misroute the call.
        let arg_kinds = entry.args();
        let ret_kind = entry.ret_kind;

        // Compiled AIR V2 uses the native HashLink ABI: Dynamic parameters
        // are vdynamic pointers. Interpreter registers may carry their
        // primitive payload inline, so materialize those boxes before the
        // typed call instead of forwarding (for example) integer 5 as 0x5.
        let mut marshaled_args = [NanBoxedValue::null(); 8];
        let nargs = args.len();
        let is_wide = nargs > marshaled_args.len();
        if is_wide {
            // Size and publish before writing: from here on every slot the
            // boxing loop fills is already inside a registered scan range.
            self.wide_call_args.clear();
            self.wide_call_args.resize(nargs, NanBoxedValue::null());
            self.ensure_scan_roots_published();
        }
        for index in 0..nargs {
            let arg = args[index];
            let kind = arg_kinds
                .get(index)
                .copied()
                .unwrap_or(hl::hl_type_kind_HVOID);
            let marshaled = if matches!(
                kind,
                hl::hl_type_kind_HDYN | hl::hl_type_kind_HNULL | hl::hl_type_kind_HDYNOBJ
            ) {
                self.box_for_compiled_dynamic_value(arg)
            } else if (arg.is_ptr() || arg.is_null()) && Self::is_unboxable_primitive_kind(kind) {
                // A dynamic call site (an interface slot typed by an erased
                // `T`) can pass a boxed primitive to a parameter the callee
                // declares as Int/Float/Bool. Unbox it, as an interpreted
                // body's entry does; the compiled body would read the box's
                // address instead.
                Self::coerce_value_for_static_kind(arg, kind)
            } else {
                arg
            };
            if is_wide {
                self.wide_call_args[index] = marshaled;
            } else {
                marshaled_args[index] = marshaled;
            }
        }
        // SAFETY: a view of the buffer rather than a move of it. Taking the
        // Vec would drop it out of the published scan ranges for the duration
        // of the call; nothing resizes it before the call returns.
        let args: &[NanBoxedValue] = if is_wide {
            unsafe { std::slice::from_raw_parts(self.wide_call_args.as_ptr(), nargs) }
        } else {
            &marshaled_args[..nargs]
        };
        // Boxing may allocate, and so may the callee: the interpreted root
        // set has to be live before either.
        self.ensure_scan_roots_published();

        // One 8-byte word per argument, in the encoding the emitted entry
        // decodes: `value_to_i64` already writes floats as their f64 bits.
        // Filled through a temporary because writing needs `&mut self` while
        // reading the kinds needs `&self`, then handed straight back so the
        // next wide call reuses the capacity and allocates nothing.
        let mut packed = std::mem::take(&mut self.wide_call_words);
        packed.clear();
        if uniform_addr != 0 {
            packed.extend(args.iter().enumerate().map(|(i, &a)| {
                self.value_to_i64(
                    a,
                    arg_kinds.get(i).copied().unwrap_or(hl::hl_type_kind_HVOID),
                )
            }));
        }
        self.wide_call_words = packed;
        let packed_ptr = self.wide_call_words.as_ptr();

        let is_float_kind =
            |k: hl::hl_type_kind| k == hl::hl_type_kind_HF32 || k == hl::hl_type_kind_HF64;
        let ret_is_float = is_float_kind(ret_kind);
        let float_mask: u32 = arg_kinds.iter().enumerate().fold(0u32, |acc, (i, &k)| {
            if is_float_kind(k) {
                acc | (1 << i)
            } else {
                acc
            }
        });

        let extract_arg = |idx: usize| -> i64 {
            let kind = if idx < arg_kinds.len() {
                arg_kinds[idx]
            } else {
                0
            };
            self.value_to_i64(args[idx], kind)
        };

        let fn_setup_trap = self.fn_setup_trap_jit;
        let fn_remove_trap = self.fn_remove_trap_jit;
        let fn_get_exc = self.fn_get_exc_value;
        let fn_clear_exc = self.fn_clear_exc_value;
        // Frame depth at the setjmp site. A throw from inside the compiled
        // callee — including one raised by the stub bridge re-entering the
        // interpreter — longjmps back here without unwinding, so the frames
        // those abandoned Rust activations pushed are still on `self.stack`
        // and have to be dropped explicitly.
        let stack_depth = self.stack.len();
        let mut dispatch_res = None;
        let jumped = run_with_hl_trap(fn_setup_trap, fn_remove_trap, || {
            dispatch_res = Some(if uniform_addr != 0 {
                Ok(unsafe {
                    let f: unsafe extern "C" fn(*const i64) -> i64 =
                        std::mem::transmute(uniform_addr as *mut c_void);
                    f(packed_ptr)
                })
            } else if ret_is_float || float_mask != 0 {
                // Compiled code, not a host native: no context word.
                self.dispatch_float_native(
                    func_ptr,
                    0,
                    args,
                    arg_kinds,
                    ret_is_float,
                    ret_kind == hl::hl_type_kind_HF32,
                )
            } else {
                Ok(unsafe {
                    match args.len() {
                        0 => {
                            let f: unsafe extern "C" fn() -> i64 = std::mem::transmute(func_ptr);
                            f()
                        }
                        1 => {
                            let f: unsafe extern "C" fn(i64) -> i64 = std::mem::transmute(func_ptr);
                            f(extract_arg(0))
                        }
                        2 => {
                            let f: unsafe extern "C" fn(i64, i64) -> i64 =
                                std::mem::transmute(func_ptr);
                            f(extract_arg(0), extract_arg(1))
                        }
                        3 => {
                            let f: unsafe extern "C" fn(i64, i64, i64) -> i64 =
                                std::mem::transmute(func_ptr);
                            f(extract_arg(0), extract_arg(1), extract_arg(2))
                        }
                        4 => {
                            let f: unsafe extern "C" fn(i64, i64, i64, i64) -> i64 =
                                std::mem::transmute(func_ptr);
                            f(
                                extract_arg(0),
                                extract_arg(1),
                                extract_arg(2),
                                extract_arg(3),
                            )
                        }
                        5 => {
                            let f: unsafe extern "C" fn(i64, i64, i64, i64, i64) -> i64 =
                                std::mem::transmute(func_ptr);
                            f(
                                extract_arg(0),
                                extract_arg(1),
                                extract_arg(2),
                                extract_arg(3),
                                extract_arg(4),
                            )
                        }
                        6 => {
                            let f: unsafe extern "C" fn(i64, i64, i64, i64, i64, i64) -> i64 =
                                std::mem::transmute(func_ptr);
                            f(
                                extract_arg(0),
                                extract_arg(1),
                                extract_arg(2),
                                extract_arg(3),
                                extract_arg(4),
                                extract_arg(5),
                            )
                        }
                        7 => {
                            let f: unsafe extern "C" fn(i64, i64, i64, i64, i64, i64, i64) -> i64 =
                                std::mem::transmute(func_ptr);
                            f(
                                extract_arg(0),
                                extract_arg(1),
                                extract_arg(2),
                                extract_arg(3),
                                extract_arg(4),
                                extract_arg(5),
                                extract_arg(6),
                            )
                        }
                        8 => {
                            let f: unsafe extern "C" fn(
                                i64,
                                i64,
                                i64,
                                i64,
                                i64,
                                i64,
                                i64,
                                i64,
                            ) -> i64 = std::mem::transmute(func_ptr);
                            f(
                                extract_arg(0),
                                extract_arg(1),
                                extract_arg(2),
                                extract_arg(3),
                                extract_arg(4),
                                extract_arg(5),
                                extract_arg(6),
                                extract_arg(7),
                            )
                        }
                        _ => 0i64,
                    }
                })
            });
        });

        if jumped != 0 {
            for f in self.stack.drain(stack_depth..) {
                if self.reg_pool.len() < POOL_CAP {
                    self.reg_pool.push(f.into_buffer());
                }
            }
            self.sync_gc_scan_roots();
            if !fn_get_exc.is_null() {
                type FnGetExc = unsafe extern "C" fn() -> *mut c_void;
                let exc_ptr =
                    unsafe { (std::mem::transmute::<*mut c_void, FnGetExc>(fn_get_exc))() };
                if !exc_ptr.is_null() {
                    // Preserve the pending exception until formatting has
                    // finished, matching the other native trap boundaries.
                    let mut exception =
                        self.format_hl_exception(NanBoxedValue::from_ptr(exc_ptr as usize));
                    // Walked where the throw happened, not here: the longjmp
                    // that reached this boundary already unwound the frames
                    // it came from.
                    exception.stack = self.call_stack_frames.clone();
                    if !fn_clear_exc.is_null() {
                        type FnClearExc = unsafe extern "C" fn();
                        unsafe { (std::mem::transmute::<*mut c_void, FnClearExc>(fn_clear_exc))() };
                    }
                    return Err(anyhow::Error::new(exception));
                }
            }
            return Err(anyhow!(
                "Compiled call longjmp without exception: findex {}",
                findex
            ));
        }

        let raw_result = dispatch_res
            .ok_or_else(|| anyhow!("Compiled call boundary did not run findex {findex}"))??;
        Ok(self.wrap_native_result(raw_result, ret_kind))
    }

    /// Execute a HashLink bytecode function.
    fn execute_hl_function(
        &mut self,
        bytecode: &DecodedBytecode,
        native_resolver: &NativeFunctionResolver,
        func_idx: usize,
        args: &[NanBoxedValue],
    ) -> Result<NanBoxedValue> {
        self.report_stall_if_asked(bytecode);
        // Use reloaded bytecode if available (hot-reload swapped function bodies)
        let using_reloaded = self.reloaded_bytecode.is_some();
        let bc: &DecodedBytecode = self.reloaded_bytecode.unwrap_or(bytecode);
        // Decide this function's body before the frame exists, so every site
        // that resolves it below — register count, argument binding, the
        // dispatch loop — sees the same opcode array and the same `pc` means
        // the same instruction throughout the call.
        //
        // The SSA form is tried first and is a different shape of body
        // entirely: a CFG over a value-indexed frame rather than an opcode
        // array over a register file, so it takes its own entry path. A
        // function it refuses falls through to the opcode dispatcher below,
        // which is the reference either way.
        // Coerce arguments to the callee's DECLARED parameter kinds before
        // either body shape binds them.
        //
        // A dynamic call site can pass a BOXED primitive to a parameter the
        // callee declares as Int/Float/Bool, and the callee would then operate
        // on the box. Unbox against the declared parameter kinds.
        //
        // `coerce_value_for_static_kind` unboxes only when a pointer really is
        // a boxed primitive (aligned, plausible, primitive type header). It
        // also normalizes unboxed Dynamic scalars to the declared destination
        // representation, returns unrelated values untouched, and maps null
        // to a typed zero.
        //
        // Placed here, ahead of the body-shape dispatch, so the serialize and
        // SSA paths cannot disagree. The scan precedes the Vec so the common
        // case — every argument already correctly shaped — allocates nothing.
        let coerced_args: Vec<NanBoxedValue>;
        let args: &[NanBoxedValue] = {
            let params = bc.types[bc.functions[func_idx].type_.0]
                .fun
                .as_ref()
                .map(|f| f.args.as_slice())
                .unwrap_or(&[]);
            let needs = args.iter().enumerate().any(|(i, a)| {
                i < params.len()
                    && (a.is_ptr() || a.is_null())
                    && Self::is_unboxable_primitive_kind(bc.types[params[i].0].kind)
            });
            if needs {
                coerced_args = args
                    .iter()
                    .enumerate()
                    .map(|(i, a)| {
                        if i < params.len() {
                            Self::coerce_value_for_static_kind(*a, bc.types[params[i].0].kind)
                        } else {
                            *a
                        }
                    })
                    .collect();
                &coerced_args
            } else {
                args
            }
        };

        // A call may leave out the trailing parameters that accept null, which
        // are Haxe's optional ones. Each reads as null; an omitted slot would
        // otherwise hold the void a missing argument leaves, which a nullable
        // Int unboxes to zero.
        let padded: Vec<NanBoxedValue>;
        let args: &[NanBoxedValue] = {
            let params = bc.types[bc.functions[func_idx].type_.0]
                .fun
                .as_ref()
                .map(|f| f.args.as_slice())
                .unwrap_or(&[]);
            if args.len() < params.len()
                && params[args.len()..]
                    .iter()
                    .all(|p| bc.types[p.0].kind >= hl::hl_type_kind_HBYTES)
            {
                padded = args
                    .iter()
                    .copied()
                    .chain(std::iter::repeat_n(
                        NanBoxedValue::null(),
                        params.len() - args.len(),
                    ))
                    .collect();
                &padded
            } else {
                args
            }
        };

        if self.ssa.needs_prepare(func_idx) {
            let _compiling = CompileBlocking::enter(self.fn_blocking);
            self.ssa.prepare(bc, func_idx);
        }
        if let Some(prep) = self.ssa.body(func_idx) {
            return self.execute_ssa_function(bc, native_resolver, func_idx, &prep, args);
        }
        if self.air.needs_prepare(func_idx) {
            let _compiling = CompileBlocking::enter(self.fn_blocking);
            self.air.prepare(bc, func_idx);
        }
        let func = self.air.body(bc, func_idx);
        if func.is_air_defined() {
            return Err(anyhow!(
                "function {func_idx} is AIR and has no opcodes to run: it needs the AIR walker, which is off"
            ));
        }
        if using_reloaded && env_flag!("ASH_DBG_RELOAD") {
            eprintln!(
                "[reload-exec] func_idx={} name={} nops={} using=reloaded",
                func_idx,
                func.name(),
                func.ops().len()
            );
        }

        if self.stack.len() >= self.max_stack_depth {
            return Err(anyhow!("Stack overflow (depth {})", self.stack.len()));
        }

        // Create frame with registers
        let reg_count = func.regs.len();
        let buf = self.reg_pool.pop().unwrap_or_default();
        let mut frame = InterpreterFrame::with_buffer(func_idx, reg_count, buf);
        // `owned_body` lives until the frame is popped below, after
        // `interpret_loop`; a box does not move its contents.
        let (ops, owned_body) = match func.decoded_ops() {
            Some(ops) => (ops as *const [Opcode], None),
            None => match self.call_body(bc, func_idx, func) {
                Some(owned) => (owned.ops() as *const [Opcode], Some(owned)),
                // Read a chunk at a time through `op_at` by `interpret_loop`.
                None if func.body().is_chunked() => {
                    (std::ptr::slice_from_raw_parts(std::ptr::null(), 0), None)
                }
                None => (func.ops() as *const [Opcode], None),
            },
        };
        frame.body = owned_body
            .as_deref()
            .map_or(func as *const HLFunction, |b| b as *const HLFunction);
        frame.ops = ops;

        // Bind arguments to first N registers
        let type_fun = bc.types[func.type_.0]
            .fun
            .as_ref()
            .expect("function should have fun type");
        for (i, arg) in args.iter().enumerate() {
            if i < type_fun.args.len() {
                frame.registers.set(i as u32, *arg);
            }
        }

        // A local of this activation, which outlives the frame: where the
        // frame sits on the native stack, for the trace to order it against
        // compiled frames.
        let native_mark = 0u8;
        frame.native_sp = std::ptr::addr_of!(native_mark) as usize;
        self.stack.push(frame);
        let published = self
            .stack
            .last()
            .is_some_and(|f| !f.registers.as_slice().is_empty());
        self.scan_roots_push_frame();

        // Main interpretation loop — always pop the frame even on error.
        // The findex is published for the sampling profiler so a sample landing
        // in the interpreter (or in a runtime helper it called) can be charged
        // to the bytecode function being executed, not just to the loop.
        let prev_findex = ash_core::profile::enter_interp(bc.functions[func_idx].findex as u32);
        let result = self.interpret_loop(bc, native_resolver, func_idx);
        ash_core::profile::leave_interp(prev_findex);
        if let Some(f) = self.stack.pop()
            && self.reg_pool.len() < POOL_CAP
        {
            self.reg_pool.push(f.into_buffer());
        }
        self.scan_roots_pop_frame(published);
        result
    }

    /// Main opcode dispatch loop for a function.
    fn interpret_loop(
        &mut self,
        bytecode: &DecodedBytecode,
        native_resolver: &NativeFunctionResolver,
        func_idx: usize,
    ) -> Result<NanBoxedValue> {
        loop {
            // Same reason as the SSA block loop: a Haxe loop that makes no
            // calls is invisible to a poll placed at function entry.
            self.report_stall_if_asked(bytecode);
            self.fiber_safe_point(1);
            let frame = self.stack.last().unwrap();
            let pc = frame.pc;
            // Borrowed, not cloned. `Cache::body` hands back a reference tied
            // to `bytecode` rather than to `self`, so the dispatch loop never
            // needed a copy -- and `Opcode` carries a `Vec<Reg>` in its CallN,
            // CallMethod, CallThis, CallClosure and Switch variants, so the
            // copy was a heap allocation per dispatch on exactly those. The
            // sampler charged 2% of a whole nbody run to `Opcode::clone`.
            let op = if (frame.ops as *const Opcode).is_null() {
                // A body read by chunk (see `call_body`), or a frame pushed
                // without its ops.
                self.frame_body(bytecode, func_idx).op_at(pc)
            } else {
                // The frame's body, which outlives the frame; see `ops`.
                unsafe { &*frame.ops }.get(pc)
            };
            let Some(op) = op else {
                return Ok(NanBoxedValue::void());
            };
            if let Opcode::Throw { exc } = op {
                self.capture_exception_stack(bytecode);
                if let Some(thrown) = self.stack.last().map(|f| f.registers.get(exc.0)) {
                    self.note_throw_site(thrown);
                }
            }
            if env_flag!("ASH_TRACE_ASSERT") {
                eprintln!(
                    "[TRACE] f{} {} pc={} op={:?}",
                    func_idx,
                    self.frame_body(bytecode, func_idx).name(),
                    pc,
                    op
                );
            }
            let result = match self.execute_opcode(bytecode, op, func_idx) {
                Ok(result) => result,
                Err(err) => {
                    // Opcode helpers (NullCheck, Assert, checked casts, and
                    // similar runtime operations) report Haxe exceptions as
                    // HLExceptionPropagation.  They must enter a Trap in this
                    // very frame; using `?` here skipped the local handler and
                    // only gave callers a chance to catch the value.
                    let exc = err
                        .downcast_ref::<HLExceptionPropagation>()
                        .map(|exception| exception.value);
                    if let Some(exc) = exc {
                        if matches!(op, Opcode::NullCheck { .. }) {
                            self.capture_exception_stack(bytecode);
                            self.note_throw_site(exc);
                        }
                        let frame = self.stack.last_mut().unwrap();
                        if let Some((target_pc, exc_reg)) = frame.trap_stack.pop() {
                            frame.registers.set(exc_reg, exc);
                            frame.pc = target_pc;
                            continue;
                        }
                    }
                    return Err(err);
                }
            };

            match result {
                StepResult::Continue => {
                    self.stack.last_mut().unwrap().pc += 1;
                }
                StepResult::Jump(offset) => {
                    // offset is relative to the NEXT instruction
                    let (next_pc, hot) = {
                        let frame = self.stack.last_mut().unwrap();
                        let next_pc = (frame.pc as i64) + 1 + (offset as i64);
                        let hot = if offset < 0 {
                            frame.backedges = frame.backedges.wrapping_add(1);
                            // Every 64th, not once. Promotion is driven by a
                            // count crossing a threshold, and there are two of
                            // them to cross -- Cranelift then LLVM -- so a
                            // single signal would stall the ladder at the
                            // first. The mask keeps the cost on the hot path
                            // to an add and a test.
                            frame.backedges & (HOT_LOOP_BACKEDGES - 1) == 0
                        } else {
                            false
                        };
                        frame.pc = next_pc as usize;
                        (next_pc as usize, hot)
                    };
                    if hot {
                        self.note_hot_loop(bytecode, func_idx, next_pc);
                        if let Some(ret) =
                            self.try_osr_transfer(bytecode, func_idx, next_pc, None)?
                        {
                            return Ok(ret);
                        }
                    }
                }
                StepResult::JumpAbs(target_pc) => {
                    self.stack.last_mut().unwrap().pc = target_pc;
                }
                StepResult::Return(value) => {
                    return Ok(value);
                }
                StepResult::Call { findex, args, dst } => {
                    if env_flag!("ASH_TRACE_NATIVE") {
                        let is_bc = func_of(&self.targets, findex).is_some();
                        let is_nat = native_of(&self.targets, findex).is_some();
                        let depth = self.stack.len();
                        eprintln!(
                            "[trace] call findex={} bc={} nat={} args={} depth={}",
                            findex,
                            is_bc,
                            is_nat,
                            args.len(),
                            depth
                        );
                        use std::io::Write;
                        std::io::stderr().flush().ok();
                    }
                    let call_result = self.call_function(bytecode, native_resolver, findex, &args);
                    // Hand the buffer back. The Call arms pop from arg_pool but
                    // nothing on this path ever pushed, so the pool was
                    // permanently empty and every interpreted call above arity
                    // zero paid a malloc and a free. The callee has already
                    // copied the arguments into its own registers by the time
                    // call_function returns, on both the Ok and Err paths — so
                    // recycle on both, or an exception unwind drains the pool.
                    {
                        let mut args = args;
                        if self.arg_pool.len() < POOL_CAP {
                            args.clear();
                            self.arg_pool.push(args);
                        }
                    }
                    match call_result {
                        Ok(ret) => {
                            let func = self.frame_body(bytecode, func_idx);
                            let dst_kind = bytecode.types[func.regs[dst as usize].0].kind;
                            let coerced = self.call_result_for(bytecode, findex, ret, dst_kind);
                            self.stack.last_mut().unwrap().registers.set(dst, coerced);
                            self.stack.last_mut().unwrap().pc += 1;

                            // The recursion arm of OSR. A frame in a hot loop
                            // leaves at a back-edge; a recursing frame had no
                            // equivalent and ran to completion interpreted.
                            //
                            // Fires on the FIRST self-return in each frame, not
                            // on a count mask: the back-edge mask counts within
                            // one frame, which suits a loop going round
                            // thousands of times and never fires for recursion,
                            // where each frame returns into itself a couple of
                            // times and the FUNCTION is hot across many shallow
                            // frames.
                            if func_of(&self.targets, findex) == Some(func_idx) {
                                let (resume_pc, first) = {
                                    let frame = self.stack.last_mut().unwrap();
                                    frame.self_returns = frame.self_returns.wrapping_add(1);
                                    (frame.pc, frame.self_returns == 1)
                                };
                                if first {
                                    let rec_findex = self.bytecode_findex_of(bytecode, func_idx);
                                    // A recursing frame reaches its first
                                    // self-return long before the function
                                    // crosses the promotion threshold, so the
                                    // one attempt note_hot_loop makes lands on
                                    // "no installed code yet". Retry on a coarse
                                    // counter: building an entry re-optimizes
                                    // the AIR, so it must not run per probe.
                                    self.recursion_osr_probes =
                                        self.recursion_osr_probes.wrapping_add(1);
                                    if self.hot_loops.contains(&(rec_findex, resume_pc)) {
                                        if self.recursion_osr_probes.is_multiple_of(128) {
                                            self.late_osr_entry(
                                                bytecode, func_idx, rec_findex, resume_pc,
                                            );
                                        }
                                    } else {
                                        self.note_hot_loop(bytecode, func_idx, resume_pc);
                                    }
                                    if let Some(ret) =
                                        self.try_osr_transfer(bytecode, func_idx, resume_pc, None)?
                                    {
                                        return Ok(ret);
                                    }
                                }
                            }

                            self.apply_pending_reload(native_resolver);
                        }
                        Err(e) => {
                            if let Some(hl_exc) = e.downcast_ref::<HLExceptionPropagation>() {
                                let exc_val = hl_exc.value;
                                let frame = self.stack.last_mut().unwrap();
                                if let Some((target_pc, exc_reg)) = frame.trap_stack.pop() {
                                    frame.registers.set(exc_reg, exc_val);
                                    frame.pc = target_pc;
                                    // Continue from catch block (no pc increment)
                                } else {
                                    return Err(e);
                                }
                            } else {
                                return Err(e);
                            }
                        }
                    }
                }
            }
        }
    }

    /// Apply a reload the runtime has flagged: recompile what changed,
    /// then point every body the interpreter resolves from now on at the
    /// new bytecode. Polled after a native call returns, on both walkers,
    /// since `hl.Api.checkReload()` is the native that flags it.
    /// Apply a reload the watcher flagged, if there is one. Polled after
    /// every call returns, so the no-reload answer is one load.
    #[inline]
    fn apply_pending_reload(&mut self, native_resolver: &NativeFunctionResolver) {
        if !ash_core::reload::take_reload_pending() {
            return;
        }
        self.apply_reload(native_resolver);
    }

    /// Apply a reload flagged since a call last returned, if one is: for
    /// a host that enters the program from outside, between runs, where no
    /// call of the interpreter's own returns first. Not from inside a
    /// native the program is in.
    pub fn poll_reload(&mut self, native_resolver: &NativeFunctionResolver) {
        self.apply_pending_reload(native_resolver);
    }

    /// The runtime tables the tiers and the reload context share: where the
    /// globals and the module context's function tables are, how much room
    /// they have, and the C types.
    fn shared_handles(&self) -> SharedRuntimeHandles {
        let (globals_data_ptr, nglobals) = self.c_type_factory.globals_data();
        SharedRuntimeHandles {
            globals_data_ptr,
            nglobals,
            c_types: self.c_type_factory.as_slice().to_vec(),
            module_ctx: self.c_type_factory.module_ctx(),
            function_slots: self.c_type_factory.function_slots(),
            global_slots: self.c_type_factory.global_slots(),
        }
    }

    /// Make room in the runtime tables for what a reload added, and return
    /// them as they are now: the globals the new program counts, and the C
    /// types of its types after the running ones.
    fn grow_runtime(&mut self, bc: &DecodedBytecode) -> SharedRuntimeHandles {
        self.c_type_factory.grow_globals(bc.globals.len());
        if self.globals.len() < bc.globals.len() {
            self.globals.resize(bc.globals.len(), NanBoxedValue::null());
        }
        let have = self.c_type_factory.as_slice().len();
        if bc.types.len() > have {
            self.c_type_factory.append_types(&bc.types[have..]);
        }
        self.shared_handles()
    }

    /// The program frames start on now: the reloaded one once there is one.
    /// Code that was handed a program before a reload reads the functions it
    /// calls through this, since one a reload added is only in the new
    /// program's tables, and a closure made after the reload can be called
    /// from a frame that began before it.
    #[inline]
    fn current<'a>(&self, bytecode: &'a DecodedBytecode) -> &'a DecodedBytecode {
        self.reloaded_bytecode.unwrap_or(bytecode)
    }

    /// Give the findex-indexed tables entries for the functions and natives
    /// of `bc`, which has more of them after a reload that added some. Those
    /// it already had are where they were, so their entries are rewritten as
    /// they stood.
    fn extend_tables(&mut self, bc: &DecodedBytecode) {
        let top = bc
            .functions
            .iter()
            .map(|f| f.findex)
            .chain(bc.natives.iter().map(|n| n.findex))
            .max()
            .map_or(0, |max| max as usize + 1);
        if top > self.targets.len() {
            self.targets.resize(top, CallTarget::Missing);
        }
        for (i, f) in bc.functions.iter().enumerate() {
            self.targets[f.findex as usize] = CallTarget::Func(i as u32);
        }
        for (i, n) in bc.natives.iter().enumerate() {
            self.targets[n.findex as usize] = CallTarget::Native(i as u32);
        }
        let natives = bc.natives.len();
        if natives > self.native_fn_cache.len() {
            self.native_fn_cache.resize(natives, std::ptr::null_mut());
            self.native_ctx_cache.resize(natives, 0);
            self.native_record_cache.resize(natives, false);
        }
    }

    #[cold]
    #[inline(never)]
    fn apply_reload(&mut self, native_resolver: &NativeFunctionResolver) {
        // The reload does not wait for a compile in flight: one that began
        // before it is discarded when it returns, and the slot it published
        // goes back to the interpreter (`tiered_compile_tier`). The top
        // tier's lock is taken only if it is free.
        let ctx = self
            .tiered_runtime
            .as_ref()
            .map(|t| Arc::clone(&t.shared_ctx));
        let mut llvm = ctx.as_ref().and_then(|c| c.llvm.try_lock().ok());
        let mut shared = None;
        let mut setup = None;
        if let Some(new_bc) = ash_core::reload::do_reload(|bc| {
            let handles = self.grow_runtime(bc);
            shared = Some(handles.clone());
            handles
        }) {
            if let (Some(ctx), Some(shared)) = (ctx.as_ref(), shared.as_ref()) {
                ctx.reload(llvm.as_deref_mut(), Arc::new(new_bc.clone()), shared);
            }
            // Leak the old utf16_strings cache — live NanBoxed registers
            // in the current (old) frame hold raw pointers into those
            // Vec<u16> buffers. Clearing would create dangling pointers.
            let old_cache = std::mem::take(&mut self.utf16_strings);
            Box::leak(Box::new(old_cache));

            // Pre-populate the new cache from the new bytecode's string
            // table. This ensures all Opcode::String hits return new
            // strings regardless of which bytecode ref interpret_loop holds.
            for (idx, s) in new_bc.strings.iter().enumerate() {
                let mut buf: Vec<u16> = s.encode_utf16().collect();
                buf.push(0);
                self.utf16_strings.insert(idx, buf);
            }

            self.field_hash_cache.clear();

            self.extend_tables(&new_bc);
            // Doors, hot-loop marks and closure scans describe the bodies
            // before the reload; the tiers above start over from the interpreter.
            self.osr_attached.clear();
            self.hot_loops.clear();
            self.late_pending.clear();
            self.compiled_only_deps_ready.clear();
            self.demand_local.clear();

            // Invalidate tiered JIT cache — compiled functions still
            // point to old code. Forces fallback to interpreter which
            // uses the new bytecode. Beads reload (Compiled →
            // Interpreted, will recompile); deopt'd beads are cleared
            // so the gate re-registers them fresh.
            if let Some(tiered) = self.tiered_runtime.as_mut() {
                for slot in tiered.entries.iter_mut() {
                    *slot = None;
                }
                // Reset every bead to the interpreter
                // and clear all tier-promotion flags.
                for (findex, slot) in tiered.beads.iter_mut().enumerate() {
                    let dead = slot
                        .as_ref()
                        .map(|b| {
                            b.reset_to_interpreter();
                            !b.bead().is_valid()
                        })
                        .unwrap_or(false);
                    if dead {
                        *slot = None;
                        tiered.gate_checked[findex] = false;
                    }
                }
            }

            // Re-initialize constants from the new bytecode so that
            // globals (string literals, class descriptors) reflect V2.
            if let Err(e) = self.init_constants(&new_bc, native_resolver) {
                eprintln!("[hot-reload] warning: init_constants failed: {}", e);
            }

            // Bodies optimized from V1 describe V1's
            // functions; a findex may not even be the
            // same function in V2.
            self.air.invalidate();
            self.ssa.invalidate();

            let leaked: &'static DecodedBytecode = Box::leak(Box::new(new_bc));
            self.reloaded_bytecode = Some(leaked);
            setup = leaked.reload_init.map(|findex| (leaked, findex));
        }
        // Set up the classes the new program adds, which its entry function
        // does at start and a reload does not run. Not under the top tier's
        // lock: the call may promote.
        drop(llvm);
        if let Some((bc, findex)) = setup {
            match self.call_function(bc, native_resolver, findex, &[]) {
                Ok(_) => ash_core::reload::setup_done(),
                Err(e) => eprintln!(
                    "[hot-reload] warning: setting up the new classes failed: {e}; \
                     the next reload sets them up again"
                ),
            }
        }
    }

    /// The body the first call of a function decoded by chunk runs from: a
    /// copy the call owns, decoded whole and freed when the call returns. A
    /// large function is mostly a static initializer that runs once, start
    /// to end. Later calls run the shared body a chunk at a time, so one that
    /// returns early -- a guard in front of a large initialization --
    /// decodes only the chunks it reaches.
    fn call_body(
        &mut self,
        bc: &DecodedBytecode,
        func_idx: usize,
        func: &HLFunction,
    ) -> Option<Box<HLFunction>> {
        let raw = bc.functions.get(func_idx)?;
        (std::ptr::eq(func, raw) && func.body().is_chunked() && self.called_large.insert(func_idx))
            .then(|| Box::new(func.clone()))
    }

    /// The body the innermost frame is executing, when it is `func_idx`'s:
    /// the one it started on, whatever the AIR cache holds now. Any other
    /// frame's body is resolved through the cache.
    #[inline]
    fn frame_body<'b>(&self, bytecode: &'b DecodedBytecode, func_idx: usize) -> &'b HLFunction {
        match self.stack.last() {
            Some(f) if f.function_index == func_idx && !f.body.is_null() => unsafe { &*f.body },
            _ => self.air.body(bytecode, func_idx),
        }
    }

    /// Whether `addr` is a register slot of a frame on this stack or on a
    /// suspended Haxe thread's -- the target of a ref made by `Ref`, whose
    /// memory is a `NanBoxedValue` rather than HL's own layout for the kind.
    fn ref_targets_register(&self, addr: usize) -> bool {
        self.stack
            .iter()
            .rev()
            .chain(self.fiber_stacks.values().flatten())
            .any(|f| f.registers.holds(addr))
    }

    /// Execute a single opcode. Returns what action the loop should take.
    fn execute_opcode(
        &mut self,
        bytecode: &DecodedBytecode,
        op: &Opcode,
        func_idx: usize,
    ) -> Result<StepResult> {
        let func = self.frame_body(bytecode, func_idx);
        let frame = self.stack.last_mut().unwrap();

        match op {
            // ===== Movement / Constants =====
            Opcode::Mov { dst, src } => {
                let val = frame.registers.get(src.0);
                frame.registers.set(dst.0, val);
            }
            Opcode::Int { dst, ptr } => {
                // Through the cache, not `bytecode.ints[ptr.0]`: a pass may
                // have minted this constant, and a minted one is named by an
                // index past the end of the module's pool.
                let val = self
                    .air
                    .int_at(bytecode, func_idx, ptr.0)
                    .ok_or_else(|| anyhow!("Int operand {} names no constant", ptr.0))?;
                // The pool holds i32; an I64 register takes the signed value,
                // as HashLink's own store_const does.
                let v = if bytecode.types[func.regs[dst.0 as usize].0].kind == hl::hl_type_kind_HI64
                {
                    NanBoxedValue::from_i64(val as i64)
                } else {
                    NanBoxedValue::from_i32(val)
                };
                let frame = self.stack.last_mut().unwrap();
                frame.registers.set(dst.0, v);
            }
            Opcode::Float { dst, ptr } => {
                let val = bytecode.floats[ptr.0];
                frame.registers.set(
                    dst.0,
                    narrow_to_reg(bytecode, func, dst.0, NanBoxedValue::from_f64(val)),
                );
            }
            Opcode::Bool { dst, value } => {
                frame.registers.set(dst.0, NanBoxedValue::from_bool(*value));
            }
            Opcode::Bytes { dst, ptr } => {
                let pos = bytecode.bytes_pos[ptr.0];
                let bytes_ptr = bytecode
                    .bytes_data
                    .get(pos..)
                    .ok_or_else(|| anyhow!("Bytes constant out of bounds: {}", ptr.0))?
                    .as_ptr();
                frame
                    .registers
                    .set(dst.0, NanBoxedValue::from_bytes_ptr(bytes_ptr as usize));
            }
            Opcode::String { dst, ptr } => {
                // HashLink uses UTF-16 strings internally.
                // Get or create a cached null-terminated UTF-16 version of the string.
                let utf16_ptr = if let Some(cached) = self.utf16_strings.get(&ptr.0) {
                    cached.as_ptr()
                } else {
                    let s = bytecode
                        .strings
                        .get(ptr.0)
                        .ok_or_else(|| anyhow!("String constant out of bounds: {}", ptr.0))?;
                    let mut buf: Vec<u16> = s.encode_utf16().collect();
                    buf.push(0);
                    self.utf16_strings.insert(ptr.0, buf);
                    self.utf16_strings[&ptr.0].as_ptr()
                };
                frame
                    .registers
                    .set(dst.0, NanBoxedValue::from_bytes_ptr(utf16_ptr as usize));
            }
            Opcode::Null { dst } => {
                frame.registers.set(dst.0, NanBoxedValue::null());
            }

            // ===== Arithmetic =====
            Opcode::Add { dst, a, b } => {
                let va = frame.registers.get(a.0);
                let vb = frame.registers.get(b.0);
                let result = if let Some(r) = va.binary_int_op(vb, IntBinOp::Add) {
                    r
                } else if let Some(r) = va.binary_float_op(vb, FloatBinOp::Add) {
                    r
                } else {
                    return Err(anyhow!(
                        "Add: incompatible types {:?} + {:?} in {} at pc={} (dst=r{}, a=r{}, b=r{})",
                        va,
                        vb,
                        func.name(),
                        frame.pc,
                        dst.0,
                        a.0,
                        b.0
                    ));
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::Sub { dst, a, b } => {
                let va = frame.registers.get(a.0);
                let vb = frame.registers.get(b.0);
                let result = if let Some(r) = va.binary_int_op(vb, IntBinOp::Sub) {
                    r
                } else if let Some(r) = va.binary_float_op(vb, FloatBinOp::Sub) {
                    r
                } else {
                    return Err(anyhow!("Sub: incompatible types"));
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::Mul { dst, a, b } => {
                let va = frame.registers.get(a.0);
                let vb = frame.registers.get(b.0);
                let result = if let Some(r) = va.binary_int_op(vb, IntBinOp::Mul) {
                    r
                } else if let Some(r) = va.binary_float_op(vb, FloatBinOp::Mul) {
                    r
                } else {
                    return Err(anyhow!("Mul: incompatible types"));
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::SDiv { dst, a, b } => {
                let va = frame.registers.get(a.0);
                let vb = frame.registers.get(b.0);
                let result = if let Some(r) = va.binary_int_op(vb, IntBinOp::SDiv) {
                    r
                } else if let Some(r) = va.binary_float_op(vb, FloatBinOp::SDiv) {
                    r
                } else {
                    return Err(anyhow!("SDiv: incompatible types or div by zero"));
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::UDiv { dst, a, b } => {
                let va = frame.registers.get(a.0);
                let vb = frame.registers.get(b.0);
                let result = va
                    .binary_int_op(vb, IntBinOp::UDiv)
                    .ok_or_else(|| anyhow!("UDiv: incompatible types or div by zero"))?;
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::SMod { dst, a, b } => {
                let va = frame.registers.get(a.0);
                let vb = frame.registers.get(b.0);
                let result = if let Some(r) = va.binary_int_op(vb, IntBinOp::SMod) {
                    r
                } else if let Some(r) = va.binary_float_op(vb, FloatBinOp::SMod) {
                    r
                } else {
                    return Err(anyhow!("SMod: incompatible types or div by zero"));
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::UMod { dst, a, b } => {
                let va = frame.registers.get(a.0);
                let vb = frame.registers.get(b.0);
                // UMod only on integers
                let l = va.as_i32() as u32;
                let r = vb.as_i32() as u32;
                if r == 0 {
                    return Err(anyhow!("UMod: division by zero"));
                }
                frame
                    .registers
                    .set(dst.0, NanBoxedValue::from_i32((l % r) as i32));
            }
            Opcode::Shl { dst, a, b } => {
                self.int_binop(func, IntBinOp::Shl, dst.0, a.0, b.0)?;
            }
            Opcode::SShr { dst, a, b } => {
                self.int_binop(func, IntBinOp::SShr, dst.0, a.0, b.0)?;
            }
            Opcode::UShr { dst, a, b } => {
                self.int_binop(func, IntBinOp::UShr, dst.0, a.0, b.0)?;
            }
            Opcode::And { dst, a, b } => {
                self.int_binop(func, IntBinOp::And, dst.0, a.0, b.0)?;
            }
            Opcode::Or { dst, a, b } => {
                self.int_binop(func, IntBinOp::Or, dst.0, a.0, b.0)?;
            }
            Opcode::Xor { dst, a, b } => {
                self.int_binop(func, IntBinOp::Xor, dst.0, a.0, b.0)?;
            }
            Opcode::Neg { dst, src } => {
                let val = frame.registers.get(src.0);
                let result = if val.is_i32() {
                    NanBoxedValue::from_i32(val.as_i32().wrapping_neg())
                } else if val.is_i64() {
                    NanBoxedValue::from_i64(val.as_i64_lossy().wrapping_neg())
                } else if val.is_f64() {
                    NanBoxedValue::from_f64(-val.as_f64())
                } else {
                    return Err(anyhow!("Neg: unsupported type {:?}", val));
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::Not { dst, src } => {
                let val = frame.registers.get(src.0);
                let result = if val.is_i32() {
                    NanBoxedValue::from_i32(!val.as_i32())
                } else if val.is_i64() {
                    NanBoxedValue::from_i64(!val.as_i64_lossy())
                } else if val.is_bool() {
                    NanBoxedValue::from_bool(!val.as_bool())
                } else {
                    return Err(anyhow!("Not: unsupported type {:?}", val));
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::Incr { dst } => {
                let val = frame.registers.get(dst.0);
                if val.is_i32() {
                    frame.registers.set(
                        dst.0,
                        narrow_to_reg(
                            bytecode,
                            func,
                            dst.0,
                            NanBoxedValue::from_i32(val.as_i32().wrapping_add(1)),
                        ),
                    );
                } else if val.is_i64() {
                    frame.registers.set(
                        dst.0,
                        NanBoxedValue::from_i64(val.as_i64_lossy().wrapping_add(1)),
                    );
                } else if val.is_f64() {
                    frame
                        .registers
                        .set(dst.0, NanBoxedValue::from_f64(val.as_f64() + 1.0));
                }
            }
            Opcode::Decr { dst } => {
                let val = frame.registers.get(dst.0);
                if val.is_i32() {
                    frame.registers.set(
                        dst.0,
                        narrow_to_reg(
                            bytecode,
                            func,
                            dst.0,
                            NanBoxedValue::from_i32(val.as_i32().wrapping_sub(1)),
                        ),
                    );
                } else if val.is_i64() {
                    frame.registers.set(
                        dst.0,
                        NanBoxedValue::from_i64(val.as_i64_lossy().wrapping_sub(1)),
                    );
                } else if val.is_f64() {
                    frame
                        .registers
                        .set(dst.0, NanBoxedValue::from_f64(val.as_f64() - 1.0));
                }
            }

            // ===== Function Calls =====
            Opcode::Call0 { dst, fun } => {
                // An empty Vec never allocated, but taking one keeps every
                // Call arm symmetrical with the trampoline's reclaim.
                let mut args = self.arg_pool.pop().unwrap_or_default();
                args.clear();
                return Ok(StepResult::Call {
                    findex: fun.0,
                    args,
                    dst: dst.0,
                });
            }
            Opcode::Call1 { dst, fun, arg0 } => {
                let a0 = frame.registers.get(arg0.0);
                let mut args = self.arg_pool.pop().unwrap_or_default();
                args.clear();
                args.push(a0);
                return Ok(StepResult::Call {
                    findex: fun.0,
                    args,
                    dst: dst.0,
                });
            }
            Opcode::Call2 {
                dst,
                fun,
                arg0,
                arg1,
            } => {
                let a0 = frame.registers.get(arg0.0);
                let a1 = frame.registers.get(arg1.0);
                let mut args = self.arg_pool.pop().unwrap_or_default();
                args.clear();
                args.push(a0);
                args.push(a1);
                return Ok(StepResult::Call {
                    findex: fun.0,
                    args,
                    dst: dst.0,
                });
            }
            Opcode::Call3 {
                dst,
                fun,
                arg0,
                arg1,
                arg2,
            } => {
                let a0 = frame.registers.get(arg0.0);
                let a1 = frame.registers.get(arg1.0);
                let a2 = frame.registers.get(arg2.0);
                let mut args = self.arg_pool.pop().unwrap_or_default();
                args.clear();
                args.push(a0);
                args.push(a1);
                args.push(a2);
                return Ok(StepResult::Call {
                    findex: fun.0,
                    args,
                    dst: dst.0,
                });
            }
            Opcode::Call4 {
                dst,
                fun,
                arg0,
                arg1,
                arg2,
                arg3,
            } => {
                let a0 = frame.registers.get(arg0.0);
                let a1 = frame.registers.get(arg1.0);
                let a2 = frame.registers.get(arg2.0);
                let a3 = frame.registers.get(arg3.0);
                let mut args = self.arg_pool.pop().unwrap_or_default();
                args.clear();
                args.push(a0);
                args.push(a1);
                args.push(a2);
                args.push(a3);
                return Ok(StepResult::Call {
                    findex: fun.0,
                    args,
                    dst: dst.0,
                });
            }
            Opcode::CallN { dst, fun, args } => {
                let mut arg_vals = self.arg_pool.pop().unwrap_or_default();
                arg_vals.clear();
                arg_vals.extend(args.iter().map(|r| frame.registers.get(r.0)));
                return Ok(StepResult::Call {
                    findex: fun.0,
                    args: arg_vals,
                    dst: dst.0,
                });
            }
            Opcode::CallMethod { dst, field, args } | Opcode::CallThis { dst, field, args } => {
                return self.op_call_method(
                    bytecode,
                    func,
                    func_idx,
                    matches!(op, Opcode::CallThis { .. }),
                    dst.0,
                    field.0,
                    args,
                );
            }
            Opcode::CallClosure { dst, fun, args } => {
                return self.op_call_closure(bytecode, func, func_idx, dst.0, fun.0, args);
            }

            // ===== Closures =====
            Opcode::StaticClosure { dst, fun } => {
                return self.op_static_closure(bytecode, func, func_idx, dst.0, fun.0);
            }
            Opcode::InstanceClosure { dst, fun, obj } => {
                return self.op_instance_closure(bytecode, func, func_idx, dst.0, fun.0, obj.0);
            }
            Opcode::VirtualClosure { dst, obj, field } => {
                return self.op_virtual_closure(bytecode, func, func_idx, dst.0, obj.0, field.0);
            }

            // ===== Globals =====
            Opcode::GetGlobal { dst, global } => {
                let mut val = if global.0 < self.globals.len() {
                    self.globals[global.0]
                } else {
                    NanBoxedValue::null()
                };
                // If our NanBoxed store is null, check the shared globals_data array.
                // Native stdlib may have written to global_value slots (which point into
                // globals_data) without going through the interpreter's SetGlobal.
                if val.is_null() {
                    let (gd, nglobals) = self.c_type_factory.globals_data();
                    if !gd.is_null() && global.0 < nglobals {
                        let raw = unsafe { *gd.add(global.0) };
                        if !raw.is_null() {
                            val = NanBoxedValue::from_ptr(raw as usize);
                            // Cache it in our globals for future reads
                            self.globals[global.0] = val;
                        }
                    }
                }
                frame.registers.set(dst.0, val);
            }
            Opcode::SetGlobal { global, src } => {
                let val = frame.registers.get(src.0);
                if global.0 >= self.globals.len() {
                    self.globals.resize(global.0 + 1, NanBoxedValue::null());
                }
                self.globals[global.0] = val;
                // Also update globals_data so native code sees the new value
                let (gd, nglobals) = self.c_type_factory.globals_data();
                if !gd.is_null() && global.0 < nglobals {
                    unsafe {
                        *gd.add(global.0) = if val.is_null() || val.is_void() {
                            std::ptr::null_mut()
                        } else {
                            val.as_ptr() as *mut c_void
                        };
                    }
                }
            }

            // ===== Fields =====
            Opcode::Field { dst, obj, field } => {
                return self.op_field_get(bytecode, func, func_idx, dst.0, obj.0, field.0);
            }
            Opcode::GetThis { dst, field } => {
                let obj_type_idx = func.regs[0].0;
                let obj_kind = bytecode.types[obj_type_idx].kind;
                let obj_c_type = self.c_type_factory.get(obj_type_idx) as *mut c_void;
                let dst_kind = bytecode.types[func.regs[dst.0 as usize].0].kind;
                let get_rt = self.fn_get_obj_rt;
                let obj_val = frame.registers.get(0); // reg 0 is 'this'
                if obj_val.is_null() || obj_val.is_void() {
                    frame.registers.set(dst.0, NanBoxedValue::null());
                } else if obj_kind == hl::hl_type_kind_HOBJ || obj_kind == hl::hl_type_kind_HSTRUCT
                {
                    let obj_ptr = obj_val.as_ptr() as *mut u8;
                    let val = unsafe {
                        Self::read_obj_field(
                            obj_ptr, field.0, dst_kind, obj_c_type, obj_kind, get_rt,
                        )
                    };
                    if env_flag!("ASH_DBG_FIELD") {
                        eprintln!(
                            "[GETTHIS-OBJ] f{} pc={} obj_ty={} obj_kind={} field={} dst_kind={} -> {:?}",
                            func_idx, frame.pc, obj_type_idx, obj_kind, field.0, dst_kind, val
                        );
                    }
                    frame.registers.set(dst.0, val);
                } else if obj_kind == hl::hl_type_kind_HVIRTUAL {
                    if let Some(addr) =
                        unsafe { Self::virtual_field_address(obj_val.as_ptr() as *mut u8, field.0) }
                    {
                        let val = unsafe { Self::read_value_at(addr, dst_kind) };
                        if env_flag!("ASH_DBG_FIELD") {
                            eprintln!(
                                "[GETTHIS-VIRT] f{} pc={} obj_ty={} field={} addr={:p} dst_kind={} -> {:?}",
                                func_idx, frame.pc, obj_type_idx, field.0, addr, dst_kind, val
                            );
                        }
                        frame.registers.set(dst.0, val);
                    } else {
                        let val = if let Some(hfield) =
                            Self::resolve_typed_field_hash(bytecode, obj_type_idx, field.0)
                        {
                            let dst_type_idx = func.regs[dst.0 as usize].0;
                            let dst_type_ptr = self.c_type_factory.get(dst_type_idx) as *mut c_void;
                            self.dyn_get_field_checked(
                                bytecode,
                                obj_val.as_ptr() as *mut c_void,
                                hfield,
                                dst_kind,
                                dst_type_ptr,
                            )?
                        } else {
                            NanBoxedValue::null()
                        };
                        let frame = self.stack.last_mut().unwrap();
                        if env_flag!("ASH_DBG_FIELD") {
                            eprintln!(
                                "[GETTHIS-VIRT-FALLBACK] f{} pc={} obj_ty={} field={} -> {:?}",
                                func_idx, frame.pc, obj_type_idx, field.0, val
                            );
                        }
                        frame.registers.set(dst.0, val);
                    }
                } else if let Some(hfield) =
                    Self::resolve_typed_field_hash(bytecode, obj_type_idx, field.0)
                {
                    let obj_ptr = obj_val.as_ptr() as *mut c_void;
                    let dst_type_idx = func.regs[dst.0 as usize].0;
                    let dst_type_ptr = self.c_type_factory.get(dst_type_idx) as *mut c_void;
                    let out = self.dyn_get_field_checked(
                        bytecode,
                        obj_ptr,
                        hfield,
                        dst_kind,
                        dst_type_ptr,
                    )?;
                    let frame = self.stack.last_mut().unwrap();
                    frame.registers.set(dst.0, out);
                } else {
                    frame.registers.set(dst.0, NanBoxedValue::null());
                }
            }
            Opcode::SetField { obj, field, src } => {
                return self.op_field_set(bytecode, func, func_idx, obj.0, field.0, src.0);
            }
            Opcode::SetThis { field, src } => {
                let obj_type_idx = func.regs[0].0;
                let obj_kind = bytecode.types[obj_type_idx].kind;
                let obj_c_type = self.c_type_factory.get(obj_type_idx) as *mut c_void;
                let src_type_idx = func.regs[src.0 as usize].0;
                let src_kind = bytecode.types[src_type_idx].kind;
                let get_rt = self.fn_get_obj_rt;
                let (mk_dyn, pt_i32, pt_f64, pt_bool) = (
                    self.fn_make_dyn,
                    self.prim_t_i32,
                    self.prim_t_f64,
                    self.prim_t_bool,
                );
                let obj_val = frame.registers.get(0); // reg 0 is 'this'
                if !obj_val.is_null() && !obj_val.is_void() {
                    let src_val = Self::box_for_dynamic_slot(
                        mk_dyn,
                        pt_i32,
                        pt_f64,
                        pt_bool,
                        src_kind,
                        frame.registers.get(src.0),
                    );
                    if obj_kind == hl::hl_type_kind_HOBJ || obj_kind == hl::hl_type_kind_HSTRUCT {
                        let obj_ptr = obj_val.as_ptr() as *mut u8;
                        if env_flag!("ASH_DBG_FIELD") {
                            eprintln!(
                                "[SETTHIS-OBJ] f{} pc={} obj_ty={} obj_kind={} field={} src_kind={} src={:?}",
                                func_idx,
                                frame.pc,
                                obj_type_idx,
                                obj_kind,
                                field.0,
                                src_kind,
                                src_val
                            );
                        }
                        unsafe {
                            Self::write_obj_field(
                                obj_ptr, field.0, src_kind, src_val, obj_c_type, obj_kind, get_rt,
                            );
                        }
                    } else if obj_kind == hl::hl_type_kind_HVIRTUAL {
                        if let Some(addr) = unsafe {
                            Self::virtual_field_address(obj_val.as_ptr() as *mut u8, field.0)
                        } {
                            if env_flag!("ASH_DBG_FIELD") {
                                eprintln!(
                                    "[SETTHIS-VIRT] f{} pc={} obj_ty={} field={} addr={:p} src_kind={} src={:?}",
                                    func_idx,
                                    frame.pc,
                                    obj_type_idx,
                                    field.0,
                                    addr,
                                    src_kind,
                                    src_val
                                );
                            }
                            unsafe { Self::write_value_at(addr, src_kind, src_val) };
                        } else {
                            if let Some(hfield) =
                                Self::resolve_typed_field_hash(bytecode, obj_type_idx, field.0)
                            {
                                let obj_ptr = obj_val.as_ptr() as *mut c_void;
                                let src_type_ptr =
                                    self.c_type_factory.get(src_type_idx) as *mut c_void;
                                Self::dyn_set_field_by_hash(
                                    obj_ptr,
                                    hfield,
                                    src_val,
                                    src_kind,
                                    src_type_ptr,
                                    self.fn_dyn_setd,
                                    self.fn_dyn_setf,
                                    self.fn_dyn_seti64,
                                    self.fn_dyn_seti,
                                    self.fn_dyn_setp,
                                );
                            }
                            if env_flag!("ASH_DBG_FIELD") {
                                eprintln!(
                                    "[SETTHIS-VIRT-FALLBACK] f{} pc={} obj_ty={} field={} src={:?}",
                                    func_idx, frame.pc, obj_type_idx, field.0, src_val
                                );
                            }
                        }
                    } else if let Some(hfield) =
                        Self::resolve_typed_field_hash(bytecode, obj_type_idx, field.0)
                    {
                        let obj_ptr = obj_val.as_ptr() as *mut c_void;
                        let src_type_ptr = self.c_type_factory.get(src_type_idx) as *mut c_void;
                        Self::dyn_set_field_by_hash(
                            obj_ptr,
                            hfield,
                            src_val,
                            src_kind,
                            src_type_ptr,
                            self.fn_dyn_setd,
                            self.fn_dyn_setf,
                            self.fn_dyn_seti64,
                            self.fn_dyn_seti,
                            self.fn_dyn_setp,
                        );
                    }
                }
            }
            Opcode::DynGet { dst, obj, field } => {
                return self.op_dyn_get(bytecode, func, func_idx, dst.0, obj.0, field.0);
            }
            Opcode::DynSet { obj, field, src } => {
                return self.op_dyn_set(bytecode, func, func_idx, obj.0, field.0, src.0);
            }

            // ===== Conditional Jumps =====
            Opcode::JTrue { cond, offset } => {
                let val = frame.registers.get(cond.0);
                if val.to_bool() {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JFalse { cond, offset } => {
                let val = frame.registers.get(cond.0);
                if !val.to_bool() {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JNull { reg, offset } => {
                let val = frame.registers.get(reg.0);
                if val.is_null() {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JNotNull { reg, offset } => {
                let val = frame.registers.get(reg.0);
                if !val.is_null() {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JSLt { a, b, offset } => {
                if self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::SLt) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JSGte { a, b, offset } => {
                if self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::SGte) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JSGt { a, b, offset } => {
                if self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::SGt) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JSLte { a, b, offset } => {
                if self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::SLte) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JULt { a, b, offset } => {
                if self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::ULt) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JUGte { a, b, offset } => {
                if self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::UGte) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            // "Not less than" is the NEGATION of Lt, which is not Gte once
            // floats are involved: every comparison against NaN is false, so
            // !(a < b) is TRUE for NaN while (a >= b) is FALSE. Integers are a
            // total order, where the two agree. HashLink special-cases these
            // opcodes for the same reason — jit.c:1845 tests JNParity and
            // hand-sets the flags after COMISD.
            Opcode::JNotLt { a, b, offset } => {
                if !self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::SLt) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JNotGte { a, b, offset } => {
                if !self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::SGte) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JEq { a, b, offset } => {
                if self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::Eq) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JNotEq { a, b, offset } => {
                if self.compare_regs(bytecode, func_idx, a.0, b.0, CmpOp::NotEq) {
                    return Ok(StepResult::Jump(*offset));
                }
            }
            Opcode::JAlways { offset } => {
                return Ok(StepResult::Jump(*offset));
            }

            // ===== Control Flow =====
            Opcode::Ret { ret } => {
                let val = frame.registers.get(ret.0);
                return Ok(StepResult::Return(val));
            }
            Opcode::Switch { reg, offsets, end } => {
                let val = frame.registers.get(reg.0);
                let index = val.as_i32();
                if index >= 0 && (index as usize) < offsets.len() {
                    return Ok(StepResult::Jump(offsets[index as usize]));
                } else {
                    // Out-of-range switch values fall through to the default arm,
                    // which is encoded as the next instruction in HL bytecode.
                    let _ = end;
                    return Ok(StepResult::Continue);
                }
            }
            Opcode::Label => {
                // No-op marker
            }
            Opcode::Nop => {}
            Opcode::Assert => {
                // Upstream OAssert is hl_assert(): hl_error("assert") — a
                // CATCHABLE exception, and the unit suite executes it
                // deliberately. A hard interpreter error killed the whole
                // suite at the first assert-testing case (Issue3702).
                let stack = self.capture_call_stack(bytecode);
                return Err(anyhow::Error::new(HLExceptionPropagation {
                    value: self.internal_exception_value("assert"),
                    message: Some("assert".to_string()),
                    stack,
                }));
            }

            // ===== Type Operations =====
            Opcode::Type { dst, ty } => {
                // Store C-level hl_type pointer for native interop
                let c_type_ptr = self.c_type_factory.get(ty.0);
                frame
                    .registers
                    .set(dst.0, NanBoxedValue::from_ptr(c_type_ptr as usize));
            }
            Opcode::GetType { dst, src } => {
                // GetType returns the RUNTIME hl_type* of the value.
                // For reference types (HDYN, HOBJ, HSTRUCT, etc.) the hl_type*
                // is stored in the first 8 bytes of the pointed-to object.
                // For primitives, return the static C type pointer.
                let type_ref = &func.regs[src.0 as usize];
                let src_kind = bytecode.types[type_ref.0].kind;
                let val = frame.registers.get(src.0);

                let type_ptr: usize = if val.is_null() || val.is_void() {
                    // hl_typeof(NULL) is &hlt_void regardless of the
                    // register's declared type (normally HDYN here).  Using
                    // the static Dynamic type makes Type.typeof(null) fall
                    // through to TUnknown instead of TNull.
                    let void_idx = bytecode
                        .types
                        .iter()
                        .position(|t| t.kind == hl::hl_type_kind_HVOID)
                        .unwrap_or(type_ref.0);
                    self.c_type_factory.get(void_idx) as usize
                } else if val.is_ptr()
                    && !val.is_null()
                    && Self::is_derefable_dynamic(val.as_ptr() as *const hl::vdynamic)
                {
                    match src_kind {
                        hl::hl_type_kind_HDYN
                        | hl::hl_type_kind_HOBJ
                        | hl::hl_type_kind_HSTRUCT
                        | hl::hl_type_kind_HVIRTUAL
                        | hl::hl_type_kind_HENUM
                        | hl::hl_type_kind_HDYNOBJ
                        | hl::hl_type_kind_HNULL => {
                            // First 8 bytes of object is the hl_type*
                            unsafe { *(val.as_ptr() as *const usize) }
                        }
                        _ => self.c_type_factory.get(type_ref.0) as usize,
                    }
                } else {
                    self.c_type_factory.get(type_ref.0) as usize
                };

                frame
                    .registers
                    .set(dst.0, NanBoxedValue::from_ptr(type_ptr));
            }
            Opcode::GetTID { dst, src } => {
                // GetTID returns the kind field of the hl_type* in src.
                // src should hold an hl_type* (result of GetType).
                // hl_type.kind is the C enum at offset 0 — read it through the
                // bindgen alias, whose width is the platform's enum width.
                let val = frame.registers.get(src.0);
                let kind = if val.is_ptr() && !val.is_null() && val.as_ptr() != 0 {
                    unsafe { *(val.as_ptr() as *const hl::hl_type_kind) as i32 }
                } else {
                    // Fallback to static type kind
                    let type_ref = &func.regs[src.0 as usize];
                    bytecode.types[type_ref.0].kind as i32
                };
                frame.registers.set(dst.0, NanBoxedValue::from_i32(kind));
            }

            // ===== Casting =====
            Opcode::ToDyn { dst, src } => {
                return self.op_to_dyn(bytecode, func, func_idx, dst.0, src.0);
            }
            Opcode::ToSFloat { dst, src } => {
                let val = frame.registers.get(src.0);
                let f = if val.is_i32() {
                    val.as_i32() as f64
                } else if val.is_i64() {
                    val.as_i64_lossy() as f64
                } else {
                    val.as_f64()
                };
                frame.registers.set(
                    dst.0,
                    narrow_to_reg(bytecode, func, dst.0, NanBoxedValue::from_f64(f)),
                );
            }
            Opcode::ToUFloat { dst, src } => {
                let val = frame.registers.get(src.0);
                let f = if val.is_i32() {
                    (val.as_i32() as u32) as f64
                } else if val.is_i64() {
                    (val.as_i64_lossy() as u64) as f64
                } else {
                    val.as_f64()
                };
                frame.registers.set(
                    dst.0,
                    narrow_to_reg(bytecode, func, dst.0, NanBoxedValue::from_f64(f)),
                );
            }
            Opcode::ToInt { dst, src } => {
                // OToInt converts to the DESTINATION register's int width.
                // haxe.Int64 lowers i32->i64 through this opcode; boxing the
                // result as i32 regardless made every Int64 widen produce a
                // 32-bit value (unit suite Issue4842: And saw I32 where the
                // mask field was I64).
                let val = frame.registers.get(src.0);
                let dst_kind = bytecode.types[func.regs[dst.0 as usize].0].kind;
                let out = if dst_kind == hl::hl_type_kind_HI64 {
                    let i = if val.is_f64() {
                        val.as_f64() as i64
                    } else if val.is_i32() {
                        val.as_i32() as i64
                    } else {
                        val.as_i64_lossy()
                    };
                    NanBoxedValue::from_i64(i)
                } else {
                    let i = if val.is_f64() {
                        val.as_f64() as i32
                    } else if val.is_i32() {
                        val.as_i32()
                    } else {
                        val.as_i64_lossy() as i32
                    };
                    NanBoxedValue::from_i32(i)
                };
                frame.registers.set(dst.0, out);
            }
            Opcode::SafeCast { dst, src } => {
                return self.op_safe_cast(bytecode, func, func_idx, dst.0, src.0);
            }
            Opcode::UnsafeCast { dst, src } => {
                let val = frame.registers.get(src.0);
                frame.registers.set(dst.0, val);
            }
            Opcode::ToVirtual { dst, src } => {
                return self.op_to_virtual(func, dst.0, src.0);
            }

            // ===== Object Creation =====
            Opcode::New { dst } => {
                return self.op_new(bytecode, func, func_idx, dst.0);
            }

            // ===== Array Operations =====
            Opcode::GetArray { dst, array, index } => {
                return self.op_get_array(bytecode, func, func_idx, dst.0, array.0, index.0);
            }
            Opcode::SetArray { array, index, src } => {
                return self.op_set_array(bytecode, func, func_idx, array.0, index.0, src.0);
            }
            Opcode::ArraySize { dst, array } => {
                // Read array size: varray layout has size (i32) at offset 16.
                // Only read if the register static type is HARRAY and value is non-null.
                let arr_type_kind = bytecode.types[func.regs[array.0 as usize].0].kind;
                let arr_val = frame.registers.get(array.0);
                let size = if arr_type_kind == hl::hl_type_kind_HARRAY
                    && !arr_val.is_null()
                    && !arr_val.is_void()
                {
                    let arr_ptr = arr_val.as_ptr() as *const u8;
                    // varray: t@0, at@8, size@16 (i32)
                    unsafe { *(arr_ptr.add(16) as *const i32) }
                } else {
                    0i32
                };
                frame.registers.set(dst.0, NanBoxedValue::from_i32(size));
            }

            // ===== Memory Access =====
            // bytes = base pointer, index = byte offset
            Opcode::GetI8 { dst, bytes, index } => {
                let base = frame.registers.get(bytes.0);
                let idx = frame.registers.get(index.0).as_i32();
                let val = if base.is_null() || base.is_void() || idx < 0 {
                    NanBoxedValue::from_i32(0)
                } else {
                    let addr = (base.as_ptr() as *const u8).wrapping_add(idx as usize);
                    NanBoxedValue::from_i32(unsafe { *addr as i32 })
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, val));
            }
            Opcode::GetI16 { dst, bytes, index } => {
                let base = frame.registers.get(bytes.0);
                let idx = frame.registers.get(index.0).as_i32();
                let val = if base.is_null() || base.is_void() || idx < 0 {
                    NanBoxedValue::from_i32(0)
                } else {
                    let addr = (base.as_ptr() as *const u8).wrapping_add(idx as usize);
                    NanBoxedValue::from_i32(unsafe {
                        std::ptr::read_unaligned(addr as *const u16) as i32
                    })
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, val));
            }
            Opcode::GetMem { dst, bytes, index } => {
                let base = frame.registers.get(bytes.0);
                let idx = frame.registers.get(index.0).as_i32();
                let dst_kind = bytecode.types[func.regs[dst.0 as usize].0].kind;
                let val = if base.is_null() || base.is_void() || idx < 0 {
                    NanBoxedValue::from_i32(0)
                } else {
                    let addr = (base.as_ptr() as *const u8).wrapping_add(idx as usize);
                    Self::read_value_from_ptr(addr, dst_kind)
                };
                frame.registers.set(dst.0, val);
            }
            Opcode::SetI8 { bytes, index, src } => {
                let base = frame.registers.get(bytes.0);
                let idx = frame.registers.get(index.0).as_i32();
                let src_val = frame.registers.get(src.0);
                if !base.is_null() && !base.is_void() && idx >= 0 {
                    let addr = (base.as_ptr() as *mut u8).wrapping_add(idx as usize);
                    unsafe { *addr = src_val.as_i32() as u8 };
                }
            }
            Opcode::SetI16 { bytes, index, src } => {
                let base = frame.registers.get(bytes.0);
                let idx = frame.registers.get(index.0).as_i32();
                let src_val = frame.registers.get(src.0);
                if !base.is_null() && !base.is_void() && idx >= 0 {
                    let addr = (base.as_ptr() as *mut u8).wrapping_add(idx as usize);
                    unsafe { std::ptr::write_unaligned(addr as *mut u16, src_val.as_i32() as u16) };
                }
            }
            Opcode::SetMem { bytes, index, src } => {
                let base = frame.registers.get(bytes.0);
                let idx = frame.registers.get(index.0).as_i32();
                let src_val = frame.registers.get(src.0);
                let src_kind = bytecode.types[func.regs[src.0 as usize].0].kind;
                if !base.is_null() && !base.is_void() && idx >= 0 {
                    let addr = (base.as_ptr() as *mut u8).wrapping_add(idx as usize);
                    // Crash guard: check if address is accessible
                    if (addr as usize) < 0x1000 {
                        eprintln!(
                            "[CRASH GUARD] SetMem bad addr={:p} base={:?} idx={} in {} pc={}",
                            addr,
                            base,
                            idx,
                            func.name(),
                            0
                        );
                    } else {
                        Self::write_value_to_ptr(addr, src_val, src_kind);
                    }
                }
            }

            // ===== References =====
            Opcode::Ref { dst, src } => {
                // Store a pointer DIRECTLY to the src register's NanBoxedValue storage.
                //
                // HashLink semantics: native code writes through the ref pointer and the
                // source register is updated in-place (no Unref needed by bytecode).
                //
                // This works because NanBoxedValue is 8 bytes and, on little-endian,
                // the i32 payload occupies the low 4 bytes. A native c_int write of N
                // lands in bytes 0-3 → `reg.as_i32()` returns N immediately after return.
                //
                // The pointer is stable for the duration of the native call: pushing new
                // frames may move Vec<InterpreterFrame> but the inner Vec<NanBoxedValue>
                // data (separate heap allocation) does not move.
                let slot = frame.registers.slot_ptr(src.0) as usize;
                let ref_ptr = NanBoxedValue::from_ptr(slot);
                frame.registers.set(dst.0, ref_ptr);
            }
            Opcode::Unref { dst, src } => {
                // Dereference a Ref pointer to read back the value.
                let ptr_val = frame.registers.get(src.0);
                let ptr = ptr_val.as_ptr() as *const i64;
                if (ptr as usize) != 0 && (ptr as usize) < 0x10000 {
                    return Err(anyhow!(
                        "Unref of non-pointer {:#x} (raw {:#018x}) at pc {} in {} (src reg={})",
                        ptr as usize,
                        ptr_val.raw_bits(),
                        frame.pc,
                        func.name(),
                        src.0
                    ));
                }
                let in_regs = !ptr.is_null() && self.ref_targets_register(ptr as usize);
                let frame = self.stack.last_mut().unwrap();
                if !ptr.is_null() && !in_regs {
                    // Raw HL memory, read at the width HL gives the kind.
                    let src_kind =
                        ref_target_kind(bytecode, &bytecode.types[func.regs[src.0 as usize].0]);
                    let result = unsafe { read_raw_kind(ptr as *const u8, src_kind) };
                    frame
                        .registers
                        .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
                } else if !ptr.is_null() {
                    let val = unsafe { *ptr };
                    let dst_kind = bytecode.types[func.regs[dst.0 as usize].0].kind;
                    let result = match dst_kind {
                        hl::hl_type_kind_HI32 | hl::hl_type_kind_HUI8 | hl::hl_type_kind_HUI16 => {
                            NanBoxedValue::from_i32(val as i32)
                        }
                        hl::hl_type_kind_HF64 | hl::hl_type_kind_HF32 => {
                            NanBoxedValue::from_f64(f64::from_bits(val as u64))
                        }
                        // Read low 32 bits: native writes a c_int (0/1) at byte offset 0.
                        // Must NOT check the full i64 because NAN_TAG bits are always nonzero.
                        hl::hl_type_kind_HBOOL => NanBoxedValue::from_bool((val as i32) != 0),
                        // The slot's own box when it still is one (an I64, a
                        // null); a raw pointer a native wrote otherwise.
                        _ => match NanBoxedValue::from_raw_bits(val as u64) {
                            b if b.is_boxed() => b,
                            _ => NanBoxedValue::from_ptr(val as usize),
                        },
                    };
                    frame
                        .registers
                        .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
                } else {
                    frame.registers.set(dst.0, NanBoxedValue::null());
                }
            }
            Opcode::Setref { dst, value } => {
                // Write through a Ref pointer: *dst = value.
                // The pointer is the address of another register's NanBoxedValue storage.
                // Write the full NanBoxedValue so the tag bits are preserved.
                let ptr_val = frame.registers.get(dst.0);
                let ptr = ptr_val.as_ptr() as *mut NanBoxedValue;
                let in_regs = !ptr.is_null() && self.ref_targets_register(ptr as usize);
                let frame = self.stack.last_mut().unwrap();
                if !ptr.is_null() && !in_regs {
                    // Raw HL memory, written at the width HL gives the kind.
                    let kind =
                        ref_target_kind(bytecode, &bytecode.types[func.regs[dst.0 as usize].0]);
                    let val = frame.registers.get(value.0);
                    unsafe { write_raw_kind(ptr as *mut u8, kind, val) };
                } else if !ptr.is_null() {
                    let val = frame.registers.get(value.0);
                    unsafe { *ptr = val };
                }
            }

            // ===== Enums =====
            Opcode::MakeEnum {
                dst,
                construct,
                args,
            } => {
                let type_idx = func.regs[dst.0 as usize].0;
                let c_type_ptr = self.c_type_factory.get(type_idx);
                let fn_alloc_enum = self.fn_alloc_enum;
                let val = Self::alloc_enum_value(fn_alloc_enum, c_type_ptr, construct.0 as i32);
                if !val.is_null() {
                    // Write each argument at its construct offset
                    unsafe {
                        let tenum = (*c_type_ptr).__bindgen_anon_1.tenum;
                        let c = &*(*tenum).constructs.add(construct.0);
                        let base = val;
                        for (i, arg_reg) in args.iter().enumerate() {
                            if i >= c.nparams as usize {
                                break;
                            }
                            let offset = *c.offsets.add(i) as usize;
                            let arg_val = frame.registers.get(arg_reg.0);
                            let param_kind = (*(*c.params.add(i))).kind;
                            Self::write_value_to_ptr(base.add(offset), arg_val, param_kind);
                        }
                    }
                }
                frame.registers.set(
                    dst.0,
                    if val.is_null() {
                        NanBoxedValue::null()
                    } else {
                        NanBoxedValue::from_ptr(val as usize)
                    },
                );
            }
            Opcode::EnumAlloc { dst, construct } => {
                let type_idx = func.regs[dst.0 as usize].0;
                let c_type_ptr = self.c_type_factory.get(type_idx);
                let fn_alloc_enum = self.fn_alloc_enum;
                let val = Self::alloc_enum_value(fn_alloc_enum, c_type_ptr, construct.0 as i32);
                frame.registers.set(
                    dst.0,
                    if val.is_null() {
                        NanBoxedValue::null()
                    } else {
                        NanBoxedValue::from_ptr(val as usize)
                    },
                );
            }
            Opcode::EnumIndex { dst, value } => {
                let val = frame.registers.get(value.0);
                let index = if val.is_null() || val.is_void() {
                    0i32
                } else {
                    // venum layout: t@0 (8 bytes), index@8 (i32)
                    unsafe { *(val.as_ptr() as *const u8).add(8).cast::<i32>() }
                };
                frame.registers.set(dst.0, NanBoxedValue::from_i32(index));
            }
            Opcode::EnumField {
                dst,
                value,
                construct,
                field,
            } => {
                let val = frame.registers.get(value.0);
                let type_idx = func.regs[value.0 as usize].0;
                let c_type_ptr = self.c_type_factory.get(type_idx);
                let result = if val.is_null() || val.is_void() || c_type_ptr.is_null() {
                    NanBoxedValue::null()
                } else {
                    unsafe {
                        let tenum = (*c_type_ptr).__bindgen_anon_1.tenum;
                        if tenum.is_null() || construct.0 >= (*tenum).nconstructs as usize {
                            NanBoxedValue::null()
                        } else {
                            let c = &*(*tenum).constructs.add(construct.0);
                            if field.0 >= c.nparams as usize {
                                NanBoxedValue::null()
                            } else {
                                let offset = *c.offsets.add(field.0) as usize;
                                let param_kind = (*(*c.params.add(field.0))).kind;
                                let base = val.as_ptr() as *const u8;
                                Self::read_value_from_ptr(base.add(offset), param_kind)
                            }
                        }
                    }
                };
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::SetEnumField { value, field, src } => {
                let val = frame.registers.get(value.0);
                let src_val = frame.registers.get(src.0);
                let type_idx = func.regs[value.0 as usize].0;
                let c_type_ptr = self.c_type_factory.get(type_idx);
                if !val.is_null() && !val.is_void() && !c_type_ptr.is_null() {
                    unsafe {
                        let tenum = (*c_type_ptr).__bindgen_anon_1.tenum;
                        if !tenum.is_null() {
                            // Get construct index from the actual venum value
                            let construct_idx =
                                *(val.as_ptr() as *const u8).add(8).cast::<i32>() as usize;
                            if construct_idx < (*tenum).nconstructs as usize {
                                let c = &*(*tenum).constructs.add(construct_idx);
                                if field.0 < c.nparams as usize {
                                    let offset = *c.offsets.add(field.0) as usize;
                                    let param_kind = (*(*c.params.add(field.0))).kind;
                                    let base = val.as_ptr() as *mut u8;
                                    Self::write_value_to_ptr(base.add(offset), src_val, param_kind);
                                }
                            }
                        }
                    }
                }
            }

            // ===== Exception Handling =====
            Opcode::Trap { exc, offset } => {
                let target_pc = (frame.pc as i64 + 1 + *offset as i64) as usize;
                frame.trap_stack.push((target_pc, exc.0));
            }
            // The operand is Haxe's `OEndTrap of bool` — a flag, not a
            // register, which is why the JIT ignores it too. Clearing
            // `registers[exc]` nulled whichever local happened to live in r0
            // or r1, so a `try` that assigned and then exited normally lost
            // the assignment.
            Opcode::EndTrap { exc: _ } => {
                frame.trap_stack.pop();
            }
            Opcode::Throw { exc } => {
                let val = frame.registers.get(exc.0);
                if let Some((target_pc, exc_reg)) = frame.trap_stack.pop() {
                    frame.registers.set(exc_reg, val);
                    return Ok(StepResult::JumpAbs(target_pc));
                } else {
                    let mut exc = self.format_hl_exception(val);
                    exc.stack = self.capture_call_stack(bytecode);
                    return Err(anyhow::Error::new(exc));
                }
            }
            Opcode::Rethrow { exc } => {
                let val = frame.registers.get(exc.0);
                if let Some((target_pc, exc_reg)) = frame.trap_stack.pop() {
                    frame.registers.set(exc_reg, val);
                    return Ok(StepResult::JumpAbs(target_pc));
                } else {
                    let mut exc = self.format_hl_exception(val);
                    exc.stack = self.capture_call_stack(bytecode);
                    return Err(anyhow::Error::new(exc));
                }
            }
            Opcode::NullCheck { reg } => {
                let val = frame.registers.get(reg.0);
                if val.is_null() {
                    // Throw as an HL exception (like HashLink does) so it can
                    // be caught by a Trap in the call stack.
                    if env_flag!("ASH_TRACE_NULLACC") {
                        eprintln!("[nullacc] {} pc={} r{}", func.name(), frame.pc, reg.0);
                    }
                    let stack = self.capture_call_stack(bytecode);
                    return Err(anyhow::Error::new(HLExceptionPropagation {
                        value: self.internal_exception_value("Null access"),
                        message: Some("Null access".to_string()),
                        stack,
                    }));
                }
            }

            // ===== Misc =====
            Opcode::RefData { dst, src } => {
                let val = frame.registers.get(src.0);
                // ORefData is not an identity operation: HashLink defines it
                // as a pointer to the first element after the varray header.
                // Returning the array itself made atomic operations read and
                // overwrite `varray::t`; pointer atomics then treated an
                // hl_type* as the stored object and crashed.
                let data = val.as_ptr() + std::mem::size_of::<hl::varray>();
                frame.registers.set(dst.0, NanBoxedValue::from_ptr(data));
            }
            // The offset counts elements of the destination ref's parameter
            // type, as HashLink's `hl_type_size(dst->t->tparam)` does.
            Opcode::RefOffset { dst, reg, offset } => {
                let base = frame.registers.get(reg.0);
                let off = frame.registers.get(offset.0).as_i32() as isize;
                let stride = ref_elem_size(bytecode, &bytecode.types[func.regs[dst.0 as usize].0]);
                let result = NanBoxedValue::from_ptr(
                    (base.as_ptr() as isize + off * stride as isize) as usize,
                );
                frame
                    .registers
                    .set(dst.0, narrow_to_reg(bytecode, func, dst.0, result));
            }
            Opcode::Prefetch { .. } => {
                // No-op on interpreter
            }
            Opcode::Asm { .. } => {
                return Err(anyhow!(
                    "$asm machine code cannot run in the interpreter (function {})",
                    bytecode.functions[func_idx].name()
                ));
            }
            // IndirectCall: same as CallN in the interpreter (dispatch is always by findex)
            Opcode::IndirectCall { dst, fun, args } => {
                let arg_vals: Vec<NanBoxedValue> =
                    args.iter().map(|r| frame.registers.get(r.0)).collect();
                return Ok(StepResult::Call {
                    findex: fun.0,
                    args: arg_vals,
                    dst: dst.0,
                });
            }
        }

        Ok(StepResult::Continue)
    }

    fn execute_ssa_function(
        &mut self,
        bc: &DecodedBytecode,
        native_resolver: &NativeFunctionResolver,
        func_idx: usize,
        prep: &crate::ssa::Prepared,
        args: &[NanBoxedValue],
    ) -> Result<NanBoxedValue> {
        if self.stack.len() >= self.max_stack_depth {
            return Err(anyhow!("Stack overflow (depth {})", self.stack.len()));
        }

        let ir = prep.ir();
        let buf = self.reg_pool.pop().unwrap_or_default();
        let mut frame =
            InterpreterFrame::with_buffer(func_idx, ir.values.len() + ir.cells.len(), buf);
        frame.body = &prep.shim;
        frame.ssa_body = prep;

        // A pinned argument register never gets a `Param`: lowering emits those
        // only for registers it promoted to SSA. On the serialize path that is
        // harmless because a cell *is* its HL register and the caller already
        // bound it; here the cell is a frame slot of its own, so the binding has
        // to happen explicitly or an argument taken by `Ref` reads as void.
        for (ci, cell) in ir.cells.iter().enumerate() {
            if let Some(v) = args.get(cell.reg as usize) {
                frame.registers.set(prep.cell_base + ci as u32, *v);
            }
        }

        // A local of this activation, which outlives the frame: where the
        // frame sits on the native stack, for the trace to order it against
        // compiled frames.
        let native_mark = 0u8;
        frame.native_sp = std::ptr::addr_of!(native_mark) as usize;
        self.stack.push(frame);
        let published = self
            .stack
            .last()
            .is_some_and(|f| !f.registers.as_slice().is_empty());
        self.scan_roots_push_frame();

        let prev_findex = ash_core::profile::enter_interp(bc.functions[func_idx].findex as u32);
        let result = self.ssa_loop(bc, native_resolver, func_idx, prep, args);
        ash_core::profile::leave_interp(prev_findex);
        if let Some(f) = self.stack.pop()
            && self.reg_pool.len() < POOL_CAP
        {
            self.reg_pool.push(f.into_buffer());
        }
        self.scan_roots_pop_frame(published);
        result
    }

    fn int_binop(
        &mut self,
        func: &HLFunction,
        op: IntBinOp,
        dst: u32,
        a: u32,
        b: u32,
    ) -> Result<()> {
        let frame = self.stack.last_mut().unwrap();
        let va = frame.registers.get(a);
        let vb = frame.registers.get(b);
        let result = va.binary_int_op(vb, op).ok_or_else(|| {
            anyhow!(
                "{:?}: incompatible types {:?}, {:?} in {} at pc={} (dst=r{}, a=r{}, b=r{})",
                op,
                va,
                vb,
                func.name(),
                frame.pc,
                dst,
                a,
                b
            )
        })?;
        frame.registers.set(dst, result);
        Ok(())
    }

    /// Whether a word from a Dynamic-typed slot can be dereferenced as a
    /// `vdynamic`.
    ///
    /// Slots typed Dynamic do not always hold a box: an unboxed small value
    /// (a bool's 0x1, a raw enum index) arrives as a "pointer", and under
    /// Rust's UB checks dereferencing one is a misaligned-pointer ABORT —
    /// the whole VM dies where a C runtime would have read garbage. A real
    /// box is word-aligned and above the first page.
    #[inline]
    /// A closure's bound value as the callee's first argument. A closure bound
    /// to null (`hasValue` set, `value` null) still passes that null: the
    /// callee's parameters begin with the bound one.
    fn bound_arg(value: *mut c_void) -> NanBoxedValue {
        if value.is_null() {
            NanBoxedValue::null()
        } else {
            NanBoxedValue::from_ptr(value as usize)
        }
    }

    fn is_derefable_dynamic(d: *const hl::vdynamic) -> bool {
        let addr = d as usize;
        addr >= 0x10000 && addr.is_multiple_of(std::mem::align_of::<usize>())
    }

    unsafe fn unbox_dynamic_to_kind(
        d: *mut hl::vdynamic,
        dst_kind: hl::hl_type_kind,
    ) -> Option<NanBoxedValue> {
        unsafe {
            if !Self::is_derefable_dynamic(d) {
                return None;
            }
            if d.is_null() || !Self::is_derefable_dynamic((*d).t.cast()) {
                return None;
            }
            let sk = (*(*d).t).kind;
            let as_i64 = match sk {
                hl::hl_type_kind_HI32 => Some((*d).v.i as i64),
                hl::hl_type_kind_HUI8 => Some((*d).v.ui8 as i64),
                hl::hl_type_kind_HUI16 => Some((*d).v.ui16 as i64),
                hl::hl_type_kind_HI64 => Some((*d).v.i64_),
                hl::hl_type_kind_HF32 => Some((*d).v.f as i64),
                hl::hl_type_kind_HF64 => Some((*d).v.d as i64),
                hl::hl_type_kind_HBOOL => Some(if (*d).v.b { 1 } else { 0 }),
                _ => None,
            };
            let as_f64 = match sk {
                hl::hl_type_kind_HI32 => Some((*d).v.i as f64),
                hl::hl_type_kind_HUI8 => Some((*d).v.ui8 as f64),
                hl::hl_type_kind_HUI16 => Some((*d).v.ui16 as f64),
                hl::hl_type_kind_HI64 => Some((*d).v.i64_ as f64),
                hl::hl_type_kind_HF32 => Some((*d).v.f as f64),
                hl::hl_type_kind_HF64 => Some((*d).v.d),
                hl::hl_type_kind_HBOOL => Some(if (*d).v.b { 1.0 } else { 0.0 }),
                _ => None,
            };
            match dst_kind {
                hl::hl_type_kind_HI32 => as_i64.map(|v| NanBoxedValue::from_i32(v as i32)),
                hl::hl_type_kind_HUI8 => as_i64.map(|v| NanBoxedValue::from_i32((v as u8) as i32)),
                hl::hl_type_kind_HUI16 => {
                    as_i64.map(|v| NanBoxedValue::from_i32((v as u16) as i32))
                }
                hl::hl_type_kind_HI64 => as_i64.map(NanBoxedValue::from_i64),
                hl::hl_type_kind_HF32 | hl::hl_type_kind_HF64 => {
                    as_f64.map(NanBoxedValue::from_f64)
                }
                hl::hl_type_kind_HBOOL => as_i64.map(|v| NanBoxedValue::from_bool(v != 0)),
                hl::hl_type_kind_HBYTES => {
                    if sk == hl::hl_type_kind_HBYTES {
                        Some(NanBoxedValue::from_bytes_ptr((*d).v.bytes as usize))
                    } else {
                        None
                    }
                }
                _ => None,
            }
        }
    }

    /// findex -> "Class.method", built once from the type tables.
    ///
    /// A function does not carry its own name: `HLFunction::field_name` is set
    /// only in the cases the reader can attribute directly, so most functions
    /// render as `Fun_<findex>` and a stack trace naming five of those is
    /// barely a trace at all. The names live on the TYPES — every `obj` lists
    /// its protos (method name + findex) and its bindings (field index +
    /// findex) — so one pass over the type table recovers them.
    ///
    /// Built lazily and only when something needs to print a trace, so a run
    /// that never faults never pays for it.
    /// findex -> "Class.method", built once per bytecode image.
    ///
    /// This is a pure function of the image, and building it walks every type,
    /// every proto and every binding, allocating a String for each. Rebuilding
    /// it per call made throwing an exception cost O(program): a game throws
    /// while loading a level, and the loading screen sat in this function
    /// through thousands of rebuilds. A trace is only ever read once, and only
    /// if it escapes -- the table has no business being rebuilt to produce it.
    fn function_name_table(&self, bytecode: &DecodedBytecode) -> NameTable {
        thread_local! {
            static CACHE: NameTableCache = const { RefCell::new(None) };
        }
        let key = bytecode as *const DecodedBytecode as usize;
        if let Some(hit) = CACHE.with(|c| {
            c.borrow()
                .as_ref()
                .and_then(|(k, t)| (*k == key).then(|| Rc::clone(t)))
        }) {
            return hit;
        }
        let table = Rc::new(self.build_function_name_table(bytecode));
        CACHE.with(|c| *c.borrow_mut() = Some((key, Rc::clone(&table))));
        table
    }

    fn build_function_name_table(&self, bytecode: &DecodedBytecode) -> HashMap<usize, String> {
        bytecode.method_names()
    }
}

/// Set once the program's entrypoint has returned, so the broker stops
/// starting promotions whose result nothing can call any more.
static RETIER_ABANDON: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Whether speculative re-tier work should give up now.
#[cfg(feature = "llvm")]
pub(crate) fn retier_abandoned() -> bool {
    RETIER_ABANDON.load(std::sync::atomic::Ordering::Relaxed)
}

/// Stop the broker taking on new promotions. Called once the entrypoint has
/// returned; `compile_with_llvm` checks it while holding the module lock, so
/// an already-queued promotion drops out at lock-handoff speed rather than
/// running a compile for a program that has finished.
pub fn retier_abandon() {
    RETIER_ABANDON.store(true, std::sync::atomic::Ordering::Relaxed);
}

#[cfg(test)]
mod stub_bridge_tests {
    use super::*;
    use ash_core::native_lib::init_std_library;

    /// The stub bridge must never report a failure by returning a value:
    /// compiled code consumes that word as the callee's declared return type,
    /// so a `0` becomes a null pointer it dereferences immediately.
    ///
    /// This drives the exact failure the crash report came from — an
    /// interpreter-internal "Null access" with no throwable `vdynamic` — and
    /// asserts it arrives at an armed native trap as a real HL exception
    /// value, which is what lets the Haxe-side `catch` see it.
    #[test]
    fn interpreter_internal_failure_raises_into_the_trap_chain() {
        init_std_library().expect("std library");
        let resolver = NativeFunctionResolver::new();

        let setup = resolver
            .resolve_function("std", "hlp_setup_trap_jit")
            .expect("hlp_setup_trap_jit");
        let remove = resolver
            .resolve_function("std", "hlp_remove_trap_jit")
            .expect("hlp_remove_trap_jit");
        let get_exc = resolver
            .resolve_function("std", "hlp_get_exc_value")
            .expect("hlp_get_exc_value");
        let clear_exc = resolver
            .resolve_function("std", "hlp_clear_exc_value")
            .expect("hlp_clear_exc_value");

        unsafe {
            let jumped = run_with_hl_trap(setup, remove, || {
                // No HL value on this error, exactly like a `NullCheck`
                // failure raised while the bridge re-enters the interpreter.
                let err = anyhow::Error::new(HLExceptionPropagation {
                    value: NanBoxedValue::null(),
                    message: Some("Null access".to_string()),
                    // No frames: the bridge raises before any interpreter
                    // frame exists to capture.
                    stack: Vec::new(),
                });
                HLInterpreter::raise_stub_bridge_failure(&resolver, 698, err);
            });
            assert_eq!(jumped, 1, "stub bridge failure did not longjmp");

            // Reached only via longjmp out of the raise.
            type FnGetExc = unsafe extern "C" fn() -> *mut hl::vdynamic;
            let exc = std::mem::transmute::<*mut c_void, FnGetExc>(get_exc)();
            assert!(
                !exc.is_null(),
                "raise produced no exception value — the trap chain saw nothing to catch"
            );

            // `hl_error`-shaped value: a bytes dynamic carrying the message.
            let msg_ptr = (*exc).v.bytes as *const u16;
            assert!(!msg_ptr.is_null(), "exception carries no message");
            let mut units = Vec::new();
            let mut i = 0isize;
            while *msg_ptr.offset(i) != 0 && i < 512 {
                units.push(*msg_ptr.offset(i));
                i += 1;
            }
            let msg = String::from_utf16_lossy(&units);
            assert!(
                msg.contains("Null access"),
                "unexpected exception message: {msg}"
            );

            type FnClearExc = unsafe extern "C" fn();
            std::mem::transmute::<*mut c_void, FnClearExc>(clear_exc)();
        }
    }
}
