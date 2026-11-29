//! Capturing and symbolicating the call stack.
//!
//! Exception traces have to name frames from three worlds at once: the
//! interpreter's own frame stack, functions the tiers compiled, and native
//! images reached through an HDLL. A child module of `interpreter` so it
//! reaches `HLInterpreter`'s private fields without widening them.

use anyhow::Result;
use std::cell::RefCell;
use std::collections::HashMap;
use std::ffi::c_void;
use std::sync::Arc;

use ash_core::bytecode::DecodedBytecode;
use ash_core::hl_bindings as hl;
use ash_core::types::HLFunction;

use crate::values::NanBoxedValue;

use super::{HLInterpreter, func_of};

/// One symbolicated frame, with its pieces kept apart.
///
/// The flat `Name(file:line)` label is what a terminal trace prints, but a
/// renderer that wants to show the source line needs the file and the line
/// as themselves. Formatting first and parsing back is how that goes wrong,
/// so the label is `Display` over the parts rather than the stored form.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TraceFrame {
    pub symbol: Arc<str>,
    pub file: Option<Arc<str>>,
    pub line: i32,
}

/// One frame of the live stack, before it is named.
///
/// `interpreted` picks the debug table to resolve `pc` against: an AIR shim
/// renumbers opcodes, so a walker frame must resolve against the body that
/// actually ran, while a compiled frame reports its function's entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct TraceSite {
    pub function_index: usize,
    pub pc: usize,
    pub interpreted: bool,
    /// The exact `(file, line)` the tier recorded for this frame's address.
    /// Set only for a compiled frame whose tier kept a source map.
    pub position: Option<(i32, i32)>,
}

/// A compiled frame the native walk found.
#[derive(Debug, Clone, Copy)]
pub(super) struct CompiledSite {
    pub function_index: usize,
    /// The `(file, line)` the tier recorded for the frame's address, when it
    /// kept a source map.
    pub position: Option<(i32, i32)>,
    /// An address inside the frame, for ordering against interpreter frames
    /// on the same stack; zero when the walk had only return addresses.
    pub addr: usize,
}

impl std::fmt::Display for TraceFrame {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.file {
            Some(file) => write!(f, "{}({}:{})", self.symbol, file, self.line),
            None => write!(f, "{}", self.symbol),
        }
    }
}

impl HLInterpreter {
    pub(super) fn capture_call_stack(&self, bytecode: &DecodedBytecode) -> Vec<Arc<TraceFrame>> {
        self.frames_for_sites(bytecode, &self.trace_sites(std::ptr::null()))
    }

    /// Name `sites`, which may have been walked earlier.
    ///
    /// A throw out of compiled code is captured where it is raised and read
    /// back after the longjmp, so the two are separate steps.
    pub(super) fn frames_for_sites(
        &self,
        bytecode: &DecodedBytecode,
        sites: &[TraceSite],
    ) -> Vec<Arc<TraceFrame>> {
        let bc = self.reloaded_bytecode.unwrap_or(bytecode);
        let names = self.function_name_table(bc);
        // Same reasoning as the UTF-16 symbols this module interns for the
        // native side: a frame's label is a pure function of its findex and
        // source position, a throw renders every frame on the stack, and
        // a game throws continuously while loading. Rendering them afresh put
        // `format!` at 96% of this function's time in a sampled freeze.
        // Keyed per bytecode, matching `function_name_table`, so a hot reload
        // does not serve labels built against the old program.
        /// Interned frame labels for one bytecode, keyed by
        /// `(findex, file, line)`.
        type FrameLabels = RefCell<Option<(usize, HashMap<(usize, i32, i32), Arc<TraceFrame>>)>>;
        thread_local! {
            static FRAMES: FrameLabels = const { RefCell::new(None) };
        }
        let bc_key = bc as *const DecodedBytecode as usize;
        FRAMES.with(|cell| {
            let mut slot = cell.borrow_mut();
            if !matches!(slot.as_ref(), Some((k, _)) if *k == bc_key) {
                *slot = Some((bc_key, HashMap::new()));
            }
            let cache = &mut slot.as_mut().expect("just populated").1;
            sites
                .iter()
                .map(|site| {
                    let function_index = site.function_index;
                    // Never drop a frame: a trace that silently omits the
                    // frames it could not name is worse than one that admits
                    // them, since the gap is invisible and the caller looks
                    // like the callee.
                    let Some(func) = bc.functions.get(function_index) else {
                        return Arc::new(TraceFrame {
                            symbol: Arc::from(
                                format!("<unresolved findex {function_index}>").as_str(),
                            ),
                            file: None,
                            line: 0,
                        });
                    };
                    let key = self.site_key(bc, site).unwrap_or((function_index, -1, 0));
                    Arc::clone(cache.entry(key).or_insert_with(|| {
                        let (findex, file_idx, line) = key;
                        let name = names.get(&findex).cloned().unwrap_or_else(|| func.name());
                        Arc::new(TraceFrame {
                            symbol: Arc::from(name.as_str()),
                            // No debug info (a release build): the name alone
                            // still says which function, which beats nothing.
                            file: usize::try_from(file_idx)
                                .ok()
                                .and_then(|i| bc.debug_files.get(i))
                                .map(|file| Arc::from(file.as_str())),
                            line,
                        })
                    }))
                })
                .collect()
        })
    }

    /// Every frame on the live stack, innermost first.
    ///
    /// All three sources, in the order Haxe expects. Reading only
    /// `self.stack` is why `--mode jit` reported an uncaught exception with
    /// no frames at all: nothing runs on the interpreter there, so the list
    /// was always empty and the renderer had nothing to anchor on.
    ///
    /// Compiled frames come from a native walk and carry no pc of their own,
    /// so they report their function's entry unless the tier recorded
    /// positions, in which case one native frame may expand to the inlined
    /// callees it holds. Interpreter frames carry the pc they are stopped at.
    pub(super) fn trace_sites(&self, frame_hint: *const usize) -> Vec<TraceSite> {
        // A recursive chain repeats one function; the walks above answer per
        // native frame, so collapsing adjacent repeats is what keeps a
        // compiled frame and its bridge caller from being listed twice.
        fn push(
            sites: &mut Vec<TraceSite>,
            function_index: usize,
            pc: usize,
            interpreted: bool,
            position: Option<(i32, i32)>,
        ) {
            if sites.last().map(|s| s.function_index) == Some(function_index) {
                return;
            }
            sites.push(TraceSite {
                function_index,
                pc,
                interpreted,
                position,
            });
        }
        let mut sites: Vec<TraceSite> = Vec::new();
        let compiled = self.compiled_stack_functions(frame_hint);
        // An interpreter frame, expanded: a walker frame stopped inside
        // inlined code is the callee's frame at its own line, then the call
        // that reached it, out to the function the body belongs to -- the
        // frames the stack would hold had nothing been inlined.
        let interp_frame = |sites: &mut Vec<TraceSite>, frame: &crate::frame::InterpreterFrame| {
            let mut visit = |findex: u32, file: i32, line: i32| {
                if let Some(function_index) = func_of(&self.targets, findex as usize) {
                    push(sites, function_index, frame.pc, true, Some((file, line)));
                }
            };
            let named = if !frame.ssa_body.is_null() {
                // The active call owns this body even after cache retirement
                // or reload. Looking up by function index can name new code.
                unsafe { &*frame.ssa_body }.frames_at(frame.pc, &mut visit)
            } else {
                self.air.frames_at(frame.function_index, frame.pc, &mut visit)
            };
            if !named {
                push(sites, frame.function_index, frame.pc, true, None);
            }
        };

        // Compiled and interpreted activations interleave -- the interpreter
        // calls compiled code, compiled code reaches an interpreted callee
        // through the stub bridge -- and the stack grows down, so when every
        // frame knows where it sits the two sources merge by address, inner
        // first. Without addresses the compiled frames come first, then the
        // bridge callers, then the interpreter's, which is right only while
        // nothing interleaves.
        let addressed = !compiled.is_empty()
            && compiled.iter().all(|c| c.addr != 0)
            && self.stack.iter().all(|f| f.native_sp != 0);
        if addressed {
            let mut ci = compiled.iter().peekable();
            let mut fi = self.stack.iter().rev().peekable();
            while sites.len() < Self::MAX_TRACE_FRAMES {
                match (ci.peek(), fi.peek()) {
                    (Some(c), Some(f)) if c.addr < f.native_sp => {
                        push(&mut sites, c.function_index, 0, false, c.position);
                        ci.next();
                    }
                    (Some(_), Some(f)) => {
                        interp_frame(&mut sites, f);
                        fi.next();
                    }
                    (Some(c), None) => {
                        push(&mut sites, c.function_index, 0, false, c.position);
                        ci.next();
                    }
                    (None, Some(f)) => {
                        interp_frame(&mut sites, f);
                        fi.next();
                    }
                    (None, None) => break,
                }
            }
            return sites;
        }

        for c in &compiled {
            push(&mut sites, c.function_index, 0, false, c.position);
        }
        for i in (0..self.jit_bridge_callers.len()).rev() {
            if sites.len() >= Self::MAX_TRACE_FRAMES {
                return sites;
            }
            push(&mut sites, self.jit_bridge_callers[i], 0, false, None);
        }
        for frame in self.stack.iter().rev() {
            if sites.len() >= Self::MAX_TRACE_FRAMES {
                return sites;
            }
            interp_frame(&mut sites, frame);
        }
        sites
    }

    /// The `(findex, file, line)` a frame symbolicates to. Two reads off the
    /// debug table and no allocation, so it can key the symbol cache.
    fn stack_symbol_key(func: &HLFunction, pc: usize) -> (usize, i32, i32) {
        // Clamped against the debug table rather than the opcode list. An AIR
        // shim carries the debug table for the body the walker executes but
        // leaves `ops` empty, and clamping by `ops.len()` pinned every frame
        // the walker symbolicated to entry zero. The two are the same length
        // for a body that has its opcodes.
        let debug_pc = pc.min((func.debug().len() / 2).saturating_sub(1));
        let file_idx = func.debug().get(debug_pc * 2).copied().unwrap_or(-1);
        let line = func.debug().get(debug_pc * 2 + 1).copied().unwrap_or(0);
        (func.findex as usize, file_idx, line)
    }

    /// The `(findex, file, line)` a site symbolicates to, without interning.
    ///
    /// Mirrors what `stack_symbol` and `interpreter_stack_symbol` look up,
    /// split out so a caller holding `&self` -- the trace renderer -- keys the
    /// same way the UTF-16 symbol path does.
    fn site_key(&self, bytecode: &DecodedBytecode, site: &TraceSite) -> Option<(usize, i32, i32)> {
        let func = bytecode.functions.get(site.function_index)?;
        if let Some((file, line)) = site.position {
            return Some((func.findex as usize, file, line));
        }
        if !site.interpreted {
            return Some(Self::stack_symbol_key(func, site.pc));
        }
        Some(match self.ssa.body(site.function_index) {
            Some(prep) if !prep.shim.debug().is_empty() => Self::stack_symbol_key(&prep.shim, site.pc),
            _ => Self::stack_symbol_key(self.air.body(bytecode, site.function_index), site.pc),
        })
    }

    /// Pointer to the interned UTF-16 symbol for `key`, built once.
    ///
    /// `write_call_stack` hands these pointers to Haxe, so a symbol has to
    /// outlive the capture that produced it. The symbol is also a pure
    /// function of its key, so interning serves both ends: the map owns every
    /// box for the life of the interpreter, and a frame that recurs costs a
    /// lookup rather than a `format!` and a UTF-16 re-encode. Its size is
    /// bounded by the distinct source positions a trace ever names, where
    /// appending per capture is bounded by nothing -- a game throws while
    /// loading a level, and each throw symbolicated every frame afresh.
    fn intern_stack_symbol(&mut self, bytecode: &DecodedBytecode, key: (usize, i32, i32)) -> usize {
        if let Some(symbol) = self.stack_symbols_interned.get(&key) {
            return symbol.as_ptr() as usize;
        }
        let (findex, file_idx, line) = key;
        let file = usize::try_from(file_idx)
            .ok()
            .and_then(|idx| bytecode.debug_files.get(idx))
            .map(String::as_str)
            .unwrap_or("unknown");
        // Named as HashLink names it, `Type.method` from the proto and
        // binding tables, so `haxe.CallStack` reads a method rather than a
        // local function; `fun$N` only for a function with no declaring type.
        let bc = self.reloaded_bytecode.unwrap_or(bytecode);
        let name = self
            .function_name_table(bc)
            .get(&findex)
            .cloned()
            .unwrap_or_else(|| format!("fun${findex}"));
        let mut symbol: Vec<u16> = format!("{name}({file}:{line})").encode_utf16().collect();
        symbol.push(0);
        self.stack_symbols_interned
            .entry(key)
            .or_insert_with(|| symbol.into_boxed_slice())
            .as_ptr() as usize
    }

    /// This thread's stack, `[low, high)`, asked of pthread once per thread:
    /// glibc answers for the main thread by parsing /proc/self/maps, which
    /// is not a per-throw cost.
    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    fn thread_stack_bounds() -> Option<(usize, usize)> {
        thread_local! {
            static BOUNDS: std::cell::OnceCell<Option<(usize, usize)>> =
                const { std::cell::OnceCell::new() };
        }
        BOUNDS.with(|cell| {
            *cell.get_or_init(|| unsafe {
                let mut attr: libc::pthread_attr_t = std::mem::zeroed();
                let mut base = std::ptr::null_mut::<c_void>();
                let mut size = 0usize;
                if libc::pthread_getattr_np(libc::pthread_self(), &mut attr) != 0 {
                    return None;
                }
                let ok = libc::pthread_attr_getstack(&attr, &mut base, &mut size) == 0;
                libc::pthread_attr_destroy(&mut attr);
                ok.then(|| (base as usize, (base as usize).saturating_add(size)))
            })
        })
    }

    /// This thread's stack, `[low, high)`. Darwin answers with the high end
    /// and the size.
    #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
    fn thread_stack_bounds() -> Option<(usize, usize)> {
        unsafe {
            let this = libc::pthread_self();
            let high = libc::pthread_get_stackaddr_np(this) as usize;
            let size = libc::pthread_get_stacksize_np(this);
            (high != 0 && size != 0).then(|| (high.saturating_sub(size), high))
        }
    }

    /// The native stack by unwind table: `(pc, cfa, fp)` per frame, innermost
    /// first, as many as `out` holds. The canonical frame address is the
    /// stack pointer in the caller at the call, an address inside the caller
    /// just above the frame, which orders the frame against anything else on
    /// the same stack. `fp` is the frame-pointer register (rbp, x29) as that
    /// frame had it: its own frame record when the frame keeps one.
    ///
    /// The unwinder passes through the runtime's frames by their tables and
    /// through compiled frames whose tier registered one; it reports the
    /// first frame it has no table for and stops there. Frames are collected
    /// first and classified by the caller, because classification asks the
    /// loader and the unwinder is already holding its lock.
    #[cfg(unix)]
    fn unwind_frames(out: &mut [(usize, usize, usize)]) -> usize {
        unsafe extern "C" {
            fn _Unwind_Backtrace(
                trace: unsafe extern "C" fn(*mut c_void, *mut c_void) -> i32,
                argument: *mut c_void,
            ) -> i32;
            fn _Unwind_GetIP(context: *mut c_void) -> usize;
            fn _Unwind_GetCFA(context: *mut c_void) -> usize;
            fn _Unwind_GetGR(context: *mut c_void, index: i32) -> usize;
        }
        // The frame pointer's DWARF register number.
        #[cfg(target_arch = "x86_64")]
        const FP_REGISTER: i32 = 6;
        #[cfg(target_arch = "aarch64")]
        const FP_REGISTER: i32 = 29;
        const URC_NO_REASON: i32 = 0;
        const URC_END_OF_STACK: i32 = 5;
        struct Walk<'a> {
            out: &'a mut [(usize, usize, usize)],
            len: usize,
        }
        unsafe extern "C" fn visit(context: *mut c_void, argument: *mut c_void) -> i32 {
            unsafe {
                let walk = &mut *(argument as *mut Walk);
                let pc = _Unwind_GetIP(context);
                if pc == 0 || walk.len == walk.out.len() {
                    return URC_END_OF_STACK;
                }
                walk.out[walk.len] = (
                    pc,
                    _Unwind_GetCFA(context),
                    _Unwind_GetGR(context, FP_REGISTER),
                );
                walk.len += 1;
                URC_NO_REASON
            }
        }
        let mut walk = Walk { out, len: 0 };
        unsafe { _Unwind_Backtrace(visit, &mut walk as *mut Walk as *mut c_void) };
        walk.len
    }

    /// Return true when the loader owns `pc` as part of the executable or a
    /// shared library. JIT code lives in anonymous executable mappings, so a
    /// loader-owned address must never be fed to the nearest-JIT-entry
    /// fallback: doing so made ASLR occasionally report an unrelated Haxe
    /// function for one of Ash's own native stack frames.
    #[cfg(unix)]
    pub(super) fn native_image_owns_pc(pc: usize) -> bool {
        if pc == 0 {
            return false;
        }
        // Answered per PAGE, because `dladdr` is not cheap: it walks the
        // loaded images to find the closest symbol, and this runs for every
        // frame of every captured stack. In a game that throws while
        // loading a level, dyld's findClosestSymbol was the busiest non-idle
        // leaf in the whole process. Ownership is a property of the mapping,
        // so every address in a page shares one answer, and a stack walk
        // revisits the same handful of pages over and over.
        use std::cell::RefCell;
        use std::collections::HashMap;
        const PAGE: usize = 4096;
        thread_local! {
            static OWNED: RefCell<HashMap<usize, bool>> =
                RefCell::new(HashMap::new());
        }
        let page = pc / PAGE;
        if let Some(hit) = OWNED.with(|c| c.borrow().get(&page).copied()) {
            return hit;
        }
        let owned = unsafe {
            let mut info: libc::Dl_info = std::mem::zeroed();
            libc::dladdr(pc as *const c_void, &mut info) != 0 && !info.dli_fbase.is_null()
        };
        OWNED.with(|c| {
            let mut m = c.borrow_mut();
            // JIT code is mapped and unmapped over a run, so the map is a
            // cache and not a registry: bound it rather than let a long run
            // accumulate a page entry per compiled function.
            if m.len() > 8192 {
                m.clear();
            }
            m.insert(page, owned);
        });
        owned
    }

    #[cfg(not(unix))]
    pub(super) fn native_image_owns_pc(_pc: usize) -> bool {
        false
    }

    /// Capture return addresses from the native stack. Generated code ranges
    /// are registered by both AIR V2 backends, so this works for Cranelift,
    /// LLVM promotion, and a stack containing frames from both tiers.
    ///
    /// Each frame comes with an address inside it when the walk knows one,
    /// so [`trace_sites`](Self::trace_sites) can place it among the
    /// interpreter's frames; a walk that only has return addresses reports
    /// zero and the trace falls back to listing the sources in turn.
    pub(super) fn compiled_stack_functions(&self, _frame_hint: *const usize) -> Vec<CompiledSite> {
        const MAX_FRAMES: usize = 256;
        let mut functions: Vec<CompiledSite> = Vec::new();
        // Every frame this reports is compiled code, so with none compiled
        // the native walk can only come back empty, at a full unwind per
        // throw.
        if !ash_core::jit_map::any() {
            return functions;
        }
        let debug = std::env::var_os("ASH_TRACE_WALK").is_some();

        #[cfg(unix)]
        {
            let mut inner = [(0usize, 0usize, 0usize); MAX_FRAMES];
            let count = Self::unwind_frames(&mut inner);
            // The last compiled frame the unwinder reached: where a frame
            // chain continues if the unwinder stopped at one without a table.
            let mut last_compiled: Option<(usize, usize)> = None;
            for &(pc, cfa, fp) in inner.iter().take(count) {
                if Self::native_image_owns_pc(pc) {
                    if debug {
                        eprintln!("[trace-walk] runtime pc={pc:#x} cfa={cfa:#x}");
                    }
                    continue;
                }
                // Waiting on the map, not trying it: an install on a broker
                // thread holds the lock briefly, and losing to it here would
                // drop the throwing frame from the trace.
                if ash_core::jit_map::lookup_wait(pc).is_some() {
                    if debug {
                        eprintln!("[trace-walk] compiled pc={pc:#x} cfa={cfa:#x}");
                    }
                    self.push_jit_frames(&mut functions, pc, cfa);
                    last_compiled = Some((pc, fp));
                } else if debug {
                    eprintln!("[trace-walk] unknown pc={pc:#x} cfa={cfa:#x}");
                }
            }
            #[cfg(not(any(
                all(target_os = "linux", target_arch = "x86_64"),
                all(target_os = "macos", target_arch = "aarch64")
            )))]
            let _ = last_compiled;
            // A frame the unwinder had no table for ends its walk, and the
            // chain of frame records continues from there, starting at the
            // record the frame pointer named in the last frame that keeps
            // one. On x86-64 Linux only the compiled frames keep frame
            // pointers, so that is the last compiled frame, or the trap
            // boundary's frame pointer for a throw the unwinder could not
            // follow at all. On Apple arm64 every frame keeps its record,
            // the runtime's included, so it is the last frame the unwinder
            // reported, whatever it was: the one it could not step out of is
            // typically a runtime frame whose caller is compiled code.
            #[cfg(any(
                all(target_os = "linux", target_arch = "x86_64"),
                all(target_os = "macos", target_arch = "aarch64")
            ))]
            {
                let innermost_pc = last_compiled.map_or(0, |(pc, _)| pc);
                #[cfg(target_os = "linux")]
                let chain_start = match last_compiled {
                    Some((_, fp)) => fp,
                    None => _frame_hint as usize,
                };
                #[cfg(target_os = "macos")]
                let chain_start = match inner[..count].last() {
                    Some(&(_, _, fp)) => fp,
                    None => _frame_hint as usize,
                };
                if chain_start != 0 {
                    unsafe {
                        if let Some((stack_low, stack_high)) = Self::thread_stack_bounds() {
                            let stack_size = stack_high - stack_low;
                            let mut frame = chain_start;
                            for _ in 0..MAX_FRAMES {
                                if frame < stack_low
                                    || frame
                                        > stack_high
                                            .saturating_sub(2 * std::mem::size_of::<usize>())
                                    || !frame.is_multiple_of(std::mem::align_of::<usize>())
                                {
                                    break;
                                }
                                let words = frame as *const usize;
                                let caller = *words;
                                let return_pc = *words.add(1);
                                // `return_pc` is in the function whose record
                                // `caller` is, and that frame's address is its
                                // CFA, the same measure the unwinder reports:
                                // two words above its record. `frame` itself
                                // lies below the frame the walk came from, so
                                // ordering by it dropped the first caller.
                                let at = if caller > frame {
                                    caller.wrapping_add(2 * std::mem::size_of::<usize>())
                                } else {
                                    frame.wrapping_add(2 * std::mem::size_of::<usize>())
                                };
                                if return_pc != innermost_pc
                                    && !Self::native_image_owns_pc(return_pc)
                                    && functions.last().is_none_or(|c| c.addr < at)
                                {
                                    if debug {
                                        eprintln!(
                                            "[trace-walk] chain pc={return_pc:#x} frame={frame:#x}"
                                        );
                                    }
                                    self.push_jit_frames(&mut functions, return_pc, at);
                                } else if debug {
                                    eprintln!(
                                        "[trace-walk] chain skipped pc={return_pc:#x} frame={frame:#x} caller={caller:#x}"
                                    );
                                }
                                if caller <= frame
                                    || caller >= stack_high
                                    || caller - frame > stack_size
                                    || !caller.is_multiple_of(std::mem::align_of::<usize>())
                                {
                                    break;
                                }
                                frame = caller;
                            }
                        }
                    }
                }
            }
        }

        if !functions.is_empty() {
            return functions;
        }

        #[cfg_attr(target_os = "android", allow(unused_mut))]
        let mut pcs = [std::ptr::null_mut::<c_void>(); MAX_FRAMES];

        #[cfg(all(unix, not(target_os = "android")))]
        let count = unsafe { libc::backtrace(pcs.as_mut_ptr(), MAX_FRAMES as i32).max(0) as usize };

        #[cfg(windows)]
        let count = unsafe {
            windows_sys::Win32::System::Diagnostics::Debug::RtlCaptureStackBackTrace(
                0,
                MAX_FRAMES as u32,
                pcs.as_mut_ptr(),
                std::ptr::null_mut(),
            ) as usize
        };

        // Android's C library has `backtrace` from API 33 only, so there the
        // unwinder's walk above is the only one.
        #[cfg(any(target_os = "android", not(any(unix, windows))))]
        let count = 0;

        for pc in pcs.iter().take(count) {
            if Self::native_image_owns_pc(*pc as usize) {
                continue;
            }
            self.push_jit_frames(&mut functions, *pc as usize, 0);
        }
        functions
    }

    /// The frames a compiled return address stands for, innermost first.
    ///
    /// One native frame can hold several: with the tier's source map a pc
    /// inside inlined code names the callee at its own line and then the
    /// call that reached it, out to the function the code belongs to. Only
    /// Cranelift records a map, and only when positions were asked for;
    /// without one the frame is its function at the entry position, which
    /// names the right function and the line it opens on.
    fn push_jit_frames(&self, functions: &mut Vec<CompiledSite>, pc: usize, addr: usize) {
        let mut push = |findex: u32, position: Option<(i32, i32)>| {
            if let Some(function_index) = func_of(&self.targets, findex as usize)
                && functions.last().map(|c| c.function_index) != Some(function_index)
            {
                functions.push(CompiledSite {
                    function_index,
                    position,
                    addr,
                });
            }
        };
        if let Some(frames) = ash_core::jit_map::position_of(pc) {
            for frame in frames {
                let position = i32::try_from(frame.file)
                    .ok()
                    .zip(i32::try_from(frame.line).ok());
                push(frame.findex, position);
            }
            return;
        }
        if let Some(hit) = ash_core::jit_map::lookup_wait(pc) {
            push(hit.range.findex, None);
        }
    }

    /// Render the live interpreter and generated-code frames as HashLink
    /// `hl_symbol` tokens.
    ///
    /// The public ABI treats a symbol as opaque until `resolve_symbol`; using
    /// a stable UTF-16 buffer address as the token lets that second call return
    /// the already-rendered value without exposing Rust frame storage to Haxe.
    /// Deepest trace ash will render, matching the 256 the native walks in
    /// `compiled_stack_functions` already impose.
    ///
    /// Those caps covered only the native PCs; the bridge-caller and
    /// interpreter-frame walks below were unbounded, so a deep Haxe chain
    /// produced an unbounded symbol list -- rebuilt, and cloned, on EVERY
    /// throw. Nothing reads past a few dozen frames of a trace, and the cost
    /// of the tail is paid whether or not anyone looks at it.
    pub(super) const MAX_TRACE_FRAMES: usize = 256;

    pub(super) fn stack_symbols(
        &mut self,
        bytecode: &DecodedBytecode,
        frame_hint: *const usize,
    ) -> Vec<usize> {
        let sites = self.trace_sites(frame_hint);
        let mut symbols: Vec<usize> = Vec::with_capacity(sites.len() + 1);
        for site in &sites {
            let Some(key) = self.site_key(bytecode, site) else {
                continue;
            };
            symbols.push(self.intern_stack_symbol(bytecode, key));
        }
        self.call_stack_sites = sites;

        // NativeStackTrace deliberately discards the outermost raw entry.
        // HashLink's platform unwinders naturally include a C runtime frame;
        // append an equivalent opaque terminator so the last Haxe frame is
        // retained even when Ash filters all non-JIT PCs above. Findex 0 with
        // no debug file interns to exactly "fun$0(unknown:0)".
        if !symbols.is_empty() {
            symbols.push(self.intern_stack_symbol(bytecode, (0, -1, 0)));
        }
        symbols
    }

    pub(super) fn prepare_call_stack(
        &mut self,
        bytecode: &DecodedBytecode,
        frame_hint: *const usize,
    ) -> usize {
        self.call_stack_symbols = self.stack_symbols(bytecode, frame_hint);
        let sites = std::mem::take(&mut self.call_stack_sites);
        self.call_stack_frames = self.frames_for_sites(bytecode, &sites);
        self.call_stack_sites = sites;
        self.call_stack_symbols.len()
    }

    pub(super) unsafe fn write_call_stack(
        &mut self,
        output: *mut *mut c_void,
        capacity: i32,
    ) -> i32 {
        unsafe {
            if !output.is_null() {
                for (index, symbol) in self
                    .call_stack_symbols
                    .iter()
                    .take(capacity.max(0) as usize)
                    .enumerate()
                {
                    *output.add(index) = *symbol as *mut c_void;
                }
            }
            self.call_stack_symbols.len() as i32
        }
    }

    pub(super) fn capture_exception_stack(&mut self, bytecode: &DecodedBytecode) {
        self.prepare_call_stack(bytecode, std::ptr::null());
        self.exception_stack_symbols = self.call_stack_symbols.clone();
    }

    /// Count one throw against the site that raised it.
    ///
    /// Compiled code reaches the same counter through `hlp_throw`, which the
    /// interpreter never calls, so it hands the site over itself. Call after
    /// `capture_exception_stack`: symbol zero is the function that raised, and
    /// interning makes it the same token every time that site throws, which is
    /// what the counter keys on. Resolving it back to a name costs nothing
    /// until a site actually reports.
    pub(super) fn note_throw_site(&mut self, value: NanBoxedValue) {
        if self.fn_note_throw_site.is_null() {
            return;
        }
        let Some(&site) = self.exception_stack_symbols.first() else {
            return;
        };
        // Only a pointer is worth describing. A register may hold an unboxed
        // scalar wide enough to pass for an address.
        let thrown = if value.is_ptr() {
            value.as_ptr() as *mut c_void
        } else {
            std::ptr::null_mut()
        };
        let note: unsafe extern "C" fn(usize, *mut c_void) =
            unsafe { std::mem::transmute(self.fn_note_throw_site) };
        unsafe { note(site, thrown) };
    }

    pub(super) fn stack_raw_native(
        &mut self,
        bytecode: &DecodedBytecode,
        args: &[NanBoxedValue],
        exception: bool,
    ) -> Result<NanBoxedValue> {
        if exception {
            if self.exception_stack_symbols.is_empty() {
                self.capture_exception_stack(bytecode);
            }
        } else {
            self.prepare_call_stack(bytecode, std::ptr::null());
        }

        let symbols = if exception {
            &self.exception_stack_symbols
        } else {
            &self.call_stack_symbols
        };
        if let Some(arr) = args.first().filter(|v| !v.is_null() && !v.is_void()) {
            let arr = arr.as_ptr() as *mut hl::varray;
            if !arr.is_null() {
                let capacity = unsafe { (*arr).size.max(0) as usize };
                let data = unsafe {
                    (arr as *mut u8).add(std::mem::size_of::<hl::varray>()) as *mut *const u16
                };
                for (i, symbol) in symbols.iter().take(capacity).enumerate() {
                    unsafe { *data.add(i) = *symbol as *const u16 };
                }
            }
        }
        Ok(NanBoxedValue::from_i32(symbols.len() as i32))
    }
}
