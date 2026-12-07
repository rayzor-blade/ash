use crate::values::NanBoxedValue;
use ash_core::types::HLFunction;

/// Register file for a single function execution frame.
/// Uses NaN boxing for efficient value storage (8 bytes per register, Copy semantics).
#[derive(Debug)]
pub struct RegisterFile {
    registers: Vec<NanBoxedValue>,
    /// The function this frame was sized for. Carried only so an out-of-range
    /// register can name it: the bare index panic says a frame of 5 was
    /// written at 15 without saying whose opcodes were running, and the two
    /// disagreeing is the whole bug.
    owner: usize,
    /// `ASH_GC_STALE=1`: the collection count when each slot was last
    /// written, for the stale-reference reports.
    epochs: Vec<u32>,
}

/// `ASH_GC_STALE=1`: check, at every field access, that the pointers the
/// interpreter reads and stores still start an allocation, and report the
/// register epochs and line recycling when one does not. Read once.
pub fn stale_check() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var("ASH_GC_STALE").is_ok_and(|v| v == "1"))
}

/// The runtime's probes for the stale-reference check. The interpreter
/// resolves them through its native resolver, since the runtime library is
/// not in the global symbol scope; each is null until then.
#[derive(Clone, Copy, Default)]
pub struct StaleProbes {
    /// `hlp_gc_collections`
    pub collections: usize,
    /// `hlp_gc_line_recycled_at`
    pub line_recycled_at: usize,
    /// `hlp_gc_allocation_start`
    pub allocation_start: usize,
    /// `hlp_gc_allocation_code`
    pub allocation_code: usize,
    /// `hlp_gc_object_type_name`
    pub object_type_name: usize,
}

static PROBES: std::sync::Mutex<StaleProbes> = std::sync::Mutex::new(StaleProbes {
    collections: 0,
    line_recycled_at: 0,
    allocation_start: 0,
    allocation_code: 0,
    object_type_name: 0,
});

pub fn install_probes(p: StaleProbes) {
    *PROBES.lock().unwrap_or_else(|e| e.into_inner()) = p;
}

fn probes() -> StaleProbes {
    *PROBES.lock().unwrap_or_else(|e| e.into_inner())
}

/// The collector's collection count (0 until the probes are installed).
pub fn collections_now() -> u32 {
    let p = probes().collections;
    if p == 0 {
        return 0;
    }
    let f: unsafe extern "C" fn() -> u32 = unsafe { std::mem::transmute(p) };
    unsafe { f() }
}

/// Start of the allocation holding `addr`; `usize::MAX` outside the heap or
/// before the probes are installed, 0 for heap memory no allocation covers.
pub fn allocation_start(addr: usize) -> usize {
    let p = probes().allocation_start;
    if p == 0 {
        return usize::MAX;
    }
    let f: unsafe extern "C" fn(usize) -> usize = unsafe { std::mem::transmute(p) };
    unsafe { f(addr) }
}

/// Side-table code and line flags at `addr` (`hlp_gc_allocation_code`).
pub fn allocation_code(addr: usize) -> u32 {
    let p = probes().allocation_code;
    if p == 0 {
        return u32::MAX;
    }
    let f: unsafe extern "C" fn(usize) -> u32 = unsafe { std::mem::transmute(p) };
    unsafe { f(addr) }
}

/// The class name for type word `t`, or "?" when it is not an object type.
pub fn object_type_name(t: usize) -> String {
    let p = probes().object_type_name;
    if p == 0 {
        return "?".into();
    }
    let f: unsafe extern "C" fn(usize, *mut u8, usize) -> usize = unsafe { std::mem::transmute(p) };
    let mut buf = [0u8; 128];
    let n = unsafe { f(t, buf.as_mut_ptr(), buf.len()) };
    if n == 0 {
        "?".into()
    } else {
        String::from_utf8_lossy(&buf[..n]).into_owned()
    }
}

/// The collection that last recycled the line at `addr`, or 0.
pub fn line_recycled_at(addr: usize) -> u32 {
    let p = probes().line_recycled_at;
    if p == 0 {
        return 0;
    }
    let f: unsafe extern "C" fn(usize) -> u32 = unsafe { std::mem::transmute(p) };
    unsafe { f(addr) }
}

impl RegisterFile {
    pub fn new(register_count: usize) -> Self {
        Self {
            registers: vec![NanBoxedValue::void(); register_count],
            owner: usize::MAX,
            epochs: if stale_check() {
                vec![0; register_count]
            } else {
                Vec::new()
            },
        }
    }

    /// Build a register file on a recycled buffer.
    ///
    /// Every call used to allocate one: `vec![void; register_count]` is a
    /// malloc per invocation, on top of the one for the argument list. Calls
    /// nest, so the buffers come back in the order they were handed out and a
    /// plain stack of them is enough to keep the allocator out of the call
    /// path entirely.
    pub fn from_buffer(mut buf: Vec<NanBoxedValue>, register_count: usize) -> Self {
        buf.clear();
        buf.resize(register_count, NanBoxedValue::void());
        Self {
            registers: buf,
            owner: usize::MAX,
            epochs: if stale_check() {
                vec![0; register_count]
            } else {
                Vec::new()
            },
        }
    }

    /// The collection count when `index` was last written (0 unless the
    /// check is on).
    pub fn epoch(&self, index: u32) -> u32 {
        self.epochs.get(index as usize).copied().unwrap_or(0)
    }

    /// Hand the buffer back so the next call can have it.
    pub fn into_buffer(self) -> Vec<NanBoxedValue> {
        self.registers
    }

    /// Record which function the frame belongs to, for the panic message.
    #[inline(always)]
    pub fn set_owner(&mut self, function_index: usize) {
        self.owner = function_index;
    }

    #[inline(always)]
    pub fn get(&self, index: u32) -> NanBoxedValue {
        let i = index as usize;
        match self.registers.get(i) {
            Some(v) => *v,
            None => self.out_of_range(i, "read"),
        }
    }

    #[inline(always)]
    pub fn set(&mut self, index: u32, value: NanBoxedValue) {
        let i = index as usize;
        let owner = self.owner;
        match self.registers.get_mut(i) {
            Some(slot) => *slot = value,
            None => RegisterFile::report(owner, i, 0, "write"),
        }
        if !self.epochs.is_empty() {
            self.epochs[i] = collections_now();
        }
    }

    /// Whether `addr` lies inside this file's slots: a ref made by `Ref`
    /// points here, one made by `RefData`/`RefOffset` points into HL memory.
    #[inline]
    pub fn holds(&self, addr: usize) -> bool {
        let len = self.registers.len() * std::mem::size_of::<NanBoxedValue>();
        box_address_in(self.registers.as_ptr() as usize, len, addr)
    }

    /// Get a mutable pointer to a register slot (for Ref opcode).
    #[inline(always)]
    pub fn slot_ptr(&mut self, index: u32) -> *mut NanBoxedValue {
        let i = index as usize;
        let owner = self.owner;
        let len = self.registers.len();
        match self.registers.get_mut(i) {
            Some(slot) => slot as *mut NanBoxedValue,
            None => RegisterFile::report(owner, i, len, "take a reference to"),
        }
    }

    #[cold]
    #[inline(never)]
    fn out_of_range(&self, index: usize, what: &str) -> ! {
        RegisterFile::report(self.owner, index, self.registers.len(), what)
    }

    #[cold]
    #[inline(never)]
    fn report(owner: usize, index: usize, len: usize, what: &str) -> ! {
        panic!(
            "cannot {what} register {index}: the frame holds {len}, and was built \
             for function index {}. A frame sized for one function is running \
             another's opcodes -- the mismatch is the bug, not the index.",
            if owner == usize::MAX {
                "<unrecorded>".to_string()
            } else {
                owner.to_string()
            }
        )
    }

    #[inline(always)]
    pub fn as_ptr(&self) -> *const NanBoxedValue {
        self.registers.as_ptr()
    }

    #[inline(always)]
    pub fn len(&self) -> usize {
        self.registers.len()
    }

    #[inline(always)]
    pub fn is_empty(&self) -> bool {
        self.registers.is_empty()
    }

    #[inline(always)]
    pub fn as_slice(&self) -> &[NanBoxedValue] {
        &self.registers
    }
}

/// Interpreter execution frame (one per function call).
#[derive(Debug)]
pub struct InterpreterFrame {
    /// Index into bytecode.functions (or native findex)
    pub function_index: usize,
    /// Register file for this invocation
    pub registers: RegisterFile,
    /// Program counter: current opcode index within the function's ops
    pub pc: usize,
    /// The body `pc` indexes, fixed for the life of the frame: the AIR cache
    /// can be invalidated (a hot reload does) while this frame is inside an
    /// optimized body, and the raw body numbers its opcodes differently.
    /// Null for a frame that has no body of its own (a native call).
    pub body: *const HLFunction,
    /// `body`'s ops, taken once when the frame is pushed, for the dispatch
    /// loop to index every step. Null when the frame was pushed without them.
    pub ops: *const [ash_core::opcodes::Opcode],
    /// Prepared SSA body of this activation. The dispatch caller owns its Rc
    /// until this frame returns, including while the cache retires its copy.
    pub ssa_body: *const crate::ssa::Prepared,
    /// Lanes of the vector values this frame holds, by `ValueId`.
    ///
    /// The register file is one `NanBoxedValue` per value and the interpreter
    /// is scalar, so a widened value has nowhere else to live. Empty for every
    /// frame running a function the vectorizer did not touch, which is all of
    /// them until one is -- the map is only allocated on first use.
    ///
    /// Lane-at-a-time execution is slower than the scalar loop it replaces,
    /// and that is the right trade: the interpreter must be able to RUN a
    /// vectorized function, so the same AIR works on every tier. Refusing
    /// instead would mean a widened function could not be interpreted, and a
    /// function that cannot fall back cannot be deoptimized.
    pub vec_lanes: std::collections::HashMap<u32, Vec<NanBoxedValue>>,
    /// Active exception traps: (target_pc, exc_reg).
    /// target_pc is the absolute opcode index of the catch block.
    pub trap_stack: Vec<(usize, u32)>,
    /// Backward jumps taken in this invocation.
    ///
    /// Promotion counts calls, so a hot loop inside a function called once
    /// can never reach the threshold -- nbody's `main` is exactly that shape,
    /// ten million iterations in a single invocation. Counting back-edges is
    /// what notices it. A plain `u32` on the frame keeps the probe to an
    /// increment and a compare on the interpreter's hottest path.
    pub backedges: u32,
    /// The back-edge count reached a probe point and no edge that closes a
    /// loop has named the hot loop yet.
    pub hot_loop_due: bool,
    /// Callee returns into this frame from a SELF-recursive call. A recursive
    /// frame has no back-edge, so this is its only recurring transfer point.
    pub self_returns: u32,
    /// An address inside the native activation that runs this frame, so a
    /// trace can place it among compiled frames: the native stack grows
    /// down, so the frame with the smaller address is the inner one. Zero
    /// when unknown.
    pub native_sp: usize,
}

impl InterpreterFrame {
    pub fn new(function_index: usize, register_count: usize) -> Self {
        Self {
            function_index,
            registers: {
                let mut r = RegisterFile::new(register_count);
                r.set_owner(function_index);
                r
            },
            pc: 0,
            body: std::ptr::null(),
            ops: std::ptr::slice_from_raw_parts(std::ptr::null(), 0),
            ssa_body: std::ptr::null(),
            vec_lanes: std::collections::HashMap::new(),
            trap_stack: Vec::new(),
            backedges: 0,
            hot_loop_due: false,
            self_returns: 0,
            native_sp: 0,
        }
    }

    /// Same, on a recycled register buffer. See [`RegisterFile::from_buffer`].
    pub fn with_buffer(
        function_index: usize,
        register_count: usize,
        buf: Vec<NanBoxedValue>,
    ) -> Self {
        Self {
            function_index,
            registers: {
                let mut r = RegisterFile::from_buffer(buf, register_count);
                r.set_owner(function_index);
                r
            },
            pc: 0,
            body: std::ptr::null(),
            ops: std::ptr::slice_from_raw_parts(std::ptr::null(), 0),
            ssa_body: std::ptr::null(),
            vec_lanes: std::collections::HashMap::new(),
            trap_stack: Vec::new(),
            backedges: 0,
            hot_loop_due: false,
            self_returns: 0,
            native_sp: 0,
        }
    }

    /// Reclaim the register buffer when the frame is finished with.
    pub fn into_buffer(self) -> Vec<NanBoxedValue> {
        self.registers.into_buffer()
    }
}

/// Whether `addr`, as a value box holds it, lies in the `len` bytes at
/// `start`. A box keeps 48 bits, so `start` is cut the same way: where the
/// allocator tags pointers, its top byte is not part of the address.
fn box_address_in(start: usize, len: usize, addr: usize) -> bool {
    let start = NanBoxedValue::from_ptr(start).as_ptr();
    (start..start + len).contains(&addr)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_tagged_slot_address_matches_the_box_that_names_it() {
        let slot = 0x7b_d2a2_f078usize;
        let tagged = slot | (0xb4 << 56);
        let boxed = NanBoxedValue::from_ptr(tagged).as_ptr();
        assert!(box_address_in(tagged, 32, boxed));
        assert!(box_address_in(tagged, 32, slot + 24));
        assert!(!box_address_in(tagged, 32, slot + 32));
        assert!(!box_address_in(tagged, 32, slot - 1));
    }

    #[test]
    fn an_untagged_slot_address_is_unchanged() {
        let mut file = RegisterFile::new(4);
        let slot = file.slot_ptr(2) as usize;
        let boxed = NanBoxedValue::from_ptr(slot).as_ptr();
        assert!(file.holds(boxed));
        assert!(!file.holds(boxed + 2 * 8));
    }
}
