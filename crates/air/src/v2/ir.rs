//! Core AIR v2 data structures: typed SSA values, blocks, instructions,
//! terminators, and the effect lattice.

use super::facts::Facts;
use super::module::NativeTable;
use std::fmt;

/// Reference to a type in the module type table.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct TypeRef(pub u32);

/// Dense index into [`Function::values`].
///
/// `repr(transparent)`: a consumer that addresses a frame by value index
/// reads a `&[ValueId]` as the `&[Reg]` its register-indexed paths take.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[repr(transparent)]
pub struct ValueId(pub u32);

impl ValueId {
    #[inline]
    pub fn idx(self) -> usize {
        self.0 as usize
    }
}

/// Index into [`Function::blocks`].
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct BlockId(pub u32);

impl BlockId {
    #[inline]
    pub fn idx(self) -> usize {
        self.0 as usize
    }
}

/// Index into [`Function::cells`]. A cell is a pinned HL register that keeps
/// memory semantics (multiple assignments, address-taken) instead of being
/// promoted to SSA values.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct CellId(pub u32);

impl CellId {
    #[inline]
    pub fn idx(self) -> usize {
        self.0 as usize
    }
}

/// Why a register was pinned to a cell instead of being SSA-promoted.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PinReason {
    /// Its address is taken by `Ref`.
    RefTaken,
    /// It is the target of `Incr`/`Decr`.
    IncrDecr,
    /// It receives the exception value of a `Trap`.
    TrapExc,
    /// It is written inside a trap region (HL registers are memory slots
    /// across exceptional control flow).
    TrapWritten,
    /// An `Asm` op moves it to or from a CPU register.
    AsmOperand,
}

/// Per-value metadata: the HL type of the value and the HL register it
/// originates from (which is also its de-SSA register assignment).
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone)]
pub struct ValueData {
    pub ty: TypeRef,
    /// Originating HL register. `serialize` assigns the value back to this
    /// register.
    pub reg: u32,
    /// Lanes, when this value is a vector. `1` is a scalar and is what every
    /// value built before vectorization existed carries.
    ///
    /// The width lives here rather than in `ty` because `TypeRef` indexes the
    /// bytecode's type table, which has no vector types and cannot be given
    /// any without inventing entries no HL program refers to. A vector value
    /// keeps its ELEMENT type and says how many of them it holds, which is
    /// what both backends need to build `<N x elem>` anyway.
    pub lanes: u16,
}

impl ValueData {
    #[inline]
    pub fn is_vector(&self) -> bool {
        self.lanes > 1
    }
}

/// A pinned register modeled as a memory cell.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone)]
pub struct CellData {
    /// The HL register backing this cell.
    pub reg: u32,
    pub ty: TypeRef,
    pub reason: PinReason,
}

/// Binary arithmetic / bitwise operations (all same-typed in HL).
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    SDiv,
    UDiv,
    SMod,
    UMod,
    Shl,
    SShr,
    UShr,
    And,
    Or,
    Xor,
}

impl BinOp {
    /// Integer division/modulo can raise a division-by-zero error in HL.
    pub fn can_trap(self) -> bool {
        matches!(self, BinOp::SDiv | BinOp::UDiv | BinOp::SMod | BinOp::UMod)
    }
}

#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnOp {
    Neg,
    Not,
    /// `dst = src + 1`. HL spells this `Incr`, which reads and writes one
    /// register; as SSA it is an ordinary def, which is what keeps a loop
    /// counter a value rather than a memory cell.
    Incr,
    /// `dst = src - 1`.
    Decr,
}

/// Conversion / cast kinds, mirroring the HL conversion opcodes.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CastKind {
    ToDyn,
    ToSFloat,
    ToUFloat,
    ToInt,
    SafeCast,
    UnsafeCast,
    ToVirtual,
}

/// Raw memory / array access widths.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MemAccess {
    I8,
    I16,
    /// `GetMem`/`SetMem`: element width given by the value register type.
    Mem,
    /// `GetArray`/`SetArray`.
    Array,
}

/// Conditional-jump condition kinds, mirroring the HL `J*` opcodes exactly
/// (including the NaN-aware `NotLt`/`NotGte` forms).
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CondKind {
    True,
    False,
    Null,
    NotNull,
    SLt,
    SGte,
    SGt,
    SLte,
    ULt,
    UGte,
    NotLt,
    NotGte,
    Eq,
    NotEq,
}

impl CondKind {
    /// Unary conditions take a single operand (`b` is `None`).
    pub fn is_unary(self) -> bool {
        matches!(
            self,
            CondKind::True | CondKind::False | CondKind::Null | CondKind::NotNull
        )
    }
}

/// Effect classification lattice. Declared in increasing severity; each level
/// subsumes the capabilities of the levels below it:
///
/// `Pure < ReadMem < Alloc < WriteMem < MayThrow < ClobberAll`
///
/// * `Pure` — value depends only on operands; freely removable if dead.
/// * `ReadMem` — reads heap/global state; removable if dead, not movable
///   across writes.
/// * `Alloc` — allocates GC memory (observable via GC pressure only).
/// * `WriteMem` — writes heap/global/cell state.
/// * `MayThrow` — may raise an HL exception (ordering with trap regions
///   matters).
/// * `ClobberAll` — may read/write anything and throw (calls, region markers,
///   inline asm).
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Effect {
    Pure,
    ReadMem,
    Alloc,
    WriteMem,
    MayThrow,
    ClobberAll,
}

/// A stdlib operation the IR expresses directly instead of as an FFI call.
///
/// HashLink is statically typed: the bytecode already names `std@math_sqrt`
/// as a direct call to a known symbol with a known signature. Leaving it a
/// [`Instr::Call`] threw that knowledge away twice over — every call is
/// [`Effect::ClobberAll`], so a single `sqrt` in a loop pinned every
/// loop-invariant load beside it, and every engine paid an FFI boundary for
/// an operation that is one machine instruction. Representing them as IR
/// operations rather than calls is what lets the loop passes move them.
///
/// Each kind's semantics are pinned by `ash_std`'s implementations —
/// `RoundHalfUp` is `floor(x + 0.5)` (HashLink's rounding, not IEEE's), and
/// the `..ToI32` conversions saturate with NaN → 0 (Rust `as`), which is
/// why backends emit saturating conversions.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IntrinsicKind {
    /// `sqrt(x)` — f64 → f64.
    Sqrt,
    /// `|x|` — f64 → f64.
    Abs,
    /// `floor(x)` — f64 → f64.
    Floor,
    /// `ceil(x)` — f64 → f64.
    Ceil,
    /// `floor(x + 0.5)` — f64 → f64.
    RoundHalfUp,
    /// `floor(x)` saturating to i32.
    FloorToI32,
    /// `ceil(x)` saturating to i32.
    CeilToI32,
    /// `floor(x + 0.5)` saturating to i32.
    RoundHalfUpToI32,
    /// `x != x` — f64 → bool.
    IsNaN,
    /// `|x| < inf` — f64 → bool.
    IsFinite,
    /// Three-way POINTER IDENTITY comparison: `(a as usize).cmp(b)` mapped
    /// to {-1, 0, 1}. `ash_std`'s `hlp_ptr_compare` verbatim — it never
    /// dereferences, which is what makes it pure. (The content-aware
    /// `hlp_dyn_compare` is a different function and stays a call.)
    PtrCompare,
}

impl IntrinsicKind {
    /// How many operands the kind takes; a call with any other count stays
    /// a call.
    pub fn arity(self) -> usize {
        match self {
            IntrinsicKind::PtrCompare => 2,
            _ => 1,
        }
    }
}

/// One `simd` primitive: the lane type and the operation. The lane count is
/// whatever fills 16 bytes. Carried by [`Instr::VecOp`].
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct VecIntrinsic {
    pub elem: VecElem,
    pub op: VecOp,
}

/// Lane type of a `simd` primitive. `I64` is the shape the bitwise
/// operations use, which do not care about lanes at all.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VecElem {
    F32,
    F64,
    I32,
    I16,
    I8,
    U8,
    I64,
}

impl VecElem {
    pub fn bytes(self) -> u32 {
        match self {
            VecElem::I8 | VecElem::U8 => 1,
            VecElem::I16 => 2,
            VecElem::F32 | VecElem::I32 => 4,
            VecElem::F64 | VecElem::I64 => 8,
        }
    }

    pub fn lanes(self) -> u32 {
        16 / self.bytes()
    }

    pub fn is_float(self) -> bool {
        matches!(self, VecElem::F32 | VecElem::F64)
    }

    pub fn is_signed(self) -> bool {
        !matches!(self, VecElem::U8)
    }
}

/// The operation of a `simd` primitive. The argument shapes are those of
/// the natives: `(dst, di, a, ai[, b, bi[, c, ci]])` for the slot forms,
/// `(dst, di, x)` for splat, `(dst, di, a, ai, n)` for shifts, `(a, ai)` for
/// reductions, and the array forms take the array and an element index.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VecOp {
    Add,
    Sub,
    Mul,
    Div,
    /// IEEE 754-2019 minimum/maximum on floats, plain on integers.
    Min,
    Max,
    Abs,
    Neg,
    Sqrt,
    /// `a * b + c` rounded once.
    Fma,
    Splat,
    /// Shift by a scalar count masked to the lane width; `Shr` is
    /// arithmetic on signed lanes, logical on unsigned.
    Shl,
    Shr,
    /// Lane masks: all ones where the comparison holds.
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    /// Folds from lane 0 in order; integer sums wrap in the lane width.
    Sum,
    MinLane,
    MaxLane,
    /// Between a slot and a run of `NativeArray` elements.
    LoadArray,
    StoreArray,
    And,
    Or,
    Xor,
    Not,
    /// `mask ? a : b` bit by bit: `(dst, di, mask, mi, a, ai, b, bi)`.
    Select,
    /// f32 lanes to i32, saturating, NaN to 0.
    ToI32,
    /// i32 lanes to f32.
    ToF32,
    /// The 16 bytes, unchanged: a load or a store when one side is a value.
    Copy,
}

/// An operand of [`Instr::VecOp`].
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VecArg {
    /// A vector value: `Int` lanes, four of them, reinterpreted as the
    /// operation's lanes. What slot promotion makes of a slot.
    Value(ValueId),
    /// A 16-byte slot `(bytes, byte offset)`, loaded.
    Slot { base: ValueId, off: ValueId },
    /// A `NativeArray` run `(array, element index)`, loaded.
    Array { arr: ValueId, index: ValueId },
    /// A scalar: the splat source, a shift count.
    Scalar(ValueId),
}

impl VecArg {
    pub fn ids(self) -> Vec<ValueId> {
        match self {
            VecArg::Value(v) | VecArg::Scalar(v) => vec![v],
            VecArg::Slot { base, off } => vec![base, off],
            VecArg::Array { arr, index } => vec![arr, index],
        }
    }

    pub fn map(&mut self, m: &mut dyn FnMut(&mut ValueId)) {
        match self {
            VecArg::Value(v) | VecArg::Scalar(v) => m(v),
            VecArg::Slot { base, off } => {
                m(base);
                m(off);
            }
            VecArg::Array { arr, index } => {
                m(arr);
                m(index);
            }
        }
    }
}

/// Where [`Instr::VecOp`] puts its result.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VecOut {
    /// `dst` is the vector value.
    Value,
    /// `dst` is the scalar a reduction returns.
    Scalar,
    /// Stored to a 16-byte slot; `dst` is the native's void result.
    Slot { base: ValueId, off: ValueId },
    /// Stored to a `NativeArray` run; `dst` is the native's void result.
    Array { arr: ValueId, index: ValueId },
}

impl VecOut {
    pub fn ids(self) -> Vec<ValueId> {
        match self {
            VecOut::Value | VecOut::Scalar => Vec::new(),
            VecOut::Slot { base, off } => vec![base, off],
            VecOut::Array { arr, index } => vec![arr, index],
        }
    }

    pub fn map(&mut self, m: &mut dyn FnMut(&mut ValueId)) {
        match self {
            VecOut::Value | VecOut::Scalar => {}
            VecOut::Slot { base, off } => {
                m(base);
                m(off);
            }
            VecOut::Array { arr, index } => {
                m(arr);
                m(index);
            }
        }
    }

    /// True when the result is written to memory rather than defined.
    pub fn is_memory(self) -> bool {
        matches!(self, VecOut::Slot { .. } | VecOut::Array { .. })
    }
}

/// How one operand of a `simd` native is passed.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArgShape {
    /// `(bytes, byte offset)`: two call arguments.
    Slot,
    /// `(array, element index)`: two call arguments.
    Array,
    /// One scalar argument.
    Scalar,
}

impl VecOp {
    /// The native's argument list: what it writes (a slot or array run
    /// passed first, or the scalar it returns) and what it reads, in call
    /// order.
    pub fn layout(self) -> (ArgShape, &'static [ArgShape]) {
        use ArgShape::*;
        match self {
            VecOp::Add
            | VecOp::Sub
            | VecOp::Mul
            | VecOp::Div
            | VecOp::Min
            | VecOp::Max
            | VecOp::Eq
            | VecOp::Ne
            | VecOp::Lt
            | VecOp::Le
            | VecOp::Gt
            | VecOp::Ge
            | VecOp::And
            | VecOp::Or
            | VecOp::Xor => (Slot, &[Slot, Slot]),
            VecOp::Abs
            | VecOp::Neg
            | VecOp::Sqrt
            | VecOp::Not
            | VecOp::ToI32
            | VecOp::ToF32
            | VecOp::Copy => (Slot, &[Slot]),
            VecOp::Fma | VecOp::Select => (Slot, &[Slot, Slot, Slot]),
            VecOp::Splat => (Slot, &[Scalar]),
            VecOp::Shl | VecOp::Shr => (Slot, &[Slot, Scalar]),
            VecOp::Sum | VecOp::MinLane | VecOp::MaxLane => (Scalar, &[Slot]),
            VecOp::LoadArray => (Slot, &[Array]),
            VecOp::StoreArray => (Array, &[Slot]),
        }
    }

    /// How many call arguments the native takes.
    pub fn arity(self) -> usize {
        match self {
            VecOp::Add
            | VecOp::Sub
            | VecOp::Mul
            | VecOp::Div
            | VecOp::Min
            | VecOp::Max
            | VecOp::Eq
            | VecOp::Ne
            | VecOp::Lt
            | VecOp::Le
            | VecOp::Gt
            | VecOp::Ge
            | VecOp::And
            | VecOp::Or
            | VecOp::Xor => 6,
            VecOp::Abs
            | VecOp::Neg
            | VecOp::Sqrt
            | VecOp::Not
            | VecOp::ToI32
            | VecOp::ToF32
            | VecOp::Copy => 4,
            VecOp::Fma | VecOp::Select => 8,
            VecOp::Splat => 3,
            VecOp::Shl | VecOp::Shr => 5,
            VecOp::Sum | VecOp::MinLane | VecOp::MaxLane => 2,
            VecOp::LoadArray | VecOp::StoreArray => 4,
        }
    }

    /// Whether the primitive only reads: the reductions return a scalar and
    /// write no slot.
    pub fn is_reduction(self) -> bool {
        matches!(self, VecOp::Sum | VecOp::MinLane | VecOp::MaxLane)
    }
}

/// A phi instruction at a block head: `dst = phi[(pred, value), ...]`.
/// `incoming` has exactly one entry per predecessor block (set semantics;
/// order is not significant).
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone)]
pub struct Phi {
    pub dst: ValueId,
    pub incoming: Vec<(BlockId, ValueId)>,
}

/// Non-terminator instructions. These mirror HL opcode semantics but with
/// explicit operands for everything v1 re-derived:
///
/// * `SetEnumField` carries its construct index.
/// * `FieldGet`/`FieldSet` carry the resolved `(object type, field slot)`.
/// * `CallThis`/`GetThis`/`SetThis` are normalized to `CallMethod`/
///   `FieldGet`/`FieldSet` with the `this` value explicit.
/// * `VirtualClosure.field` is an immediate proto index (the v1
///   `opcode_info::reads` treats it as a register read, which is wrong).
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone)]
pub enum Instr {
    /// Value of HL register `reg` at function entry (argument or default
    /// initialized). Entry block only; emits no code.
    Param {
        dst: ValueId,
        reg: u32,
    },
    /// Source position of the ops that follow: `file` indexes the module's
    /// debug-file table, `line` is 1-based. Lowering emits one before the
    /// first op of every block and wherever the position changes, and only
    /// when the embedder asked for positions.
    ///
    /// It defines nothing and reads nothing, yet it is observable: a backend
    /// keeping a shadow call stack stores it into the frame's slot so a trace
    /// can name the line that was executing. It is therefore
    /// [`Effect::WriteMem`] -- never dead, never hoisted, never reordered
    /// against the calls and throws whose traces read it.
    Pos {
        file: u32,
        line: u32,
        /// The inline site this code was copied in through, when it was:
        /// an index into [`Function::inline_sites`]. `None` for the
        /// function's own code.
        site: Option<u32>,
    },
    /// `dst = src` (HL `Mov`).
    Copy {
        dst: ValueId,
        src: ValueId,
    },
    /// i32 constant pool load.
    Int {
        dst: ValueId,
        idx: usize,
    },
    /// f64 constant pool load.
    Float {
        dst: ValueId,
        idx: usize,
    },
    Bool {
        dst: ValueId,
        value: bool,
    },
    Bytes {
        dst: ValueId,
        idx: usize,
    },
    String {
        dst: ValueId,
        idx: usize,
    },
    Null {
        dst: ValueId,
    },
    BinOp {
        op: BinOp,
        dst: ValueId,
        a: ValueId,
        b: ValueId,
    },
    /// `dst = <lanes x elem>` loaded contiguously from `base[index ..]`.
    ///
    /// The vector forms below are what [`vectorize`](super::vectorize) proved
    /// legal and what the widening transform emits. They carry their width
    /// rather than deriving it from a type, because `TypeRef` indexes the
    /// bytecode's type table and vectors are not in it.
    ///
    /// `serialize` cannot express any of these -- HL bytecode has no vector
    /// opcode -- so a function holding them is for the backends only, exactly
    /// as [`Fma`] already is for the fused form.
    VecLoad {
        kind: MemAccess,
        dst: ValueId,
        base: ValueId,
        index: ValueId,
        /// Index units between consecutive lanes, in whatever unit `kind`
        /// indexes by -- bytes for `Mem`/`I8`/`I16`, elements for `Array`.
        ///
        /// Carried here so `serialize` can scalarize without re-deriving
        /// element sizes it has no type table for, and so the backends can
        /// check that the access really is contiguous before emitting a
        /// single wide load.
        stride: u32,
    },
    /// Store `src`'s lanes contiguously to `base[index ..]`.
    VecStore {
        kind: MemAccess,
        base: ValueId,
        index: ValueId,
        src: ValueId,
        stride: u32,
    },
    /// Broadcast a scalar across every lane: the loop-invariant operands the
    /// analysis reports as broadcastable.
    VecSplat {
        dst: ValueId,
        src: ValueId,
    },
    /// Elementwise `op` over two equally wide vectors.
    VecBinOp {
        op: BinOp,
        dst: ValueId,
        a: ValueId,
        b: ValueId,
    },
    /// Horizontal fold of `src`'s lanes into a scalar, closing a reduction.
    VecReduce {
        op: BinOp,
        dst: ValueId,
        src: ValueId,
    },
    /// `dst = a * b + c` computed with a **single rounding** of the exact
    /// product-plus-addend, i.e. `f64::mul_add` semantics.
    ///
    /// Formed only by the FMA peephole (see
    /// [`passes::fma`](super::passes::fma)) and only for float types. HL
    /// bytecode has no fused opcode, so [`serialize`](super::serialize) lowers
    /// it back to `Mul` + `Add`: the IR form exists for backends that consume
    /// AIR directly and emit a hardware FMA.
    Fma {
        dst: ValueId,
        a: ValueId,
        b: ValueId,
        c: ValueId,
    },
    UnOp {
        op: UnOp,
        dst: ValueId,
        src: ValueId,
    },
    /// A recognized stdlib operation — see [`IntrinsicKind`]. `fun` keeps the
    /// original native findex so [`serialize`](super::serialize) can lower it
    /// back to the `Call` the flat form requires, the same round-trip
    /// contract [`Instr::Fma`] follows.
    Intrinsic {
        kind: IntrinsicKind,
        fun: usize,
        dst: ValueId,
        args: Vec<ValueId>,
    },
    /// A `simd` primitive, lowered from the call to native `fun`. Its
    /// operands are the slots and scalars the native took, or vector values
    /// once slot promotion has run; `serialize` writes the call back, with
    /// scratch slots for any values. Semantics are the native's, lane for
    /// lane.
    VecOp {
        v: VecIntrinsic,
        fun: usize,
        dst: ValueId,
        out: VecOut,
        args: Vec<VecArg>,
    },
    /// `dst = src[lane]`, the lane read as `elem`: what a `MemGet` of a
    /// promoted slot becomes. `src` is a vector value.
    VecExtract {
        elem: VecElem,
        lane: u8,
        dst: ValueId,
        src: ValueId,
    },
    /// `dst = src` with lane `lane` replaced by `value`, written as `elem`:
    /// what a `MemSet` into a promoted slot becomes.
    VecInsert {
        elem: VecElem,
        lane: u8,
        dst: ValueId,
        src: ValueId,
        value: ValueId,
    },
    /// Direct call by findex (arity re-derived at serialization).
    Call {
        dst: ValueId,
        fun: usize,
        args: Vec<ValueId>,
    },
    /// Method call through the receiver's vtable slot `field`; `args[0]` is
    /// the receiver. `CallThis` lowers to this with `this` prepended.
    CallMethod {
        dst: ValueId,
        field: usize,
        args: Vec<ValueId>,
    },
    CallClosure {
        dst: ValueId,
        fun: ValueId,
        args: Vec<ValueId>,
    },
    StaticClosure {
        dst: ValueId,
        fun: usize,
    },
    InstanceClosure {
        dst: ValueId,
        fun: usize,
        obj: ValueId,
    },
    /// `field` is an immediate proto index, not a register.
    VirtualClosure {
        dst: ValueId,
        obj: ValueId,
        field: usize,
    },
    GetGlobal {
        dst: ValueId,
        global: usize,
    },
    SetGlobal {
        global: usize,
        src: ValueId,
    },
    /// `dst = obj.field` with the object type resolved at lowering time.
    FieldGet {
        dst: ValueId,
        obj: ValueId,
        obj_ty: TypeRef,
        field: usize,
    },
    FieldSet {
        obj: ValueId,
        obj_ty: TypeRef,
        field: usize,
        src: ValueId,
    },
    /// `field` is a string-pool index.
    DynGet {
        dst: ValueId,
        obj: ValueId,
        field: usize,
    },
    DynSet {
        obj: ValueId,
        field: usize,
        src: ValueId,
    },
    Cast {
        kind: CastKind,
        dst: ValueId,
        src: ValueId,
    },
    NullCheck {
        value: ValueId,
    },
    /// Ends the innermost trap region. Must be the last instruction of its
    /// block.
    ///
    /// `cell` is the exception cell of the region being closed, derived from
    /// the trap stack during lowering — *not* from the bytecode operand.
    /// `OEndTrap`'s single operand is Haxe's `OEndTrap of bool`, a flag, not a
    /// register: HashLink's JIT (`jit.c`, `case OEndTrap`) never reads it and
    /// simply pops `trap_current` to its `prev`. Across the ash corpus it only
    /// ever holds 0 or 1, which no register index would.
    ///
    /// `flag` carries that operand through unchanged so serialization is
    /// byte-exact. It matters because `ash_interp` *does* read it, as a
    /// register to null out — so inventing a value here would make the
    /// interpreter clear a live register.
    EndTrap {
        cell: CellId,
        flag: bool,
    },
    MemGet {
        kind: MemAccess,
        dst: ValueId,
        base: ValueId,
        index: ValueId,
    },
    MemSet {
        kind: MemAccess,
        base: ValueId,
        index: ValueId,
        src: ValueId,
    },
    /// Allocate an object of the dst register's type.
    New {
        dst: ValueId,
    },
    ArraySize {
        dst: ValueId,
        array: ValueId,
    },
    /// `dst = type ty` (HL `Type`).
    TypeConst {
        dst: ValueId,
        ty: TypeRef,
    },
    GetType {
        dst: ValueId,
        src: ValueId,
    },
    GetTID {
        dst: ValueId,
        src: ValueId,
    },
    /// `dst = *src`.
    Unref {
        dst: ValueId,
        src: ValueId,
    },
    /// `*r = value` (HL `Setref`).
    SetRef {
        r: ValueId,
        value: ValueId,
    },
    RefData {
        dst: ValueId,
        src: ValueId,
    },
    RefOffset {
        dst: ValueId,
        base: ValueId,
        offset: ValueId,
    },
    MakeEnum {
        dst: ValueId,
        construct: usize,
        args: Vec<ValueId>,
    },
    EnumAlloc {
        dst: ValueId,
        construct: usize,
    },
    EnumIndex {
        dst: ValueId,
        value: ValueId,
    },
    EnumField {
        dst: ValueId,
        value: ValueId,
        construct: usize,
        field: usize,
    },
    /// Carries the construct index explicitly (resolved once during lowering
    /// via the EnumAlloc/MakeEnum backward scan).
    SetEnumField {
        value: ValueId,
        construct: usize,
        field: usize,
        src: ValueId,
    },
    /// Read the current value of a pinned register cell.
    CellGet {
        dst: ValueId,
        cell: CellId,
    },
    /// Write a value into a pinned register cell.
    CellSet {
        cell: CellId,
        src: ValueId,
    },
    /// `cell++` (HL `Incr`).
    CellIncr {
        cell: CellId,
    },
    /// `cell--` (HL `Decr`).
    CellDecr {
        cell: CellId,
    },
    /// `dst = &cell` (HL `Ref`).
    CellRef {
        dst: ValueId,
        cell: CellId,
    },
    Assert,
    Prefetch {
        value: ValueId,
        field: usize,
        mode: i32,
    },
    /// HashLink `$asm`. Mode 0 emits byte `value`, 1 clobbers CPU register
    /// `value`, 2 loads `cell` into it, 3 stores it to `cell`, 4 is naked.
    Asm {
        mode: i32,
        value: i32,
        cell: Option<CellId>,
    },
}

impl Instr {
    /// The value defined by this instruction, if any.
    pub fn dst(&self) -> Option<ValueId> {
        match self {
            Instr::VecLoad { dst, .. }
            | Instr::VecSplat { dst, .. }
            | Instr::VecBinOp { dst, .. }
            | Instr::VecReduce { dst, .. }
            | Instr::Param { dst, .. }
            | Instr::Copy { dst, .. }
            | Instr::Int { dst, .. }
            | Instr::Float { dst, .. }
            | Instr::Bool { dst, .. }
            | Instr::Bytes { dst, .. }
            | Instr::String { dst, .. }
            | Instr::Null { dst }
            | Instr::BinOp { dst, .. }
            | Instr::Fma { dst, .. }
            | Instr::UnOp { dst, .. }
            | Instr::Intrinsic { dst, .. }
            | Instr::VecOp { dst, .. }
            | Instr::VecExtract { dst, .. }
            | Instr::VecInsert { dst, .. }
            | Instr::Call { dst, .. }
            | Instr::CallMethod { dst, .. }
            | Instr::CallClosure { dst, .. }
            | Instr::StaticClosure { dst, .. }
            | Instr::InstanceClosure { dst, .. }
            | Instr::VirtualClosure { dst, .. }
            | Instr::GetGlobal { dst, .. }
            | Instr::FieldGet { dst, .. }
            | Instr::DynGet { dst, .. }
            | Instr::Cast { dst, .. }
            | Instr::MemGet { dst, .. }
            | Instr::New { dst }
            | Instr::ArraySize { dst, .. }
            | Instr::TypeConst { dst, .. }
            | Instr::GetType { dst, .. }
            | Instr::GetTID { dst, .. }
            | Instr::Unref { dst, .. }
            | Instr::RefData { dst, .. }
            | Instr::RefOffset { dst, .. }
            | Instr::MakeEnum { dst, .. }
            | Instr::EnumAlloc { dst, .. }
            | Instr::EnumIndex { dst, .. }
            | Instr::EnumField { dst, .. }
            | Instr::CellGet { dst, .. }
            | Instr::CellRef { dst, .. } => Some(*dst),
            Instr::SetGlobal { .. }
            | Instr::FieldSet { .. }
            | Instr::DynSet { .. }
            | Instr::NullCheck { .. }
            | Instr::EndTrap { .. }
            | Instr::MemSet { .. }
            | Instr::VecStore { .. }
            | Instr::SetRef { .. }
            | Instr::SetEnumField { .. }
            | Instr::CellSet { .. }
            | Instr::CellIncr { .. }
            | Instr::CellDecr { .. }
            | Instr::Assert
            | Instr::Prefetch { .. }
            | Instr::Pos { .. }
            | Instr::Asm { .. } => None,
        }
    }

    /// The values read by this instruction.
    pub fn uses(&self) -> Vec<ValueId> {
        match self {
            Instr::Param { .. }
            | Instr::Int { .. }
            | Instr::Float { .. }
            | Instr::Bool { .. }
            | Instr::Bytes { .. }
            | Instr::String { .. }
            | Instr::Null { .. }
            | Instr::StaticClosure { .. }
            | Instr::GetGlobal { .. }
            | Instr::New { .. }
            | Instr::TypeConst { .. }
            | Instr::EnumAlloc { .. }
            | Instr::EndTrap { .. }
            | Instr::CellGet { .. }
            | Instr::CellIncr { .. }
            | Instr::CellDecr { .. }
            | Instr::CellRef { .. }
            | Instr::Assert
            | Instr::Pos { .. }
            | Instr::Asm { .. } => vec![],
            Instr::Copy { src, .. }
            | Instr::UnOp { src, .. }
            | Instr::Cast { src, .. }
            | Instr::GetType { src, .. }
            | Instr::GetTID { src, .. }
            | Instr::Unref { src, .. }
            | Instr::RefData { src, .. }
            | Instr::SetGlobal { src, .. }
            | Instr::CellSet { src, .. } => vec![*src],
            Instr::BinOp { a, b, .. } => vec![*a, *b],
            Instr::Fma { a, b, c, .. } => vec![*a, *b, *c],
            Instr::Call { args, .. }
            | Instr::CallMethod { args, .. }
            | Instr::Intrinsic { args, .. } => args.clone(),
            Instr::VecOp { out, args, .. } => {
                let mut v = out.ids();
                for a in args {
                    v.extend(a.ids());
                }
                v
            }
            Instr::VecExtract { src, .. } => vec![*src],
            Instr::VecInsert { src, value, .. } => vec![*src, *value],
            Instr::CallClosure { fun, args, .. } => {
                let mut v = vec![*fun];
                v.extend(args.iter().copied());
                v
            }
            Instr::InstanceClosure { obj, .. } => vec![*obj],
            Instr::VirtualClosure { obj, .. } => vec![*obj],
            Instr::FieldGet { obj, .. } | Instr::DynGet { obj, .. } => vec![*obj],
            Instr::FieldSet { obj, src, .. } | Instr::DynSet { obj, src, .. } => {
                vec![*obj, *src]
            }
            Instr::NullCheck { value } => vec![*value],
            Instr::MemGet { base, index, .. } => vec![*base, *index],
            Instr::MemSet {
                base, index, src, ..
            } => vec![*base, *index, *src],
            Instr::ArraySize { array, .. } => vec![*array],
            Instr::SetRef { r, value } => vec![*r, *value],
            Instr::RefOffset { base, offset, .. } => vec![*base, *offset],
            Instr::MakeEnum { args, .. } => args.clone(),
            Instr::EnumIndex { value, .. } | Instr::EnumField { value, .. } => vec![*value],
            Instr::SetEnumField { value, src, .. } => vec![*value, *src],
            Instr::Prefetch { value, .. } => vec![*value],
            Instr::VecLoad { base, index, .. } => vec![*base, *index],
            Instr::VecStore {
                base, index, src, ..
            } => vec![*base, *index, *src],
            Instr::VecSplat { src, .. } | Instr::VecReduce { src, .. } => vec![*src],
            Instr::VecBinOp { a, b, .. } => vec![*a, *b],
        }
    }

    /// Effect classification (see [`Effect`]).
    pub fn effect(&self) -> Effect {
        match self {
            Instr::Param { .. }
            | Instr::Copy { .. }
            | Instr::Int { .. }
            | Instr::Float { .. }
            | Instr::Bool { .. }
            | Instr::Bytes { .. }
            | Instr::String { .. }
            | Instr::Null { .. }
            | Instr::UnOp { .. }
            | Instr::Fma { .. }
            // Elementwise arithmetic and a broadcast touch no memory; the
            // reduce folds a value already in hand.
            | Instr::VecSplat { .. }
            | Instr::VecBinOp { .. }
            | Instr::VecReduce { .. }
            | Instr::VecExtract { .. }
            | Instr::VecInsert { .. }
            // Pure BY CONSTRUCTION: only operations whose ash_std bodies read
            // nothing but their argument are admitted to IntrinsicKind. This
            // is the fact the FFI form discarded — one sqrt in a loop was a
            // ClobberAll that pinned every loop-invariant load around it.
            | Instr::Intrinsic { .. }
            | Instr::TypeConst { .. }
            | Instr::CellRef { .. }
            | Instr::RefOffset { .. }
            | Instr::Prefetch { .. } => Effect::Pure,
            Instr::BinOp { op, .. } => {
                if op.can_trap() {
                    Effect::MayThrow
                } else {
                    Effect::Pure
                }
            }
            // Reads its slots, writes its slot; on values alone it is
            // arithmetic.
            Instr::VecOp { out, args, .. } => {
                if out.is_memory() {
                    Effect::WriteMem
                } else if args
                    .iter()
                    .any(|a| matches!(a, VecArg::Slot { .. } | VecArg::Array { .. }))
                {
                    Effect::ReadMem
                } else {
                    Effect::Pure
                }
            }
            Instr::Cast { kind, .. } => match kind {
                CastKind::ToSFloat
                | CastKind::ToUFloat
                | CastKind::ToInt
                | CastKind::UnsafeCast => Effect::Pure,
                CastKind::ToDyn | CastKind::ToVirtual => Effect::Alloc,
                CastKind::SafeCast => Effect::MayThrow,
            },
            Instr::GetGlobal { .. }
            | Instr::FieldGet { .. }
            | Instr::ArraySize { .. }
            | Instr::VecLoad { .. }
            | Instr::MemGet { .. }
            | Instr::GetType { .. }
            | Instr::GetTID { .. }
            | Instr::Unref { .. }
            | Instr::RefData { .. }
            | Instr::EnumIndex { .. }
            | Instr::EnumField { .. }
            | Instr::CellGet { .. } => Effect::ReadMem,
            Instr::New { .. }
            | Instr::MakeEnum { .. }
            | Instr::EnumAlloc { .. }
            | Instr::StaticClosure { .. }
            | Instr::InstanceClosure { .. }
            | Instr::VirtualClosure { .. } => Effect::Alloc,
            Instr::SetGlobal { .. }
            | Instr::FieldSet { .. }
            | Instr::MemSet { .. }
            | Instr::VecStore { .. }
            | Instr::SetRef { .. }
            | Instr::SetEnumField { .. }
            | Instr::CellSet { .. }
            | Instr::CellIncr { .. }
            | Instr::CellDecr { .. }
            // No HL memory is touched, but the position is what a backend
            // writes to its shadow frame; see the variant.
            | Instr::Pos { .. } => Effect::WriteMem,
            Instr::NullCheck { .. }
            | Instr::DynGet { .. }
            | Instr::DynSet { .. }
            | Instr::Assert => Effect::MayThrow,
            Instr::Call { .. }
            | Instr::CallMethod { .. }
            | Instr::CallClosure { .. }
            | Instr::EndTrap { .. }
            | Instr::Asm { .. } => Effect::ClobberAll,
        }
    }

    /// True if this instruction can raise an HL exception (drives exceptional
    /// CFG edges into trap handlers). Note `EndTrap` is `ClobberAll` for
    /// motion purposes but never throws.
    pub fn may_throw(&self) -> bool {
        match self {
            Instr::Call { .. }
            | Instr::CallMethod { .. }
            | Instr::CallClosure { .. }
            | Instr::NullCheck { .. }
            | Instr::DynGet { .. }
            | Instr::DynSet { .. }
            | Instr::Assert
            | Instr::Asm { .. } => true,
            Instr::BinOp { op, .. } => op.can_trap(),
            Instr::Cast { kind, .. } => *kind == CastKind::SafeCast,
            _ => false,
        }
    }

    /// Rewrite every value this instruction reads. The order of visits
    /// matches [`Instr::uses`].
    pub fn map_uses(&mut self, m: &mut dyn FnMut(ValueId) -> ValueId) {
        let mut one = |v: &mut ValueId| *v = m(*v);
        match self {
            Instr::Param { .. }
            | Instr::Int { .. }
            | Instr::Float { .. }
            | Instr::Bool { .. }
            | Instr::Bytes { .. }
            | Instr::String { .. }
            | Instr::Null { .. }
            | Instr::StaticClosure { .. }
            | Instr::GetGlobal { .. }
            | Instr::New { .. }
            | Instr::TypeConst { .. }
            | Instr::EnumAlloc { .. }
            | Instr::EndTrap { .. }
            | Instr::CellGet { .. }
            | Instr::CellIncr { .. }
            | Instr::CellDecr { .. }
            | Instr::CellRef { .. }
            | Instr::Assert
            | Instr::Pos { .. }
            | Instr::Asm { .. } => {}
            Instr::Copy { src, .. }
            | Instr::UnOp { src, .. }
            | Instr::Cast { src, .. }
            | Instr::GetType { src, .. }
            | Instr::GetTID { src, .. }
            | Instr::Unref { src, .. }
            | Instr::RefData { src, .. }
            | Instr::SetGlobal { src, .. }
            | Instr::CellSet { src, .. } => one(src),
            Instr::BinOp { a, b, .. } => {
                one(a);
                one(b);
            }
            Instr::Fma { a, b, c, .. } => {
                one(a);
                one(b);
                one(c);
            }
            Instr::Call { args, .. }
            | Instr::CallMethod { args, .. }
            | Instr::Intrinsic { args, .. } => args.iter_mut().for_each(one),
            Instr::VecOp { out, args, .. } => {
                out.map(&mut one);
                for a in args {
                    a.map(&mut one);
                }
            }
            Instr::VecExtract { src, .. } => one(src),
            Instr::VecInsert { src, value, .. } => {
                one(src);
                one(value);
            }
            Instr::CallClosure { fun, args, .. } => {
                one(fun);
                args.iter_mut().for_each(one);
            }
            Instr::InstanceClosure { obj, .. } | Instr::VirtualClosure { obj, .. } => one(obj),
            Instr::FieldGet { obj, .. } | Instr::DynGet { obj, .. } => one(obj),
            Instr::FieldSet { obj, src, .. } | Instr::DynSet { obj, src, .. } => {
                one(obj);
                one(src);
            }
            Instr::NullCheck { value } => one(value),
            Instr::MemGet { base, index, .. } => {
                one(base);
                one(index);
            }
            Instr::MemSet {
                base, index, src, ..
            } => {
                one(base);
                one(index);
                one(src);
            }
            Instr::ArraySize { array, .. } => one(array),
            Instr::SetRef { r, value } => {
                one(r);
                one(value);
            }
            Instr::RefOffset { base, offset, .. } => {
                one(base);
                one(offset);
            }
            Instr::MakeEnum { args, .. } => args.iter_mut().for_each(one),
            Instr::EnumIndex { value, .. } | Instr::EnumField { value, .. } => one(value),
            Instr::SetEnumField { value, src, .. } => {
                one(value);
                one(src);
            }
            Instr::Prefetch { value, .. } => one(value),
            Instr::VecLoad { base, index, .. } => {
                one(base);
                one(index);
            }
            Instr::VecStore {
                base, index, src, ..
            } => {
                one(base);
                one(index);
                one(src);
            }
            Instr::VecSplat { src, .. } | Instr::VecReduce { src, .. } => one(src),
            Instr::VecBinOp { a, b, .. } => {
                one(a);
                one(b);
            }
        }
    }

    /// Rewrite the value this instruction defines, if any.
    pub fn map_dst(&mut self, m: &mut dyn FnMut(ValueId) -> ValueId) {
        match self {
            Instr::VecLoad { dst, .. }
            | Instr::VecSplat { dst, .. }
            | Instr::VecBinOp { dst, .. }
            | Instr::VecReduce { dst, .. }
            | Instr::Param { dst, .. }
            | Instr::Copy { dst, .. }
            | Instr::Int { dst, .. }
            | Instr::Float { dst, .. }
            | Instr::Bool { dst, .. }
            | Instr::Bytes { dst, .. }
            | Instr::String { dst, .. }
            | Instr::Null { dst }
            | Instr::BinOp { dst, .. }
            | Instr::Fma { dst, .. }
            | Instr::UnOp { dst, .. }
            | Instr::Intrinsic { dst, .. }
            | Instr::VecOp { dst, .. }
            | Instr::VecExtract { dst, .. }
            | Instr::VecInsert { dst, .. }
            | Instr::Call { dst, .. }
            | Instr::CallMethod { dst, .. }
            | Instr::CallClosure { dst, .. }
            | Instr::StaticClosure { dst, .. }
            | Instr::InstanceClosure { dst, .. }
            | Instr::VirtualClosure { dst, .. }
            | Instr::GetGlobal { dst, .. }
            | Instr::FieldGet { dst, .. }
            | Instr::DynGet { dst, .. }
            | Instr::Cast { dst, .. }
            | Instr::MemGet { dst, .. }
            | Instr::New { dst }
            | Instr::ArraySize { dst, .. }
            | Instr::TypeConst { dst, .. }
            | Instr::GetType { dst, .. }
            | Instr::GetTID { dst, .. }
            | Instr::Unref { dst, .. }
            | Instr::RefData { dst, .. }
            | Instr::RefOffset { dst, .. }
            | Instr::MakeEnum { dst, .. }
            | Instr::EnumAlloc { dst, .. }
            | Instr::EnumIndex { dst, .. }
            | Instr::EnumField { dst, .. }
            | Instr::CellGet { dst, .. }
            | Instr::CellRef { dst, .. } => *dst = m(*dst),
            Instr::SetGlobal { .. }
            | Instr::FieldSet { .. }
            | Instr::DynSet { .. }
            | Instr::NullCheck { .. }
            | Instr::EndTrap { .. }
            | Instr::MemSet { .. }
            | Instr::VecStore { .. }
            | Instr::SetRef { .. }
            | Instr::SetEnumField { .. }
            | Instr::CellSet { .. }
            | Instr::CellIncr { .. }
            | Instr::CellDecr { .. }
            | Instr::Assert
            | Instr::Prefetch { .. }
            | Instr::Pos { .. }
            | Instr::Asm { .. } => {}
        }
    }
}

/// Block terminators. Every block ends with exactly one.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone)]
pub enum Terminator {
    Ret {
        value: ValueId,
    },
    Jump {
        target: BlockId,
    },
    /// `if cond(a[, b]) goto if_true else goto if_false`.
    CondJump {
        cond: CondKind,
        a: ValueId,
        b: Option<ValueId>,
        if_true: BlockId,
        if_false: BlockId,
    },
    /// `goto targets[value]`, out-of-range values go to `default`
    /// (HL `Switch` falls through; the serializer guarantees `default` is the
    /// fall-through, inserting a `JAlways` trampoline if necessary).
    Switch {
        value: ValueId,
        targets: Vec<BlockId>,
        default: BlockId,
    },
    Throw {
        exc: ValueId,
    },
    Rethrow {
        exc: ValueId,
    },
    /// Open a trap region: control continues at `normal`; if an exception is
    /// raised inside the region it is caught at `handler` with the exception
    /// value written into `exc_cell`.
    Trap {
        exc_cell: CellId,
        handler: BlockId,
        normal: BlockId,
    },
}

impl Terminator {
    /// Ordered successor list (may contain duplicates for degenerate
    /// branches; use [`Function::succ_blocks`] for the deduplicated CFG view).
    pub fn successors(&self) -> Vec<BlockId> {
        let mut v = Vec::with_capacity(self.successor_bound());
        self.for_each_successor(|s| v.push(s));
        v
    }

    /// The number of successors listed, duplicates included.
    pub fn successor_bound(&self) -> usize {
        match self {
            Terminator::Ret { .. } | Terminator::Throw { .. } | Terminator::Rethrow { .. } => 0,
            Terminator::Jump { .. } => 1,
            Terminator::CondJump { .. } | Terminator::Trap { .. } => 2,
            Terminator::Switch { targets, .. } => targets.len() + 1,
        }
    }

    /// Calls `visit` on each successor in the order [`Terminator::successors`] lists them.
    pub fn for_each_successor(&self, mut visit: impl FnMut(BlockId)) {
        match self {
            Terminator::Ret { .. } | Terminator::Throw { .. } | Terminator::Rethrow { .. } => {}
            Terminator::Jump { target } => visit(*target),
            Terminator::CondJump {
                if_true, if_false, ..
            } => {
                visit(*if_true);
                visit(*if_false);
            }
            Terminator::Switch {
                targets, default, ..
            } => {
                for &t in targets {
                    visit(t);
                }
                visit(*default);
            }
            Terminator::Trap {
                normal, handler, ..
            } => {
                visit(*normal);
                visit(*handler);
            }
        }
    }

    /// Values read by the terminator.
    pub fn uses(&self) -> Vec<ValueId> {
        match self {
            Terminator::Ret { value } => vec![*value],
            Terminator::Jump { .. } | Terminator::Trap { .. } => vec![],
            Terminator::CondJump { a, b, .. } => {
                let mut v = vec![*a];
                if let Some(b) = b {
                    v.push(*b);
                }
                v
            }
            Terminator::Switch { value, .. } => vec![*value],
            Terminator::Throw { exc } | Terminator::Rethrow { exc } => vec![*exc],
        }
    }

    /// Rewrite every value the terminator reads.
    pub fn map_uses(&mut self, m: &mut dyn FnMut(ValueId) -> ValueId) {
        match self {
            Terminator::Ret { value } | Terminator::Switch { value, .. } => *value = m(*value),
            Terminator::Jump { .. } | Terminator::Trap { .. } => {}
            Terminator::CondJump { a, b, .. } => {
                *a = m(*a);
                if let Some(b) = b {
                    *b = m(*b);
                }
            }
            Terminator::Throw { exc } | Terminator::Rethrow { exc } => *exc = m(*exc),
        }
    }

    /// Rewrite every branch target. The `Trap` handler edge is included: it is
    /// an explicit operand of the terminator, unlike the implicit exceptional
    /// edges induced by [`Block::handler`].
    pub fn map_targets(&mut self, m: &mut dyn FnMut(BlockId) -> BlockId) {
        match self {
            Terminator::Ret { .. } | Terminator::Throw { .. } | Terminator::Rethrow { .. } => {}
            Terminator::Jump { target } => *target = m(*target),
            Terminator::CondJump {
                if_true, if_false, ..
            } => {
                *if_true = m(*if_true);
                *if_false = m(*if_false);
            }
            Terminator::Switch {
                targets, default, ..
            } => {
                for t in targets.iter_mut() {
                    *t = m(*t);
                }
                *default = m(*default);
            }
            Terminator::Trap {
                handler, normal, ..
            } => {
                *handler = m(*handler);
                *normal = m(*normal);
            }
        }
    }
}

/// A basic block owning its phis, instructions and terminator.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone)]
pub struct Block {
    pub phis: Vec<Phi>,
    pub instrs: Vec<Instr>,
    pub term: Terminator,
    /// Innermost active trap handler covering this block, if any. Together
    /// with [`Instr::may_throw`] this induces the exceptional CFG edges.
    pub handler: Option<BlockId>,
}

/// An AIR v2 function in SSA form.
///
/// Block 0 is the entry block (synthetic: `Param` definitions plus a `Jump`
/// to the first lowered block; it emits no code).
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone)]
pub struct Function {
    pub values: Vec<ValueData>,
    pub cells: Vec<CellData>,
    pub blocks: Vec<Block>,
    /// The original HL register-type table, preserved verbatim for the
    /// serialize path. Registers appended by de-SSA or by passes follow it.
    pub reg_types: Vec<TypeRef>,
    /// Forward declarations of every native this function calls, recorded
    /// once at lowering time from the embedder's
    /// [`ModuleInfo`](super::module::ModuleInfo). Each backend consumes these
    /// entries directly instead of re-deriving them from bytecode.
    pub natives: NativeTable,
    /// Type refs that denote HL floats, sorted. Float-only rewrites consult
    /// this; when it is empty (no module info was supplied at lowering) those
    /// rewrites are inert.
    pub float_types: Vec<TypeRef>,
    /// Whether `float_types` was made from a module's types, so that a type it lacks is not a
    /// float. False for a function built without one, whose empty list says nothing.
    pub float_types_known: bool,
    /// i32 constants this function needs that the module's pool does not
    /// hold, in the order a pass minted them.
    ///
    /// `Instr::Int` names a pool index and a pass cannot append to the pool,
    /// so an index at or past [`int_pool_base`](Self::int_pool_base) means
    /// "entry `idx - int_pool_base` of this list". Every consumer -- both
    /// backends and `serialize` -- resolves through
    /// [`int_at`](Self::int_at), so a minted constant is indistinguishable
    /// from a pooled one downstream.
    pub pending_ints: Vec<i32>,
    /// Length of the module's i32 pool when this function was lowered, which
    /// is where [`pending_ints`](Self::pending_ints) starts.
    pub int_pool_base: usize,
    /// This function's own index in the module's function pool, when the
    /// embedder said so.
    ///
    /// It is the identity a `Call` names, so it is what tells a self-recursive
    /// call apart from any other:
    /// [`tre`](super::passes::tre) is inert without it.
    pub findex: Option<usize>,
    /// Headers of loops that are a vectorizer REMAINDER: a scalar copy that
    /// runs fewer than one vector's worth of iterations by construction.
    ///
    /// Widening one can never execute a vector iteration -- its vector trip
    /// count is `n & ~(VF-1)` where `n < VF`, so zero -- and each attempt
    /// leaves behind another remainder for the next pass round to try again.
    /// The widener skips these; nothing else reads them.
    pub scalar_remainders: Vec<BlockId>,
    /// Where the inliner spliced callee bodies in, so a position inside
    /// inlined code still names the callee and the call that reached it.
    /// A [`Instr::Pos`] points here through its `site`.
    pub inline_sites: Vec<InlineSite>,
    /// Set once slot promotion has turned a 16-byte `hl.Bytes` into vector
    /// values: what `serialize` needs to give those values scratch slots
    /// again in the flat form.
    pub simd_scratch: Option<SimdScratch>,
    /// Loops whose safepoint a backend may skip on every iteration but one
    /// in [`STRIP`](super::passes::stripmine::STRIP): the induction
    /// variable to test is named here by [`stripmine`](super::passes::stripmine).
    pub strip_tests: Vec<StripTest>,
    /// What the front end knew about the program beyond the instructions: see
    /// [`Facts`]. Empty for a function lowered from bytecode.
    pub facts: Facts,
}

/// One loop with an induction variable: its header, the header phi the
/// loop steps by a constant, and the stepped value the latch hands back.
/// A backend tests the low bits of whichever of the two is defined where
/// its poll sits.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StripTest {
    pub header: BlockId,
    pub phi: ValueId,
    pub stepped: ValueId,
}

/// How the flat form gets a 16-byte scratch slot back for a vector value:
/// the `alloc_bytes` native and the types of a bytes pointer and an `Int`.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SimdScratch {
    pub alloc_fun: usize,
    pub bytes_ty: TypeRef,
    pub int_ty: TypeRef,
}

/// One inlined call: which function's body was copied in, and the position
/// of the call it replaced. `parent` is the site that call itself sat in,
/// for a body inlined into inlined code; `None` means the function's own
/// code. Following `parent` to the root yields the frames a stack walk
/// would have found had nothing been inlined.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct InlineSite {
    pub callee: u32,
    pub file: u32,
    pub line: u32,
    pub parent: Option<u32>,
}

impl Function {
    /// Storage retained by this body, including nested vectors. Conservative
    /// allocation overhead keeps byte-budgeted caches below their limit.
    pub fn allocated_bytes(&self) -> usize {
        fn vec_bytes<T>(v: &Vec<T>) -> usize {
            v.capacity() * std::mem::size_of::<T>() + usize::from(v.capacity() != 0) * 16
        }
        let mut bytes = std::mem::size_of::<Self>()
            + vec_bytes(&self.values)
            + vec_bytes(&self.cells)
            + vec_bytes(&self.blocks)
            + vec_bytes(&self.reg_types)
            + vec_bytes(&self.float_types)
            + vec_bytes(&self.pending_ints)
            + vec_bytes(&self.scalar_remainders)
            + vec_bytes(&self.inline_sites)
            + vec_bytes(&self.strip_tests)
            + self.natives.allocated_bytes()
            + self.facts.allocated_bytes();
        for block in &self.blocks {
            bytes += vec_bytes(&block.phis) + vec_bytes(&block.instrs);
            for phi in &block.phis {
                bytes += vec_bytes(&phi.incoming);
            }
            for instr in &block.instrs {
                bytes += match instr {
                    Instr::Call { args, .. }
                    | Instr::CallMethod { args, .. }
                    | Instr::CallClosure { args, .. }
                    | Instr::Intrinsic { args, .. }
                    | Instr::MakeEnum { args, .. } => vec_bytes(args),
                    Instr::VecOp { args, .. } => vec_bytes(args),
                    _ => 0,
                };
            }
            if let Terminator::Switch { targets, .. } = &block.term {
                bytes += vec_bytes(targets);
            }
        }
        bytes
    }

    /// Passes grow and then delete instructions. Keep the finished body,
    /// without retaining their temporary growth capacity in runtime caches.
    pub fn shrink_to_fit(&mut self) {
        self.values.shrink_to_fit();
        self.cells.shrink_to_fit();
        self.blocks.shrink_to_fit();
        self.reg_types.shrink_to_fit();
        self.float_types.shrink_to_fit();
        self.pending_ints.shrink_to_fit();
        self.scalar_remainders.shrink_to_fit();
        self.inline_sites.shrink_to_fit();
        self.strip_tests.shrink_to_fit();
        self.natives.shrink_to_fit();
        for block in &mut self.blocks {
            block.phis.shrink_to_fit();
            block.instrs.shrink_to_fit();
            for phi in &mut block.phis {
                phi.incoming.shrink_to_fit();
            }
            for instr in &mut block.instrs {
                match instr {
                    Instr::Call { args, .. }
                    | Instr::CallMethod { args, .. }
                    | Instr::CallClosure { args, .. }
                    | Instr::Intrinsic { args, .. }
                    | Instr::MakeEnum { args, .. } => args.shrink_to_fit(),
                    Instr::VecOp { args, .. } => args.shrink_to_fit(),
                    _ => {}
                }
            }
            if let Terminator::Switch { targets, .. } = &mut block.term {
                targets.shrink_to_fit();
            }
        }
    }

    /// An empty function over `reg_types`: no values, cells, blocks, natives,
    /// float types or identity.
    pub fn new(reg_types: Vec<TypeRef>) -> Self {
        Function {
            values: Vec::new(),
            cells: Vec::new(),
            blocks: Vec::new(),
            reg_types,
            natives: NativeTable::new(),
            float_types: Vec::new(),
            float_types_known: false,
            pending_ints: Vec::new(),
            int_pool_base: 0,
            findex: None,
            scalar_remainders: Vec::new(),
            inline_sites: Vec::new(),
            simd_scratch: None,
            strip_tests: Vec::new(),
            facts: Facts::default(),
        }
    }

    /// Tag the function with its module function index.
    pub fn with_findex(mut self, findex: usize) -> Self {
        self.findex = Some(findex);
        self
    }

    pub fn new_value(&mut self, ty: TypeRef, reg: u32) -> ValueId {
        let id = ValueId(self.values.len() as u32);
        self.values.push(ValueData { ty, reg, lanes: 1 });
        id
    }

    /// A value holding `lanes` elements of `ty`.
    pub fn new_vector_value(&mut self, ty: TypeRef, reg: u32, lanes: u16) -> ValueId {
        let id = ValueId(self.values.len() as u32);
        self.values.push(ValueData { ty, reg, lanes });
        id
    }

    #[inline]
    pub fn value_ty(&self, v: ValueId) -> TypeRef {
        self.values[v.idx()].ty
    }

    /// Lanes in `v`; `1` for every scalar.
    #[inline]
    pub fn value_lanes(&self, v: ValueId) -> u16 {
        self.values[v.idx()].lanes
    }

    /// The value at i32 pool index `idx`, whether it came from the module's
    /// pool or from [`pending_ints`](Self::pending_ints).
    ///
    /// `pool` is the module's own lookup, which this function has no access
    /// to; a caller with `ModuleInfo` passes `|i| info.int_value(i)`.
    pub fn int_at(&self, idx: usize, pool: impl Fn(usize) -> Option<i32>) -> Option<i32> {
        if idx >= self.int_pool_base {
            return self.pending_ints.get(idx - self.int_pool_base).copied();
        }
        pool(idx)
    }

    /// A pool index naming `value`, minting one if nothing holds it yet.
    ///
    /// Reuses an existing pending entry rather than appending a duplicate, so
    /// a pass that mints the same constant repeatedly does not grow the list.
    pub fn intern_int(&mut self, value: i32, pool: impl Fn(usize) -> Option<i32>) -> usize {
        for i in 0..self.int_pool_base {
            if pool(i) == Some(value) {
                return i;
            }
        }
        if let Some(i) = self.pending_ints.iter().position(|v| *v == value) {
            return self.int_pool_base + i;
        }
        self.pending_ints.push(value);
        self.int_pool_base + self.pending_ints.len() - 1
    }

    /// The de-SSA register assignment of a value.
    #[inline]
    pub fn value_reg(&self, v: ValueId) -> u32 {
        self.values[v.idx()].reg
    }

    /// True when `ty` is one of the module's float types.
    #[inline]
    pub fn is_float(&self, ty: TypeRef) -> bool {
        self.float_types.binary_search(&ty).is_ok()
    }

    /// True when `v` holds a float.
    #[inline]
    pub fn value_is_float(&self, v: ValueId) -> bool {
        self.is_float(self.value_ty(v))
    }

    /// Append a register of type `ty` to the register-type table and return
    /// its index.
    pub fn new_reg(&mut self, ty: TypeRef) -> u32 {
        let r = self.reg_types.len() as u32;
        self.reg_types.push(ty);
        r
    }

    /// Number of reads of every value, counting instruction operands,
    /// terminator operands and phi sources.
    pub fn use_counts(&self) -> Vec<usize> {
        let mut counts = vec![0usize; self.values.len()];
        for blk in &self.blocks {
            for phi in &blk.phis {
                for &(_, v) in &phi.incoming {
                    counts[v.idx()] += 1;
                }
            }
            for ins in &blk.instrs {
                for u in ins.uses() {
                    counts[u.idx()] += 1;
                }
            }
            for u in blk.term.uses() {
                counts[u.idx()] += 1;
            }
        }
        counts
    }

    /// True if the block contains an instruction that may raise, or ends in
    /// `Throw`/`Rethrow`.
    pub fn block_may_throw(&self, b: BlockId) -> bool {
        let blk = &self.blocks[b.idx()];
        blk.instrs.iter().any(|i| i.may_throw())
            || matches!(
                blk.term,
                Terminator::Throw { .. } | Terminator::Rethrow { .. }
            )
    }

    /// Ordered, deduplicated successor list of a block, including the
    /// exceptional edge to the innermost handler when the block can throw.
    pub fn succ_blocks(&self, b: BlockId) -> Vec<BlockId> {
        let blk = &self.blocks[b.idx()];
        let mut out: Vec<BlockId> = Vec::with_capacity(blk.term.successor_bound() + 1);
        blk.term.for_each_successor(|s| {
            if !out.contains(&s) {
                out.push(s);
            }
        });
        if let Some(h) = blk.handler
            && self.block_may_throw(b)
            && !out.contains(&h)
        {
            out.push(h);
        }
        out
    }

    /// Whether [`Function::succ_blocks`] of `b` is exactly `expected`, without building the list.
    pub fn succ_blocks_are(&self, b: BlockId, expected: &[BlockId]) -> bool {
        let blk = &self.blocks[b.idx()];
        let mut matched = 0;
        let mut ok = true;
        blk.term.for_each_successor(|s| {
            if ok && !expected[..matched].contains(&s) {
                if expected.get(matched) == Some(&s) {
                    matched += 1;
                } else {
                    ok = false;
                }
            }
        });
        if ok
            && let Some(h) = blk.handler
            && self.block_may_throw(b)
            && !expected[..matched].contains(&h)
        {
            if expected.get(matched) == Some(&h) {
                matched += 1;
            } else {
                ok = false;
            }
        }
        ok && matched == expected.len()
    }

    /// [`Function::succ_blocks`] of every block.
    pub fn all_succ_blocks(&self) -> Vec<Vec<BlockId>> {
        (0..self.blocks.len())
            .map(|b| self.succ_blocks(BlockId(b as u32)))
            .collect()
    }

    /// Deduplicated predecessor lists for all blocks.
    pub fn preds(&self) -> Vec<Vec<BlockId>> {
        preds_of(&self.all_succ_blocks())
    }

    /// Human-readable dump for debugging and test failure diagnostics.
    pub fn dump(&self) -> String {
        use fmt::Write;
        let mut s = String::new();
        for (bi, blk) in self.blocks.iter().enumerate() {
            let _ = write!(s, "b{}:", bi);
            if let Some(h) = blk.handler {
                let _ = write!(s, "  [handler b{}]", h.0);
            }
            let _ = writeln!(s);
            for phi in &blk.phis {
                let _ = write!(
                    s,
                    "  v{}(r{}) = phi",
                    phi.dst.0,
                    self.values[phi.dst.idx()].reg
                );
                for (p, v) in &phi.incoming {
                    let _ = write!(s, " [b{}: v{}]", p.0, v.0);
                }
                let _ = writeln!(s);
            }
            for ins in &blk.instrs {
                let _ = writeln!(s, "  {:?}", ins);
            }
            let _ = writeln!(s, "  {:?}", blk.term);
        }
        s
    }
}

/// The predecessor lists of a graph given by its deduplicated successor lists, each in the order
/// the blocks that reach it come in.
pub fn preds_of(succs: &[Vec<BlockId>]) -> Vec<Vec<BlockId>> {
    let mut degree = vec![0usize; succs.len()];
    for ss in succs {
        for s in ss {
            degree[s.idx()] += 1;
        }
    }
    let mut preds: Vec<Vec<BlockId>> = degree.iter().map(|&d| Vec::with_capacity(d)).collect();
    for (b, ss) in succs.iter().enumerate() {
        for s in ss {
            preds[s.idx()].push(BlockId(b as u32));
        }
    }
    preds
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn effect_lattice_order() {
        assert!(Effect::Pure < Effect::ReadMem);
        assert!(Effect::ReadMem < Effect::Alloc);
        assert!(Effect::Alloc < Effect::WriteMem);
        assert!(Effect::WriteMem < Effect::MayThrow);
        assert!(Effect::MayThrow < Effect::ClobberAll);
    }

    #[test]
    fn effect_classification() {
        let call = Instr::Call {
            dst: ValueId(0),
            fun: 3,
            args: vec![],
        };
        assert_eq!(call.effect(), Effect::ClobberAll);
        assert!(call.may_throw());

        let add = Instr::BinOp {
            op: BinOp::Add,
            dst: ValueId(0),
            a: ValueId(1),
            b: ValueId(2),
        };
        assert_eq!(add.effect(), Effect::Pure);
        assert!(!add.may_throw());

        let sdiv = Instr::BinOp {
            op: BinOp::SDiv,
            dst: ValueId(0),
            a: ValueId(1),
            b: ValueId(2),
        };
        assert_eq!(sdiv.effect(), Effect::MayThrow);
        assert!(sdiv.may_throw());

        let cg = Instr::CellGet {
            dst: ValueId(0),
            cell: CellId(0),
        };
        assert_eq!(cg.effect(), Effect::ReadMem);
        assert!(!cg.may_throw());

        let et = Instr::EndTrap {
            cell: CellId(0),
            flag: true,
        };
        assert_eq!(et.effect(), Effect::ClobberAll);
        assert!(!et.may_throw(), "EndTrap clobbers but never throws");

        let sc = Instr::Cast {
            kind: CastKind::SafeCast,
            dst: ValueId(0),
            src: ValueId(1),
        };
        assert!(sc.may_throw());
    }

    #[test]
    fn terminator_successor_order() {
        let t = Terminator::CondJump {
            cond: CondKind::SLt,
            a: ValueId(0),
            b: Some(ValueId(1)),
            if_true: BlockId(4),
            if_false: BlockId(2),
        };
        assert_eq!(t.successors(), vec![BlockId(4), BlockId(2)]);

        let sw = Terminator::Switch {
            value: ValueId(0),
            targets: vec![BlockId(1), BlockId(2)],
            default: BlockId(3),
        };
        assert_eq!(sw.successors(), vec![BlockId(1), BlockId(2), BlockId(3)]);

        let trap = Terminator::Trap {
            exc_cell: CellId(0),
            handler: BlockId(5),
            normal: BlockId(1),
        };
        assert_eq!(trap.successors(), vec![BlockId(1), BlockId(5)]);
    }

    #[test]
    fn condkind_unary() {
        assert!(CondKind::True.is_unary());
        assert!(CondKind::NotNull.is_unary());
        assert!(!CondKind::SLt.is_unary());
        assert!(!CondKind::Eq.is_unary());
    }

    #[test]
    fn uses_and_dst() {
        let i = Instr::SetEnumField {
            value: ValueId(3),
            construct: 1,
            field: 0,
            src: ValueId(7),
        };
        assert_eq!(i.uses(), vec![ValueId(3), ValueId(7)]);
        assert_eq!(i.dst(), None);

        let f = Instr::FieldGet {
            dst: ValueId(1),
            obj: ValueId(2),
            obj_ty: TypeRef(9),
            field: 4,
        };
        assert_eq!(f.uses(), vec![ValueId(2)]);
        assert_eq!(f.dst(), Some(ValueId(1)));
    }
}
