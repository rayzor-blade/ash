//! AIR v2 → CLIF codegen.
//!
//! [`super::lower`] compiles the flat opcode array — either the bytecode's own
//! or AIR's serialization of it. This module compiles the **IR**: it walks
//! [`air::v2::ir::Function`] and composes CLIF from the typed, block-structured
//! form directly, with no opcode array in between.
//!
//! That is not a reorganization for its own sake. Three properties fall out of
//! the IR that the opcode array cannot express, and each one is a thing this
//! module does that [`super::lower`] structurally cannot:
//!
//! * **Phis are given, not reconstructed.** The opcode lowerer hands every HL
//!   register to `cranelift_frontend` as a `Variable` and lets it re-run SSA
//!   construction — work AIR already did, and did with type information the
//!   frontend does not have. Here a phi becomes a block parameter and a
//!   [`ValueId`] becomes a CLIF `Value`, one to one.
//! * **Address-taken registers become stack slots.** Because the opcode
//!   lowerer holds every register in a `Variable`, taking a register's address
//!   is impossible by construction — its own doc comment says so, and `Ref` /
//!   `Unref` / `Setref` are refused for that reason alone. AIR has already
//!   separated exactly those registers out as [`CellData`], so here they are
//!   `StackSlot`s and the three opcodes are ordinary loads and stores.
//! * **Field accesses carry their resolved type.** [`Instr::FieldGet`] holds
//!   the object type AIR resolved at lowering time, so the offset does not
//!   depend on the destination register's declared type being accurate.
//!
//! The emitter is exhaustive over AIR V2's instruction and terminator enums.
//! [`reject_reason`] remains as a compile-time tripwire: adding a new AIR V2
//! instruction requires classifying it before this backend will build.

use anyhow::{Context, Result, anyhow, bail};

use std::collections::HashMap;

use beadie::CraneliftFunctionDef;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{
    AbiParam, Block, BlockArg, BlockCall, FuncRef, InstBuilder, JumpTableData, MemFlagsData,
    SigRef, Signature, SourceLoc, StackSlot, StackSlotData, StackSlotKind, Type, Value, types,
};
use cranelift_codegen::isa::CallConv;
use cranelift_frontend::{FunctionBuilder, Variable};

use air::v2::ModuleInfo;
use air::v2::ir::{
    BinOp, BlockId, CastKind, CellId, CondKind, Function as AirFunction, Instr, MemAccess,
    Terminator, TypeRef as AirTypeRef, UnOp, ValueId,
};

use super::backend::{AshCraneliftBackend, CraneliftTierContext, DynShape};
use super::lower::LoweredFunction;
use super::{
    AbiClass, Widen, abi_class, argument_abi_class, entry_return_class, record_native_signature,
    record_result, record_word, widen_of,
};
use crate::hl_bindings as hl;
use crate::stub_bridge::{STUB_SENTINEL_LIMIT, ash_jit_call_stub, ash_jit_resolve_stub};

// Cranelift has no floating remainder instruction. Keeping these helpers in
// Rust avoids depending on a platform-specific libm symbol name while still
// giving generated code the exact IEEE remainder operation Rust/LLVM use.
extern "C" fn ash_fmod_f32(a: f32, b: f32) -> f32 {
    a % b
}

extern "C" fn ash_fmod_f64(a: f64, b: f64) -> f64 {
    a % b
}

// ─────────────────────────────────────────────────────────────────────────────
// Pre-flight gate
// ─────────────────────────────────────────────────────────────────────────────

/// Why this tier cannot compile `f` from AIR, or `None` when it can be
/// attempted.
///
/// Side-effect free and linear in the function, so it is cheap enough to run
/// before paying for a lowering attempt — the same contract
/// [`super::lower::lowering_reject_reason`] holds to.
pub fn reject_reason(f: &AirFunction) -> Option<String> {
    for b in &f.blocks {
        for i in &b.instrs {
            if let Some(why) = instr_reject(i) {
                return Some(format!("air_instr {why}"));
            }
        }
    }
    None
}

/// Name of the instruction if this module cannot emit it.
///
/// Exhaustive on purpose: a new [`Instr`] variant must be classified here
/// before it can reach the emitter, so adding one to the IR fails the build
/// rather than silently miscompiling.
fn instr_reject(i: &Instr) -> Option<&'static str> {
    match i {
        Instr::VecLoad { .. }
        | Instr::VecStore { .. }
        | Instr::VecSplat { .. }
        | Instr::VecBinOp { .. }
        | Instr::VecReduce { .. }
        | Instr::Param { .. }
        | Instr::Copy { .. }
        | Instr::Int { .. }
        | Instr::Float { .. }
        | Instr::Bool { .. }
        | Instr::String { .. }
        | Instr::Null { .. }
        | Instr::BinOp { .. }
        | Instr::Fma { .. }
        | Instr::UnOp { .. }
        | Instr::Call { .. }
        | Instr::GetGlobal { .. }
        | Instr::SetGlobal { .. }
        | Instr::FieldGet { .. }
        | Instr::FieldSet { .. }
        | Instr::NullCheck { .. }
        | Instr::ArraySize { .. }
        | Instr::MemGet { .. }
        | Instr::MemSet { .. }
        | Instr::New { .. }
        | Instr::TypeConst { .. }
        | Instr::CallMethod { .. }
        | Instr::Intrinsic { .. }
        | Instr::VecOp { .. }
        | Instr::VecExtract { .. }
        | Instr::VecInsert { .. }
        | Instr::Unref { .. }
        | Instr::SetRef { .. }
        | Instr::CellGet { .. }
        | Instr::CellSet { .. }
        | Instr::CellIncr { .. }
        | Instr::CellDecr { .. }
        | Instr::CellRef { .. }
        // Lowered here since the closure family landed; see
        // `emit_static_closure` / `emit_call_closure`.
        | Instr::StaticClosure { .. }
        | Instr::InstanceClosure { .. }
        | Instr::CallClosure { .. }
        // The name is a bytecode string constant, so its hash is a compile-
        // time constant and the accessor is picked by the value's declared
        // kind; see `emit_dyn_get` / `emit_dyn_set`.
        | Instr::DynGet { .. }
        | Instr::DynSet { .. }
        // The enum family. A venum's payload layout is the loader's, and AIR
        // carries the construct on every instruction that needs one, so all
        // five are `hlp_alloc_enum` plus stores and loads at known offsets;
        // see `emit_enum_alloc` / `enum_param`.
        | Instr::MakeEnum { .. }
        | Instr::EnumAlloc { .. }
        | Instr::EnumIndex { .. }
        | Instr::EnumField { .. }
        | Instr::SetEnumField { .. }
        // Constant-pool loads and header reads: no allocation, no runtime
        // lookup. `GetType` / `GetTID` still decline the source kinds the
        // two reference tiers read differently — see their arms.
        | Instr::Bytes { .. }
        | Instr::GetType { .. }
        | Instr::GetTID { .. }
        | Instr::RefOffset { .. }
        | Instr::Assert
        | Instr::Prefetch { .. }
        | Instr::Pos { .. } => None,

        Instr::Cast { kind, .. } => match kind {
            CastKind::ToSFloat | CastKind::ToUFloat | CastKind::ToInt | CastKind::UnsafeCast => {
                None
            }
            // Helper-backed now; `emit_cast` still declines the one shape
            // it will not guess at (SafeCast unboxing into a primitive).
            CastKind::ToDyn | CastKind::SafeCast | CastKind::ToVirtual => None,
        },

        Instr::VirtualClosure { .. }
        | Instr::EndTrap { .. }
        | Instr::RefData { .. }
        | Instr::Asm { .. } => None,
    }
}

/// Kinds whose run-time values begin with the `hl_type*` read by OGetType.
/// Raw pointer families such as bytes, refs, abstracts, and type pointers do
/// not have that header. Closures and arrays do; omitting them made valid AIR
/// V2 functions decline even though their layout is unambiguous.
fn header_typed(kind: hl::hl_type_kind) -> bool {
    matches!(
        kind,
        hl::hl_type_kind_HDYN
            | hl::hl_type_kind_HFUN
            | hl::hl_type_kind_HOBJ
            | hl::hl_type_kind_HARRAY
            | hl::hl_type_kind_HVIRTUAL
            | hl::hl_type_kind_HENUM
            | hl::hl_type_kind_HDYNOBJ
            | hl::hl_type_kind_HNULL
            | hl::hl_type_kind_HMETHOD
    )
}

// ─────────────────────────────────────────────────────────────────────────────
// Entry point
// ─────────────────────────────────────────────────────────────────────────────

/// Compile `air` — the optimized IR for `findex` — to CLIF.
///
/// `tf` is the HL function type of `findex`, which fixes the entry signature;
/// AIR does not carry it, and it is not something optimization can change.
pub fn lower_air_function(
    backend: &AshCraneliftBackend,
    ctx: &CraneliftTierContext,
    findex: usize,
    air: &AirFunction,
    // Re-tier exits: AIR header -> shared snapshot/publication contract.
    // The frame spills its typed inputs into activation-local storage and
    // calls the matching LLVM entry. An empty map emits no exits.
    osr_exits: &HashMap<u32, std::sync::Arc<crate::retier::Site>>,
) -> Result<LoweredFunction> {
    let module = ctx.module();
    let tf = module
        .fun_sig(findex)
        .filter(|_| module.native(findex).is_none())
        .ok_or_else(|| anyhow!("findex {findex} is not a function with a body"))?;

    if let Some(reason) = reject_reason(air) {
        bail!("{reason}");
    }

    let arg_kinds: Vec<hl::hl_type_kind> = tf
        .args
        .iter()
        .map(|a| ctx.type_kind(a.0 as usize))
        .collect::<Result<_>>()?;
    let ret_kind = ctx.type_kind(tf.ret.0 as usize)?;

    let mut sig = backend.make_signature();
    for kind in &arg_kinds {
        let ty = argument_abi_class(*kind)
            .clif_type()
            .ok_or_else(|| anyhow!("void argument in entry signature"))?;
        sig.params.push(AbiParam::new(ty));
    }
    if let Some(ty) = entry_return_class(ret_kind).clif_type() {
        sig.returns.push(AbiParam::new(ty));
    }

    let fun_name = module
        .function_name(findex)
        .unwrap_or_else(|| format!("Fun_{findex}"));
    let name = backend.unique_name(findex, &fun_name);
    let mut def = backend
        .new_def(sig, &name)
        .map_err(|e| anyhow!("declare_function({name}): {e}"))?;

    // Imports must be declared before a FunctionBuilder borrows `ctx.func`.
    // AIR recorded every native this function references at lowering time, so
    // this reads the declarations rather than re-deriving them by scanning.
    let native_refs = import_natives(backend, ctx, air, &mut def)?;

    let n_instrs: usize = air.blocks.iter().map(|b| b.instrs.len()).sum();

    // Capture before `builder()` takes a mutable borrow of `def`.
    let fcfg = def.frontend_config();
    let positions;
    {
        let mut cg = AirCodegen {
            ctx,
            f: air,
            barrier_free: air::v2::analysis::barrier_free_stores(air),
            skip_barrier: false,
            findex,
            b: def.builder(),
            fcfg,
            vals: vec![None; air.values.len()],
            use_counts: air.use_counts(),
            cells: Vec::new(),
            blocks: vec![None; air.blocks.len()],
            native_refs,
            nargs: tf.args.len(),
            ret_class: entry_return_class(ret_kind),
            osr_exits,
            osr_image_slot: None,
            is_osr: false,
            retier_test_count: None,
            fiber_poll_epoch_slot: None,
            retier_epoch_slot: None,
            outer_headers: Vec::new(),
            pos_chains: Vec::new(),
            pos_index: HashMap::new(),
            vars: Vec::new(),
            var_phis: HashMap::new(),
        };
        cg.run()?;
        positions = std::mem::take(&mut cg.pos_chains);
        cg.finish();
    }

    if super::lower::clif_dump_wanted(findex) {
        eprintln!(
            "=== CLIF (from AIR) findex={findex} {fun_name} ===\n{}",
            def.ctx.func.display()
        );
    }

    Ok(LoweredFunction {
        def,
        arg_kinds,
        ret_kind,
        num_ops: n_instrs,
        positions,
    })
}

/// Compile a Cranelift OSR entry for `findex` at serialized pc `site`.
///
/// This is what makes the ladder's middle tier reachable from a frame that
/// is already running: the LLVM entry costs a promote-sized compile
/// (~90ms), this one costs a tier-0 compile (~1ms), so the interpreter can
/// leave a hot loop within milliseconds of noticing it and tier up to LLVM
/// later through the ordinary swap.
///
/// Returns the entry address, ABI `extern "C" fn(*mut u64) -> ret` — the
/// same contract `try_osr_transfer` already speaks for LLVM entries.
pub fn compile_osr_entry(
    backend: &AshCraneliftBackend,
    ctx: &CraneliftTierContext,
    bead: &std::sync::Arc<beadie::Bead>,
    findex: usize,
    opt: &std::sync::Arc<crate::air_pipeline::Optimized>,
    site: usize,
) -> Result<(usize, Vec<crate::jit_map::SourceRun>)> {
    let air = &opt.ir;
    let header = opt
        .ser
        .block_pcs
        .iter()
        .position(|&pc| pc == site)
        .ok_or_else(|| anyhow!("site pc {site} is not a block start"))?;

    if let Some(reason) = reject_reason(air) {
        bail!("{reason}");
    }
    let bytecode = ctx.bytecode()?;
    let func_idx = ctx
        .func_index(findex)
        .ok_or_else(|| anyhow!("findex {findex} is not a bytecode function"))?;
    let func = &bytecode.functions[func_idx];
    let tf = bytecode.types[func.type_.0]
        .fun
        .as_ref()
        .ok_or_else(|| anyhow!("no function type"))?;
    let ret_kind = bytecode.types[tf.ret.0].kind;

    let mut sig = backend.make_signature();
    sig.params.push(AbiParam::new(types::I64)); // the transfer buffer
    if let Some(ty) = entry_return_class(ret_kind).clif_type() {
        sig.returns.push(AbiParam::new(ty));
    }
    let name = backend.unique_name(findex, &format!("osr_{site}"));
    let mut def = backend
        .new_def(sig, &name)
        .map_err(|e| anyhow!("declare_function({name}): {e}"))?;
    let native_refs = import_natives(backend, ctx, air, &mut def)?;

    // The frame that enters here is exactly the one a later LLVM promote
    // wants to lift out, so the entry polls the same re-tier slots the
    // function's ordinary compile allocated.
    let osr_exits = super::air::retier_state_for(
        findex,
        ctx.program_id(),
        opt,
        ctx.fiber_poll_epoch_address().unwrap_or(0),
        Some(header as u32),
    );
    // Capture before `builder()` takes a mutable borrow of `def`.
    let fcfg = def.frontend_config();
    let chains;
    {
        let mut cg = AirCodegen {
            ctx,
            f: air,
            barrier_free: air::v2::analysis::barrier_free_stores(air),
            skip_barrier: false,
            findex,
            b: def.builder(),
            fcfg,
            vals: vec![None; air.values.len()],
            use_counts: air.use_counts(),
            cells: Vec::new(),
            blocks: vec![None; air.blocks.len()],
            native_refs,
            nargs: 0, // parameters are dead in an OSR body; values come from buf
            ret_class: entry_return_class(ret_kind),
            osr_exits: &osr_exits,
            osr_image_slot: None,
            is_osr: true,
            retier_test_count: None,
            fiber_poll_epoch_slot: None,
            retier_epoch_slot: None,
            outer_headers: Vec::new(),
            pos_chains: Vec::new(),
            pos_index: HashMap::new(),
            vars: Vec::new(),
            var_phis: HashMap::new(),
        };
        cg.run_osr(header)?;
        chains = std::mem::take(&mut cg.pos_chains);
        cg.finish();
    }

    if super::lower::clif_dump_wanted(findex) {
        eprintln!(
            "=== CLIF (osr entry) findex={findex} site={site} ===\n{}",
            def.ctx.func.display()
        );
    }

    let (code, positions) = backend
        .compile_def_with_positions(bead, def, &chains)
        .map_err(|e| anyhow!("osr entry compile: {e}"))?;
    Ok((code as usize, positions))
}

/// Compile a uniform-ABI entry for `findex`: `extern "C" fn(*const i64) -> i64`.
///
/// Rust cannot synthesize a call whose signature it only learns at runtime, so
/// the interpreter's compiled-call bridge is a ladder of fixed arities and
/// refuses anything wider. Cranelift knows the exact signature here, so it
/// emits the unpacking and an ABI-correct call instead — registers or stack,
/// whichever the platform calls for, at any arity.
///
/// The buffer encoding is the inverse of the one `stub_guarded_indirect` uses
/// when compiled code calls *out* through the stub: one 8-byte word per
/// argument, floats as their f64 bit pattern, narrower integers zero-extended.
/// `target` is the address of the already-compiled natural-ABI entry.
pub fn compile_uniform_entry(
    backend: &AshCraneliftBackend,
    ctx: &CraneliftTierContext,
    bead: &std::sync::Arc<beadie::Bead>,
    findex: usize,
    target: usize,
) -> Result<usize> {
    let bytecode = ctx.bytecode()?;
    let func_idx = ctx
        .func_index(findex)
        .ok_or_else(|| anyhow!("findex {findex} is not a bytecode function"))?;
    let func = &bytecode.functions[func_idx];
    let tf = bytecode.types[func.type_.0]
        .fun
        .as_ref()
        .ok_or_else(|| anyhow!("no function type"))?;
    let ret_class = entry_return_class(bytecode.types[tf.ret.0].kind);

    // The callee's real signature, built from the same classes the ordinary
    // entry is compiled with, so the two agree by construction.
    let mut arg_types = Vec::with_capacity(tf.args.len());
    for a in &tf.args {
        let ty = argument_abi_class(ctx.type_kind(a.0)?)
            .clif_type()
            .ok_or_else(|| anyhow!("void argument in uniform entry signature"))?;
        arg_types.push(ty);
    }
    let name = backend.unique_name(findex, "uniform");
    compile_buffer_thunk(
        backend,
        bead,
        &name,
        target,
        &arg_types,
        ret_class.clif_type(),
        Some(findex),
    )
}

/// A buffer-in entry for a native, so the interpreter can call one that takes
/// more words than its register dispatch covers. The compiler lowers the call,
/// so stack arguments, float registers and a platform's packing of narrow
/// stack arguments are the ones compiled code uses. `context` is the host
/// native's leading context word. The buffer holds one word per parameter, and
/// the result is one word, floats as `f64` bits.
pub fn compile_native_thunk(
    backend: &AshCraneliftBackend,
    bead: &std::sync::Arc<beadie::Bead>,
    target: usize,
    context: bool,
    arg_kinds: &[hl::hl_type_kind],
    ret_kind: hl::hl_type_kind,
) -> Result<usize> {
    let mut arg_types = Vec::with_capacity(arg_kinds.len() + 1);
    if context {
        arg_types.push(backend.pointer_type());
    }
    for &kind in arg_kinds {
        arg_types.push(
            argument_abi_class(kind)
                .clif_type()
                .ok_or_else(|| anyhow!("void argument in a native thunk signature"))?,
        );
    }
    let name = backend.unique_name(target, "native_thunk");
    compile_buffer_thunk(
        backend,
        bead,
        &name,
        target,
        &arg_types,
        abi_class(ret_kind).clif_type(),
        None,
    )
}

/// The entry both of the above emit: one parameter, a buffer of 8-byte words,
/// unpacked into `arg_types` for an ABI-correct call to `target`, whose result
/// comes back as one raw word. `dump` names the function for `clif_dump_wanted`.
fn compile_buffer_thunk(
    backend: &AshCraneliftBackend,
    bead: &std::sync::Arc<beadie::Bead>,
    name: &str,
    target: usize,
    arg_types: &[types::Type],
    ret: Option<types::Type>,
    dump: Option<usize>,
) -> Result<usize> {
    let mut sig = backend.make_signature();
    sig.params.push(AbiParam::new(types::I64)); // the argument buffer
    sig.returns.push(AbiParam::new(types::I64)); // always one raw word
    let mut def = backend
        .new_def(sig, name)
        .map_err(|e| anyhow!("declare_function({name}): {e}"))?;

    let mut target_sig = backend.make_signature();
    for &ty in arg_types {
        target_sig.params.push(AbiParam::new(ty));
    }
    if let Some(ty) = ret {
        target_sig.returns.push(AbiParam::new(ty));
    }

    // Capture before `builder()` takes a mutable borrow of `def`.
    let fcfg = def.frontend_config();
    {
        let mut b = def.builder();
        let sig_ref = b.import_signature(target_sig);
        let entry = b.create_block();
        b.append_block_params_for_function_params(entry);
        b.switch_to_block(entry);
        b.seal_block(entry);
        let buf = b.block_params(entry)[0];

        let mut args = Vec::with_capacity(arg_types.len());
        for (i, &ty) in arg_types.iter().enumerate() {
            let off = (i * 8) as i32;
            let v = if ty == types::F32 {
                // Packed as an f64 bit pattern, matching the outbound path.
                let raw = b.ins().load(types::I64, MemFlagsData::trusted(), buf, off);
                let wide = b.ins().bitcast(types::F64, MemFlagsData::new(), raw);
                b.ins().fdemote(types::F32, wide)
            } else {
                // F64 and every integer width load directly: the word holds
                // the f64 bits, and a narrow integer sits in the low bytes.
                b.ins().load(ty, MemFlagsData::trusted(), buf, off)
            };
            args.push(v);
        }

        let addr = b.ins().iconst(types::I64, target as i64);
        let call = b.ins().call_indirect(sig_ref, addr, &args);
        let out = match b.inst_results(call).first().copied() {
            None => b.ins().iconst(types::I64, 0),
            Some(r) => {
                let ty = b.func.dfg.value_type(r);
                if ty == types::F64 {
                    b.ins().bitcast(types::I64, MemFlagsData::new(), r)
                } else if ty == types::F32 {
                    let wide = b.ins().fpromote(types::F64, r);
                    b.ins().bitcast(types::I64, MemFlagsData::new(), wide)
                } else if ty.bits() < 64 {
                    b.ins().uextend(types::I64, r)
                } else {
                    r
                }
            }
        };
        b.ins().return_(&[out]);
        b.finalize(fcfg);
    }

    if let Some(findex) = dump
        && super::lower::clif_dump_wanted(findex)
    {
        eprintln!(
            "=== CLIF (uniform entry) findex={findex} nargs={} ===\n{}",
            arg_types.len(),
            def.ctx.func.display()
        );
    }

    let code = backend
        .compile_def(bead, def)
        .map_err(|e| anyhow!("uniform entry compile: {e}"))?;
    Ok(code as usize)
}

/// Declare every native this function calls, from AIR's own forward
/// declarations. The signature is built out of [`NativeImport`]'s recorded
/// argument and return types, so nothing here re-reads the bytecode's native
/// table.
///
/// [`NativeImport`]: air::v2::module::NativeImport
fn import_natives(
    backend: &AshCraneliftBackend,
    ctx: &CraneliftTierContext,
    air: &AirFunction,
    def: &mut CraneliftFunctionDef,
) -> Result<HashMap<usize, FuncRef>> {
    let mut refs: HashMap<usize, FuncRef> = HashMap::new();
    for imp in air.natives.iter() {
        let Some(native_idx) = ctx.native_index(imp.findex) else {
            continue;
        };
        let mut sig = backend.make_signature();
        if ctx.native_record(native_idx) {
            sig = record_native_signature(backend);
        } else {
            // A host native's context word is its first parameter.
            if ctx.native_context(native_idx) != 0 {
                sig.params.push(AbiParam::new(backend.pointer_type()));
            }
            for a in &imp.args {
                let ty = argument_abi_class(ctx.type_kind(a.0 as usize)?)
                    .clif_type()
                    .ok_or_else(|| anyhow!("void argument to native {}", imp.symbol()))?;
                sig.params.push(AbiParam::new(ty));
            }
            if let Some(ty) = abi_class(ctx.type_kind(imp.ret.0 as usize)?).clif_type() {
                sig.returns.push(AbiParam::new(ty));
            }
        }
        let key = ctx
            .native_symbol_key(native_idx)
            .ok_or_else(|| anyhow!("native {} unresolved", imp.symbol()))?;
        let fref = backend
            .import_function(&key, &sig, &mut def.ctx.func)
            .map_err(|e| anyhow!("import {key}: {e}"))?;
        refs.insert(imp.findex, fref);
    }
    Ok(refs)
}

// ─────────────────────────────────────────────────────────────────────────────
// The emitter
// ─────────────────────────────────────────────────────────────────────────────

struct AirCodegen<'a, 'b> {
    ctx: &'a CraneliftTierContext,
    f: &'a AirFunction,
    /// The stores that need no write barrier (`barrier_free_stores`), and
    /// whether the instruction being emitted is one.
    barrier_free: air::v2::FxHashSet<(usize, usize)>,
    skip_barrier: bool,
    findex: usize,
    b: FunctionBuilder<'b>,
    /// Captured from the def before `builder()` borrows it; `finalize` needs
    /// it to size pointer-width operations.
    fcfg: cranelift_codegen::isa::TargetFrontendConfig,
    /// One CLIF value per AIR value. Most values use their declared machine
    /// representation. An HVOID value that survives de-SSA bookkeeping uses
    /// a zero I64 word; see `has_machine_value`.
    vals: Vec<Option<Value>>,
    /// HVOID normally has no machine representation, but de-SSA cell writes
    /// can still read the destination of a void call. Those bookkeeping uses
    /// receive a zero word so AIR storage remains defined.
    use_counts: Vec<usize>,
    /// One stack slot per AIR cell.
    cells: Vec<StackSlot>,
    /// CLIF block per *reachable* AIR block. Unreachable AIR blocks get none;
    /// `cranelift_frontend` rejects a block that is created and never filled,
    /// and an unreachable block has nothing to fill it with.
    blocks: Vec<Option<Block>>,
    native_refs: HashMap<usize, FuncRef>,
    nargs: usize,
    ret_class: AbiClass,
    /// See [`lower_air_function`]: loop-header re-tier exits.
    osr_exits: &'a HashMap<u32, std::sync::Arc<crate::retier::Site>>,
    osr_image_slot: Option<StackSlot>,
    is_osr: bool,
    retier_test_count: Option<StackSlot>,
    /// Last runtime poll generation handled by this compiled activation.
    fiber_poll_epoch_slot: Option<StackSlot>,
    /// The generation the re-tier exits have looked at, kept apart from the slot above because
    /// the poll at any header advances that one: a bump another loop's poll handled first must
    /// still send the header with the exit to look at its site.
    retier_epoch_slot: Option<StackSlot>,
    /// Headers of loops that no other loop encloses: the only ones that count.
    /// An enclosed header's iterations are work its outer header already
    /// reports, and counting them would tax the tight inner loops.
    outer_headers: Vec<bool>,
    /// The frames behind each srcloc this body sets, indexed by srcloc minus
    /// one: a `Pos` marker becomes `SourceLoc::new(index + 1)`, and the
    /// emitted runs are mapped back through this table.
    pos_chains: Vec<&'static [crate::jit_map::SourceFrame]>,
    /// Chains already built, so a position the body returns to reuses its
    /// srcloc.
    pos_index: HashMap<(u32, u32, Option<u32>), u32>,
    /// A variable for each value an OSR entry reaches by two ways (see
    /// [`AirCodegen::run_osr`]); empty everywhere else. Its CLIF value is
    /// looked up where it is read, so `vals` holds one only while an
    /// instruction that reads or defines it is being emitted.
    vars: Vec<Option<Variable>>,
    /// The block parameter of each phi whose value is a variable, until its
    /// block is emitted and records it there.
    var_phis: HashMap<ValueId, Value>,
}

/// Immediate dominators over the blocks of `order`, a reverse postorder whose
/// first block is the root (Cooper, Harvey and Kennedy). Blocks outside it
/// hold `usize::MAX`; the root holds itself.
fn region_idoms(f: &AirFunction, order: &[BlockId]) -> Vec<usize> {
    let n = f.blocks.len();
    let mut rpo = vec![usize::MAX; n];
    for (i, b) in order.iter().enumerate() {
        rpo[b.idx()] = i;
    }
    let mut preds: Vec<Vec<usize>> = vec![Vec::new(); n];
    for &b in order {
        for s in f.blocks[b.idx()].term.successors() {
            if rpo[s.idx()] != usize::MAX {
                preds[s.idx()].push(b.idx());
            }
        }
    }
    let intersect = |idom: &[usize], mut a: usize, mut b: usize| -> usize {
        while a != b {
            while rpo[a] > rpo[b] {
                a = idom[a];
            }
            while rpo[b] > rpo[a] {
                b = idom[b];
            }
        }
        a
    };
    let root = order[0].idx();
    let mut idom = vec![usize::MAX; n];
    idom[root] = root;
    let mut changed = true;
    while changed {
        changed = false;
        for &b in order.iter().skip(1) {
            let mut new = usize::MAX;
            for &p in &preds[b.idx()] {
                if idom[p] == usize::MAX {
                    continue;
                }
                new = if new == usize::MAX {
                    p
                } else {
                    intersect(&idom, p, new)
                };
            }
            if new != idom[b.idx()] {
                idom[b.idx()] = new;
                changed = true;
            }
        }
    }
    idom
}

impl AirCodegen<'_, '_> {
    fn run(&mut self) -> Result<()> {
        self.open_srclocs();
        let order = self.reverse_postorder();

        for &bid in &order {
            let blk = self.b.create_block();
            self.blocks[bid.idx()] = Some(blk);
        }

        // Phis become block parameters, in the order the block lists them.
        // Every jump into the block supplies its arguments in that same order.
        for &bid in &order {
            let blk = self.blocks[bid.idx()].expect("block in order has a CLIF block");
            for pi in 0..self.f.blocks[bid.idx()].phis.len() {
                let dst = self.f.blocks[bid.idx()].phis[pi].dst;
                // A void phi (AIR merges void call results across arms) has
                // no machine representation and no legal use; it gets no
                // block parameter. This was mandelbrot's whole bottleneck:
                // declining the kernel for it closed the Cranelift OSR door,
                // and the loop interpreted while a promote-sized LLVM
                // compile ran.
                if !self.has_machine_value(dst) {
                    continue;
                }
                let ty = self.value_clif_ty(dst)?;
                let v = self.b.append_block_param(blk, ty);
                self.vals[dst.idx()] = Some(v);
            }
        }

        let entry = self.blocks[0].ok_or_else(|| anyhow!("entry block is unreachable"))?;
        self.b.append_block_params_for_function_params(entry);
        self.b.switch_to_block(entry);

        self.bind_entry()?;

        let poll_headers = self.fiber_poll_headers();
        if poll_headers.iter().any(|poll| *poll) {
            self.init_fiber_poll_epoch()?;
        }

        self.init_retier_test_counter();
        for &bid in &order {
            let blk = self.blocks[bid.idx()].expect("block in order has a CLIF block");
            if bid.0 != 0 {
                self.b.switch_to_block(blk);
            }
            self.emit_header_polls(bid, poll_headers[bid.idx()])?;
            for ii in 0..self.f.blocks[bid.idx()].instrs.len() {
                let instr = self.f.blocks[bid.idx()].instrs[ii].clone();
                self.skip_barrier = self.barrier_free.contains(&(bid.idx(), ii));
                self.emit(&instr)
                    .with_context(|| format!("AIR b{} instruction {}: {instr:?}", bid.0, ii))?;
                self.skip_barrier = false;
            }
            let term = self.f.blocks[bid.idx()].term.clone();
            self.emit_term(bid, &term)
                .with_context(|| format!("AIR b{} terminator: {term:?}", bid.0))?;
        }
        self.b.seal_all_blocks();
        Ok(())
    }

    fn osr_image_slot(&mut self) -> StackSlot {
        if let Some(slot) = self.osr_image_slot {
            return slot;
        }
        let count = self
            .osr_exits
            .values()
            .map(|s| s.layout.slots.len())
            .max()
            .unwrap_or(1)
            .max(1);
        let slot = self.b.create_sized_stack_slot(StackSlotData::new(
            StackSlotKind::ExplicitSlot,
            (count * 8) as u32,
            3,
        ));
        self.osr_image_slot = Some(slot);
        slot
    }

    fn init_retier_test_counter(&mut self) {
        if crate::retier::test_after().is_none() || self.osr_exits.is_empty() {
            return;
        }
        let slot =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let zero = self.b.ins().iconst(types::I64, 0);
        self.b.ins().stack_store(types::I64, zero, slot, 0);
        self.retier_test_count = Some(slot);
    }

    /// The polls a loop header carries: the fiber poll, and the re-tier
    /// exit when this header has a site. The site is checked from the fiber
    /// poll's cold edge -- publishing a target bumps the fiber epoch, so the
    /// loop reaches it once -- and costs the iteration nothing; a header
    /// with no fiber poll, or a test that counts polls, checks it directly.
    fn emit_header_polls(&mut self, bid: air::v2::ir::BlockId, fiber_poll: bool) -> Result<()> {
        let site = self
            .osr_exits
            .get(&bid.0)
            .cloned()
            .filter(|site| self.retier_exit_available(site));
        let folded = fiber_poll && self.retier_test_count.is_none();
        let folded = site
            .as_ref()
            .filter(|s| folded && s.folds_into_fiber_poll())
            .cloned();
        if let Some(site) = site.as_ref().filter(|_| folded.is_none()) {
            self.emit_retier_poll(site)?;
        }
        if fiber_poll {
            // A loop with an induction variable polls once per strip: the
            // low bits of the header phi are tested first, and every other
            // iteration skips the poll. The phi is a block parameter here,
            // so the test costs the iteration an `and` and a branch.
            let strip = self
                .f
                .strip_tests
                .iter()
                .find(|t| t.header == bid)
                .map(|t| t.phi)
                .filter(|_| self.retier_test_count.is_none());
            match strip {
                Some(phi) => {
                    let iv = self.get(phi)?;
                    let low = self
                        .b
                        .ins()
                        .band_imm(iv, i64::from(air::v2::passes::stripmine::STRIP - 1));
                    let poll = self.b.create_block();
                    let body = self.b.create_block();
                    // Cold, so the common iteration falls through to the
                    // body rather than jumping over the poll.
                    self.b.set_cold_block(poll);
                    self.b.ins().brif(low, body, &[], poll, &[]);
                    self.b.switch_to_block(poll);
                    self.emit_loop_tick(bid, i64::from(air::v2::passes::stripmine::STRIP))?;
                    self.emit_fiber_poll(folded.as_ref())?;
                    self.b.ins().jump(body, &[]);
                    self.b.switch_to_block(body);
                }
                None => {
                    self.emit_loop_tick(bid, 1)?;
                    self.emit_fiber_poll(folded.as_ref())?;
                }
            }
        }
        Ok(())
    }

    /// Count `weight` iterations of an outermost loop toward the function's
    /// promotion, and report the function once the total reaches the
    /// threshold. Compiled callers do not tick the callee, so a function
    /// called seldom but looping long would otherwise never be proposed for
    /// the top tier. The count lives in memory: only outermost headers tick,
    /// so it is not on a tight loop's critical path, and no value stays live
    /// across the function.
    fn emit_loop_tick(&mut self, bid: air::v2::ir::BlockId, weight: i64) -> Result<()> {
        let Some(hot) = self.ctx.loop_hot() else {
            return Ok(());
        };
        if !self.outer_headers.get(bid.idx()).copied().unwrap_or(false)
            || self.retier_test_count.is_some()
        {
            return Ok(());
        }
        let counter = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.loop_counter(self.findex) as i64);
        let n = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::new(), counter, 0);
        let n = self.b.ins().iadd_imm(n, weight);
        self.b.ins().store(MemFlagsData::new(), n, counter, 0);
        let due = self
            .b
            .ins()
            .icmp_imm(IntCC::UnsignedGreaterThanOrEqual, n, hot.threshold as i64);
        let report = self.b.create_block();
        let body = self.b.create_block();
        self.b.set_cold_block(report);
        self.b.ins().brif(due, report, &[], body, &[]);
        self.b.switch_to_block(report);
        let zero = self.b.ins().iconst(types::I64, 0);
        self.b.ins().store(MemFlagsData::new(), zero, counter, 0);
        let mut sig = Signature::new(self.ctx.call_conv());
        sig.params
            .extend([AbiParam::new(types::I64), AbiParam::new(types::I64)]);
        let sig = self.b.import_signature(sig);
        let hook = self.b.ins().iconst(types::I64, hot.hook as i64);
        let arg = self.b.ins().iconst(types::I64, hot.arg as i64);
        let findex = self.b.ins().iconst(types::I64, self.findex as i64);
        self.b.ins().call_indirect(sig, hook, &[arg, findex]);
        self.b.ins().jump(body, &[]);
        self.b.switch_to_block(body);
        Ok(())
    }

    /// Whether every slot the exit must write has a value here. Values bound
    /// by the OSR prologue are legitimate sources; original AIR dominance
    /// alone does not describe the emitted entry's definitions.
    fn retier_exit_available(&self, site: &crate::retier::Site) -> bool {
        use crate::retier::Input;
        if !std::ptr::eq(self.f, &site.layout.air.ir) {
            return false;
        }
        for slot in &site.layout.slots {
            if let Input::Value(v) = slot.input {
                if !self.is_void(v) && self.vals[v.idx()].is_none() {
                    if std::env::var_os("ASH_OSR_LOG").is_some() {
                        eprintln!(
                            "[retier] exit refused layout={} unavailable v{}",
                            site.layout.id, v.0
                        );
                    }
                    return false;
                }
            }
        }
        true
    }

    /// Check the site on every iteration and leave through its exit.
    fn emit_retier_poll(&mut self, site: &std::sync::Arc<crate::retier::Site>) -> Result<()> {
        let body = self.b.create_block();
        let target = if let Some(counter) = self.retier_test_count {
            let mut sig = Signature::new(self.ctx.call_conv());
            sig.params
                .extend([AbiParam::new(types::I64), AbiParam::new(types::I64)]);
            sig.returns.push(AbiParam::new(types::I64));
            let sig = self.b.import_signature(sig);
            let helper = self
                .b
                .ins()
                .iconst(types::I64, crate::retier::test_poll as *const () as i64);
            let site_ptr = self
                .b
                .ins()
                .iconst(types::I64, std::sync::Arc::as_ptr(site) as i64);
            let count_ptr = self.b.ins().stack_addr(types::I64, counter, 0);
            let call = self
                .b
                .ins()
                .call_indirect(sig, helper, &[site_ptr, count_ptr]);
            self.b.inst_results(call)[0]
        } else {
            let addr = self.b.ins().iconst(types::I64, site.address() as i64);
            self.b
                .ins()
                .atomic_load(types::I64, MemFlagsData::trusted(), addr)
        };
        let exit = self.b.create_block();
        self.b.set_cold_block(exit);
        self.b.ins().brif(target, exit, &[], body, &[]);
        self.fill_retier_exit(site, target, exit)?;
        self.b.switch_to_block(body);
        Ok(())
    }

    /// Fill `exit`, the cold block that spills the snapshot and tail-calls
    /// `target`. The block that branches to it must already be filled: the
    /// frontend refuses to leave a block that has no terminator.
    fn fill_retier_exit(
        &mut self,
        site: &std::sync::Arc<crate::retier::Site>,
        target: Value,
        exit: Block,
    ) -> Result<()> {
        use crate::retier::Input;
        self.b.switch_to_block(exit);
        let image = self.osr_image_slot();
        for (index, slot) in site.layout.slots.iter().enumerate() {
            let value = match slot.input {
                Input::Value(v) if self.is_void(v) => self.b.ins().iconst(types::I64, 0),
                Input::Value(v) => self.get(v)?,
                Input::Cell(c) => {
                    let ty = self.cell_clif_ty(slot.ty)?;
                    self.b
                        .ins()
                        .stack_load(types::I64, ty, self.cells[c.idx()], 0)
                }
            };
            // Completely initialized words, floats preserved as raw bits.
            let ty = self.b.func.dfg.value_type(value);
            let bits = if ty.is_float() {
                let int = if ty == types::F32 {
                    types::I32
                } else {
                    types::I64
                };
                self.b.ins().bitcast(int, MemFlagsData::new(), value)
            } else {
                value
            };
            let bits = if self.b.func.dfg.value_type(bits).bits() < 64 {
                self.b.ins().uextend(types::I64, bits)
            } else {
                bits
            };
            self.b
                .ins()
                .stack_store(types::I64, bits, image, (index * 8) as i32);
        }
        if std::env::var_os("ASH_OSR_LOG").is_some() {
            let mut sig = Signature::new(self.ctx.call_conv());
            sig.params
                .extend([AbiParam::new(types::I64), AbiParam::new(types::I64)]);
            let sig = self.b.import_signature(sig);
            let helper = self.b.ins().iconst(
                types::I64,
                crate::retier::record_transfer as *const () as i64,
            );
            let id = self.b.ins().iconst(types::I64, site.layout.id as i64);
            let kind = self.b.ins().iconst(types::I64, self.is_osr as i64);
            self.b.ins().call_indirect(sig, helper, &[id, kind]);
        }
        let mut sig = Signature::new(self.ctx.call_conv());
        sig.params.push(AbiParam::new(types::I64));
        if let Some(ty) = self.ret_class.clif_type() {
            sig.returns.push(AbiParam::new(ty));
        }
        let sig = self.b.import_signature(sig);
        let buf = self.b.ins().stack_addr(types::I64, image, 0);
        let call = self.b.ins().call_indirect(sig, target, &[buf]);
        let results = self.b.inst_results(call).to_vec();
        self.b.ins().return_(&results);
        Ok(())
    }

    /// Consume the builder — this is what runs cranelift-frontend's own
    /// block and seal invariant checks.
    fn finish(self) {
        self.b.finalize(self.fcfg);
    }

    /// Establish the srcloc base before any instruction is built.
    ///
    /// Cranelift stores each instruction's srcloc RELATIVE to the first one
    /// it sees, and a loc below that base wraps to "no location". Every
    /// position minted later is above this sentinel, whose own runs carry no
    /// frames and are dropped when the map is read back.
    fn open_srclocs(&mut self) {
        if self.pos_chains.is_empty() {
            self.pos_chains.push(&[]);
            self.b.set_srcloc(SourceLoc::new(1));
        }
    }

    /// The srcloc for a position, minting its frame chain on first use.
    ///
    /// Cranelift reserves all-ones for "no location", and 0 is kept for the
    /// same meaning on the way back, so the table index is offset by one;
    /// index 1 is the sentinel base, see [`Self::open_srclocs`]. The chain
    /// is the position in the function it was written in, then the call
    /// that inlined it into each enclosing function, out to this body's own;
    /// see [`Function::inline_sites`](air::v2::ir::Function).
    fn srcloc_for(&mut self, file: u32, line: u32, site: Option<u32>) -> u32 {
        if let Some(&loc) = self.pos_index.get(&(file, line, site)) {
            return loc;
        }
        self.open_srclocs();
        let root = self.findex as u32;
        let sites = &self.f.inline_sites;
        let callee_of = |s: Option<u32>| match s {
            Some(i) => sites
                .get(i as usize)
                .map(|st| st.callee)
                .filter(|c| *c != u32::MAX)
                .unwrap_or(root),
            None => root,
        };
        let mut frames = vec![crate::jit_map::SourceFrame {
            findex: callee_of(site),
            file,
            line,
        }];
        let mut cur = site;
        while let Some(i) = cur {
            let Some(st) = sites.get(i as usize) else {
                break;
            };
            frames.push(crate::jit_map::SourceFrame {
                findex: callee_of(st.parent),
                file: st.file,
                line: st.line,
            });
            cur = st.parent;
        }
        let chain: &'static [crate::jit_map::SourceFrame] = Box::leak(frames.into_boxed_slice());
        self.pos_chains.push(chain);
        let loc = self.pos_chains.len() as u32;
        self.pos_index.insert((file, line, site), loc);
        loc
    }

    /// Emit an ON-STACK-REPLACEMENT entry: `fn(buf: *mut u64) -> ret`.
    ///
    /// `buf` is the interpreter's transfer buffer — one 64-bit slot per HL
    /// register, floats as raw bits (`value_to_i64`). The entry block loads
    /// every value that is live into the region reachable from `header`,
    /// initializes the cells the same way, and jumps to the header supplying
    /// its phi arguments from the same buffer (a phi's destination register
    /// IS its de-SSA slot, which is what makes that correct). Blocks the
    /// header cannot reach are never emitted.
    ///
    /// SSA soundness: a value defined before the loop and used inside it has
    /// no definition in the emitted subgraph, so every such value is
    /// re-defined in the entry block by a load — and the entry block
    /// dominates everything emitted, which restores the dominance the
    /// original definition provided.
    fn run_osr(&mut self, header: usize) -> Result<()> {
        self.open_srclocs();
        let order = self.rpo_from(header);

        for &bid in &order {
            let blk = self.b.create_block();
            self.blocks[bid.idx()] = Some(blk);
        }
        let (live_in, split) = self.osr_value_flow(&order);
        for &bid in &order {
            let blk = self.blocks[bid.idx()].expect("block in order has a CLIF block");
            for pi in 0..self.f.blocks[bid.idx()].phis.len() {
                let dst = self.f.blocks[bid.idx()].phis[pi].dst;
                if !self.has_machine_value(dst) {
                    continue; // no machine representation — see run()
                }
                let ty = self.value_clif_ty(dst)?;
                let v = self.b.append_block_param(blk, ty);
                if split[dst.idx()] {
                    self.var_phis.insert(dst, v);
                } else {
                    self.vals[dst.idx()] = Some(v);
                }
            }
        }

        let entry = self.b.create_block();
        self.b.append_block_params_for_function_params(entry);
        self.b.switch_to_block(entry);
        let buf = self.b.block_params(entry)[0];
        self.init_retier_test_counter();

        let poll_headers = self.fiber_poll_headers();
        if poll_headers.iter().any(|poll| *poll) {
            self.init_fiber_poll_epoch()?;
        }

        // Cells are registers too; their current values are in the buffer.
        for ci in 0..self.f.cells.len() {
            let cell = self.f.cells[ci].clone();
            let ty = self.cell_clif_ty(cell.ty)?;
            let slot = self.b.create_sized_stack_slot(StackSlotData::new(
                StackSlotKind::ExplicitSlot,
                8,
                3,
            ));
            self.cells.push(slot);
            let v = self.load_osr_slot(buf, cell.reg, ty)?;
            self.b.ins().stack_store(types::I64, v, slot, 0);
        }

        // Values the region reads but does not define arrive through the
        // buffer: `buf[value_reg(v)]` is what the interpreter's register held
        // at the transfer point, which is de-SSA truth for every value whose
        // definition the header-entry path bypasses.
        //
        // A value the region DOES define can be read where that definition
        // does not dominate, when the header sits in an outer loop whose body
        // makes it: the first pass through the header has the buffer's value,
        // later ones the definition's. Such a value is a variable, and the
        // frontend places the phis.
        self.vars = vec![None; self.f.values.len()];
        for v in 0..self.f.values.len() {
            let vid = ValueId(v as u32);
            if !(live_in[v] || split[v]) || !self.has_machine_value(vid) {
                continue;
            }
            // A constant's definition is its value wherever it is read:
            // materialize it rather than load the buffer's copy, so the
            // divisor and multiplier peepholes still see a literal.
            let value = if let Some(c) = self.emit_constant_def(vid)? {
                c
            // A pointer to a cell names the cell of the frame it is read in,
            // and the buffer holds the interpreter's.
            } else if let Some(c) = self.emit_cell_ref_def(vid)? {
                c
            } else {
                let ty = self.value_clif_ty(vid)?;
                let reg = self.f.value_reg(vid);
                self.load_osr_slot(buf, reg, ty)?
            };
            if split[v] {
                let var = self.b.declare_var(self.value_clif_ty(vid)?);
                self.b.def_var(var, value);
                self.vars[v] = Some(var);
            } else {
                self.vals[v] = Some(value);
            }
        }

        // Into the header, phi args from the buffer.
        let mut args: Vec<BlockArg> = Vec::new();
        for phi in &self.f.blocks[header].phis {
            if !self.has_machine_value(phi.dst) {
                continue; // void phis have no block parameter
            }
            let ty = self.value_clif_ty(phi.dst)?;
            let reg = self.f.value_reg(phi.dst);
            let v = self.load_osr_slot(buf, reg, ty)?;
            args.push(BlockArg::Value(v));
        }
        let hblk = self.blocks[header].expect("header emitted");
        self.b.ins().jump(hblk, &args);

        for &bid in &order {
            let blk = self.blocks[bid.idx()].expect("block in order has a CLIF block");
            self.b.switch_to_block(blk);
            for pi in 0..self.f.blocks[bid.idx()].phis.len() {
                let dst = self.f.blocks[bid.idx()].phis[pi].dst;
                if let (Some(param), Some(Some(var))) =
                    (self.var_phis.remove(&dst), self.vars.get(dst.idx()).copied())
                {
                    self.b.def_var(var, param);
                }
            }
            let exit_inputs = self.exit_inputs(bid);
            self.refresh(&exit_inputs);
            self.emit_header_polls(bid, poll_headers[bid.idx()])?;
            self.forget(&exit_inputs);
            for ii in 0..self.f.blocks[bid.idx()].instrs.len() {
                let instr = self.f.blocks[bid.idx()].instrs[ii].clone();
                let uses = instr.uses();
                self.refresh(&uses);
                self.skip_barrier = self.barrier_free.contains(&(bid.idx(), ii));
                self.emit(&instr)?;
                self.skip_barrier = false;
                if let Some(dst) = instr.dst() {
                    self.publish(dst);
                    self.forget(&[dst]);
                }
                self.forget(&uses);
            }
            let term = self.f.blocks[bid.idx()].term.clone();
            let mut uses = term.uses();
            for succ in term.successors() {
                if succ.idx() < self.blocks.len() && self.blocks[succ.idx()].is_some() {
                    for phi in &self.f.blocks[succ.idx()].phis {
                        if let Some((_, v)) = phi.incoming.iter().find(|(p, _)| *p == bid) {
                            uses.push(*v);
                        }
                    }
                }
            }
            self.refresh(&uses);
            self.emit_term(bid, &term)?;
            self.forget(&uses);
        }
        self.b.seal_all_blocks();
        Ok(())
    }

    /// Rebind each of `values` that is a variable to what it holds here.
    fn refresh(&mut self, values: &[ValueId]) {
        for v in values {
            if let Some(Some(var)) = self.vars.get(v.idx()).copied() {
                self.vals[v.idx()] = Some(self.b.use_var(var));
            }
        }
    }

    /// Unbind each of `values` that is a variable, so a read that was not
    /// refreshed fails to compile rather than reading a value from another
    /// block.
    fn forget(&mut self, values: &[ValueId]) {
        for v in values {
            if matches!(self.vars.get(v.idx()), Some(Some(_))) {
                self.vals[v.idx()] = None;
            }
        }
    }

    /// Record the value just defined for `v` in its variable, when it has one.
    fn publish(&mut self, v: ValueId) {
        if let Some(Some(var)) = self.vars.get(v.idx()).copied() {
            if let Some(value) = self.vals[v.idx()] {
                self.b.def_var(var, value);
            }
            self.vals[v.idx()] = None;
        }
    }

    /// The values a re-tier exit at `bid` writes out of the frame.
    fn exit_inputs(&self, bid: BlockId) -> Vec<ValueId> {
        use crate::retier::Input;
        let Some(site) = self.osr_exits.get(&bid.0) else {
            return Vec::new();
        };
        site.layout
            .slots
            .iter()
            .filter_map(|slot| match slot.input {
                Input::Value(v) => Some(v),
                Input::Cell(_) => None,
            })
            .collect()
    }

    /// How the values of an OSR region reach their reads, for the blocks of
    /// `order` (a reverse postorder from the header).
    ///
    /// The first vector marks a value defined outside the region and read in
    /// it. The second marks a value defined inside it and read where that
    /// definition does not dominate, in the region's own flow graph rooted at
    /// the header: the entry reaches the read without passing the definition.
    fn osr_value_flow(&self, order: &[BlockId]) -> (Vec<bool>, Vec<bool>) {
        let nvals = self.f.values.len();
        let idom = region_idoms(self.f, order);
        let dominates = |a: usize, mut b: usize| -> bool {
            loop {
                if a == b {
                    return true;
                }
                let up = idom[b];
                if up == b || up == usize::MAX {
                    return false;
                }
                b = up;
            }
        };

        // Where each value is defined: the block, and the instruction index
        // (-1 for a phi, which is defined on entry to its block).
        let mut def_at: Vec<Option<(usize, i64)>> = vec![None; nvals];
        for &bid in order {
            let blk = &self.f.blocks[bid.idx()];
            for phi in &blk.phis {
                def_at[phi.dst.idx()] = Some((bid.idx(), -1));
            }
            for (ii, i) in blk.instrs.iter().enumerate() {
                if let Some(d) = i.dst() {
                    def_at[d.idx()] = Some((bid.idx(), ii as i64));
                }
            }
        }

        let mut live_in = vec![false; nvals];
        let mut split = vec![false; nvals];
        let mut read = |u: ValueId, block: usize, at: i64| match def_at[u.idx()] {
            None => live_in[u.idx()] = true,
            Some((db, di)) => {
                let ok = if db == block {
                    di < at
                } else {
                    dominates(db, block)
                };
                if !ok {
                    split[u.idx()] = true;
                }
            }
        };
        for &bid in order {
            let blk = &self.f.blocks[bid.idx()];
            for (ii, i) in blk.instrs.iter().enumerate() {
                for u in i.uses() {
                    read(u, bid.idx(), ii as i64);
                }
            }
            for u in blk.term.uses() {
                read(u, bid.idx(), i64::MAX);
            }
            for succ in blk.term.successors() {
                if succ.idx() < self.blocks.len() && self.blocks[succ.idx()].is_some() {
                    for phi in &self.f.blocks[succ.idx()].phis {
                        if let Some((_, v)) = phi.incoming.iter().find(|(p, _)| *p == bid) {
                            read(*v, bid.idx(), i64::MAX);
                        }
                    }
                }
            }
        }
        (live_in, split)
    }

    /// Mark every natural AIR V2 loop header. Polling all headers, rather
    /// than only loops that contain calls, is required for a tight numeric
    /// loop to make progress alongside timers and sibling Haxe threads.
    fn fiber_poll_headers(&self) -> Vec<bool> {
        let cfg = air::v2::CfgInfo::build(self.f);
        let loops = air::v2::LoopForest::analyze(self.f, &cfg);
        let mut headers = vec![false; self.f.blocks.len()];
        for lp in &loops.loops {
            headers[lp.header.idx()] = true;
        }
        headers
    }

    fn init_fiber_poll_epoch(&mut self) -> Result<()> {
        let slot =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let epoch_addr = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.fiber_poll_epoch_address()? as i64);
        let initial = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::new(), epoch_addr, 0);
        self.b.ins().stack_store(types::I64, initial, slot, 0);
        self.fiber_poll_epoch_slot = Some(slot);
        let site_slot =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        self.b.ins().stack_store(types::I64, initial, site_slot, 0);
        self.retier_epoch_slot = Some(site_slot);
        if self.ctx.loop_hot().is_some() {
            let cfg = air::v2::CfgInfo::build(self.f);
            let loops = air::v2::LoopForest::analyze(self.f, &cfg);
            let mut outer = vec![false; self.f.blocks.len()];
            for lp in &loops.loops {
                if lp.parent.is_none() {
                    outer[lp.header.idx()] = true;
                }
            }
            self.outer_headers = outer;
        }
        Ok(())
    }

    /// Event-driven cooperative safe point inserted directly into the AIR V2
    /// CFG. Ordinary iterations only compare the runtime's poll generation;
    /// the cold helper edge runs when work, a timer quantum, or GC asks for it.
    fn emit_fiber_poll(
        &mut self,
        retier: Option<&std::sync::Arc<crate::retier::Site>>,
    ) -> Result<()> {
        let slot = self
            .fiber_poll_epoch_slot
            .ok_or_else(|| anyhow!("fiber poll epoch was not initialized"))?;
        let poll = self.b.create_block();
        let body = self.b.create_block();
        self.b.set_cold_block(poll);

        let handled = self.b.ins().stack_load(types::I64, types::I64, slot, 0);
        let epoch_addr = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.fiber_poll_epoch_address()? as i64);
        let current = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::new(), epoch_addr, 0);
        let mut due = self.b.ins().icmp(IntCC::NotEqual, current, handled);
        // A header with an exit is also due when the generation moved since it last looked at
        // its site, whoever handled the poll.
        let site_slot = retier.and(self.retier_epoch_slot);
        if let Some(site_slot) = site_slot {
            let looked = self.b.ins().stack_load(types::I64, types::I64, site_slot, 0);
            let behind = self.b.ins().icmp(IntCC::NotEqual, current, looked);
            due = self.b.ins().bor(due, behind);
        }
        self.b.ins().brif(due, poll, &[], body, &[]);

        self.b.switch_to_block(poll);
        self.b.ins().stack_store(types::I64, current, slot, 0);
        if let Some(site_slot) = site_slot {
            self.b.ins().stack_store(types::I64, current, site_slot, 0);
        }
        let sig_ref = self
            .b
            .import_signature(Signature::new(self.ctx.call_conv()));
        let target = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.fiber_poll_helper()? as i64);
        self.b.ins().call_indirect(sig_ref, target, &[]);
        if let Some(site) = retier {
            let addr = self.b.ins().iconst(types::I64, site.address() as i64);
            let target = self
                .b
                .ins()
                .atomic_load(types::I64, MemFlagsData::trusted(), addr);
            let exit = self.b.create_block();
            self.b.set_cold_block(exit);
            self.b.ins().brif(target, exit, &[], body, &[]);
            self.fill_retier_exit(site, target, exit)?;
        } else {
            self.b.ins().jump(body, &[]);
        }

        self.b.switch_to_block(body);
        Ok(())
    }

    /// One typed load from the transfer buffer. Slot `reg` holds the
    /// register's value as the interpreter marshaled it: floats as raw f64
    /// bits (so an F64 load reads them back exactly), integers
    /// sign-extended, pointers as-is.
    fn load_osr_slot(&mut self, buf: Value, reg: u32, ty: Type) -> Result<Value> {
        let off = (reg as i32) * 8;
        if ty == types::F64 {
            return Ok(self
                .b
                .ins()
                .load(types::F64, MemFlagsData::trusted(), buf, off));
        }
        if ty == types::F32 {
            // The buffer holds an f32 register as the f64 it widens to, which
            // the interpreter has already rounded to f32: narrowing is exact.
            let wide = self
                .b
                .ins()
                .load(types::F64, MemFlagsData::trusted(), buf, off);
            return Ok(self.b.ins().fdemote(types::F32, wide));
        }
        let wide = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), buf, off);
        self.coerce(wide, ty, Widen::Signed)
    }

    /// Blocks reachable from the entry, in reverse postorder.
    ///
    /// RPO is what makes a single forward pass legal: every value a
    /// non-phi use reads is defined in a block that dominates the use, and
    /// every dominator precedes its dominatee here. Phi arguments are read at
    /// the *predecessor's* terminator, which the same argument covers.
    fn reverse_postorder(&self) -> Vec<BlockId> {
        self.rpo_from(0)
    }

    /// Reverse postorder over the blocks reachable from `seed`. The OSR
    /// entry path seeds at a loop header instead of block 0, and everything
    /// the header cannot reach is simply never emitted.
    fn rpo_from(&self, seed: usize) -> Vec<BlockId> {
        let n = self.f.blocks.len();
        let mut seen = vec![false; n];
        let mut post: Vec<BlockId> = Vec::with_capacity(n);
        // Iterative DFS: (block, next successor index).
        let mut stack: Vec<(usize, usize)> = vec![(seed, 0)];
        seen[seed] = true;
        while let Some((b, si)) = stack.pop() {
            let succs = self.f.blocks[b].term.successors();
            if si < succs.len() {
                stack.push((b, si + 1));
                let s = succs[si].idx();
                if s < n && !seen[s] {
                    seen[s] = true;
                    stack.push((s, 0));
                }
            } else {
                post.push(BlockId(b as u32));
            }
        }
        post.reverse();
        post
    }

    /// Bind function parameters and give every cell its initial contents.
    ///
    /// A cell backing an *argument* register must be seeded from the incoming
    /// parameter. AIR emits no `Param` for a pinned register — the serialize
    /// path does not need one, because there the register is the storage — so
    /// a backend that puts cells in stack slots and skips this reads a zero
    /// where the argument should be.
    fn bind_entry(&mut self) -> Result<()> {
        let entry = self.blocks[0].expect("entry exists");
        let params: Vec<Value> = self.b.block_params(entry).to_vec();

        for (ci, cell) in self.f.cells.iter().enumerate() {
            let ty = self.cell_clif_ty(cell.ty)?;
            let slot = self.b.create_sized_stack_slot(StackSlotData::new(
                StackSlotKind::ExplicitSlot,
                8,
                3,
            ));
            self.cells.push(slot);
            let init = if (cell.reg as usize) < self.nargs {
                let p = params[cell.reg as usize];
                let widen = widen_of(self.ctx.type_kind(cell.ty.0 as usize)?);
                self.coerce(p, ty, widen)?
            } else if ty.is_float() {
                self.b.ins().f64const(0.0)
            } else {
                self.b.ins().iconst(ty, 0)
            };
            debug_assert_eq!(ci + 1, self.cells.len());
            self.b.ins().stack_store(types::I64, init, slot, 0);
        }
        Ok(())
    }

    // ── Type and value plumbing ─────────────────────────────────────────────

    fn clif_ty(&self, tr: AirTypeRef) -> Result<Type> {
        abi_class(self.ctx.type_kind(tr.0 as usize)?)
            .clif_type()
            .ok_or_else(|| anyhow!("type {} has no machine type", tr.0))
    }

    /// Trap exception registers are typed HVOID in some bytecode even though
    /// the trap edge writes a `vdynamic*` into them before the handler reads
    /// the cell. Values of HVOID still have no representation; only pinned
    /// storage needs this word-shaped escape hatch.
    fn cell_clif_ty(&self, tr: AirTypeRef) -> Result<Type> {
        Ok(abi_class(self.ctx.type_kind(tr.0 as usize)?)
            .clif_type()
            .unwrap_or(types::I64))
    }

    fn value_clif_ty(&self, v: ValueId) -> Result<Type> {
        if self.is_void(v) && self.use_counts[v.idx()] != 0 {
            return Ok(types::I64);
        }
        let lane = self.clif_ty(self.f.value_ty(v))?;
        // A vector value's machine type is its element type by its lane
        // count. `ValueData.lanes` is 1 for everything the vectorizer has not
        // widened, so this is the scalar answer everywhere else.
        match self.f.value_lanes(v) {
            0 | 1 => Ok(lane),
            n => lane
                .by(n as u32)
                .ok_or_else(|| anyhow!("no CLIF vector type for {n} lanes of {lane}")),
        }
    }

    fn class_of(&self, v: ValueId) -> Result<AbiClass> {
        Ok(abi_class(
            self.ctx.type_kind(self.f.value_ty(v).0 as usize)?,
        ))
    }

    fn is_void(&self, v: ValueId) -> bool {
        self.ctx
            .type_kind(self.f.value_ty(v).0 as usize)
            .map(|k| abi_class(k) == AbiClass::Void)
            .unwrap_or(false)
    }

    /// HVOID is normally representation-less. AIR V2 can nevertheless keep
    /// a void call result alive long enough to write its de-SSA cell (notably
    /// around trap regions). Give only those actually-used values a raw zero
    /// word so every AIR use has a definition without changing the function
    /// ABI or the semantics of a void result.
    fn has_machine_value(&self, v: ValueId) -> bool {
        !self.is_void(v) || self.use_counts[v.idx()] != 0
    }

    fn define_void_word_if_used(&mut self, dst: ValueId) {
        if self.is_void(dst) && self.use_counts[dst.idx()] != 0 {
            let zero = self.b.ins().iconst(types::I64, 0);
            self.vals[dst.idx()] = Some(zero);
        }
    }

    fn get(&self, v: ValueId) -> Result<Value> {
        self.vals[v.idx()].ok_or_else(|| {
            anyhow!(
                "use of undefined AIR value v{} (type {}, reg {}, uses {})",
                v.0,
                self.f.value_ty(v).0,
                self.f.value_reg(v),
                self.use_counts[v.idx()]
            )
        })
    }

    /// Define `dst`, coercing to its declared machine type. Used HVOID
    /// bookkeeping destinations receive their canonical zero word.
    fn def(&mut self, dst: ValueId, v: Value) -> Result<()> {
        self.def_widened(dst, v, Widen::Signed)
    }

    /// `dst = v`, where `v` came from `src` and so widens the way `src` does
    /// rather than the way `dst` does.
    fn def_from(&mut self, dst: ValueId, src: ValueId, v: Value) -> Result<()> {
        let widen = self.widen_of_value(src)?;
        self.def_widened(dst, v, widen)
    }

    fn def_widened(&mut self, dst: ValueId, v: Value, widen: Widen) -> Result<()> {
        if self.is_void(dst) {
            self.define_void_word_if_used(dst);
            return Ok(());
        }
        let want = self.value_clif_ty(dst)?;
        let v = self.coerce(v, want, widen)?;
        self.vals[dst.idx()] = Some(v);
        Ok(())
    }

    /// The extension an AIR value takes when it widens, from its HL kind.
    /// Whether `v` may hold a pointer, so a store of it into the heap needs
    /// the write barrier.
    fn value_is_ptr(&self, v: ValueId) -> Result<bool> {
        Ok(!matches!(
            self.ctx.type_kind(self.f.value_ty(v).0 as usize)?,
            hl::hl_type_kind_HVOID
                | hl::hl_type_kind_HUI8
                | hl::hl_type_kind_HUI16
                | hl::hl_type_kind_HI32
                | hl::hl_type_kind_HI64
                | hl::hl_type_kind_HF32
                | hl::hl_type_kind_HF64
                | hl::hl_type_kind_HBOOL
        ))
    }

    /// The write barrier for a store of `src` to `addr`: mark the card of
    /// `addr` when `src` may be a pointer and `addr` lies in the heap (see
    /// `crate::card_table`).
    fn emit_write_barrier(&mut self, addr: Value, src: ValueId) -> Result<()> {
        if self.skip_barrier || !self.value_is_ptr(src)? {
            return Ok(());
        }
        // No card table: card mode is off, now and for the rest of the run.
        let Some(t) = crate::card_table::card_table() else {
            return Ok(());
        };
        let base = self.b.ins().iconst(types::I64, t.base as i64);
        let len = self.b.ins().iconst(types::I64, t.len as i64);
        let off = self.b.ins().isub(addr, base);
        let inside = self.b.ins().icmp(IntCC::UnsignedLessThan, off, len);
        let mark_bb = self.b.create_block();
        let done_bb = self.b.create_block();
        self.b.ins().brif(inside, mark_bb, &[], done_bb, &[]);
        self.b.switch_to_block(mark_bb);
        let card = self
            .b
            .ins()
            .ushr_imm(addr, crate::card_table::CARD_SHIFT as i64);
        let card = self.b.ins().iadd_imm(card, t.bias as i64);
        let one = self.b.ins().iconst(types::I8, 1);
        self.b.ins().store(MemFlagsData::trusted(), one, card, 0);
        self.b.ins().jump(done_bb, &[]);
        self.b.switch_to_block(done_bb);
        Ok(())
    }

    fn widen_of_value(&self, v: ValueId) -> Result<Widen> {
        Ok(widen_of(self.ctx.type_kind(self.f.value_ty(v).0 as usize)?))
    }

    /// Width / representation change, restricted to the ones that are well
    /// defined for HashLink values, reading `v` as `widen` says when it has to
    /// grow. Anything else declines the function.
    fn coerce(&mut self, v: Value, want: Type, widen: Widen) -> Result<Value> {
        let have = self.b.func.dfg.value_type(v);
        if have == want {
            return Ok(v);
        }
        if have.is_int() && want.is_int() {
            return Ok(if have.bits() > want.bits() {
                self.b.ins().ireduce(want, v)
            } else if widen == Widen::Unsigned {
                self.b.ins().uextend(want, v)
            } else {
                self.b.ins().sextend(want, v)
            });
        }
        if have == types::F32 && want == types::F64 {
            return Ok(self.b.ins().fpromote(want, v));
        }
        if have == types::F64 && want == types::F32 {
            return Ok(self.b.ins().fdemote(want, v));
        }
        bail!("cannot coerce {have} to {want}")
    }

    // ── Instructions ────────────────────────────────────────────────────────

    fn emit(&mut self, i: &Instr) -> Result<()> {
        match i {
            // Bound in `bind_entry` for arguments; locals start at zero, the
            // same as the interpreter's register file.
            Instr::Param { dst, reg } => {
                if !self.has_machine_value(*dst) {
                    return Ok(());
                }
                let ty = self.value_clif_ty(*dst)?;
                let v = if (*reg as usize) < self.nargs {
                    let entry = self.blocks[0].expect("entry exists");
                    self.b.block_params(entry)[*reg as usize]
                } else if ty.is_float() {
                    self.b.ins().f64const(0.0)
                } else {
                    self.b.ins().iconst(ty, 0)
                };
                self.def(*dst, v)?;
            }

            Instr::Copy { dst, src } => {
                let v = self.get(*src)?;
                self.def(*dst, v)?;
            }

            Instr::Int { dst, idx } => {
                // Past the pool means a pass minted it; `int_at` answers for
                // both so a minted constant is indistinguishable here.
                let module = self.ctx.module();
                let val = self
                    .f
                    .int_at(*idx, |i| module.int_value(i))
                    .ok_or_else(|| anyhow!("int constant {idx} out of range"))?;
                let v = self.b.ins().iconst(types::I32, val as i64);
                self.def(*dst, v)?;
            }
            Instr::Float { dst, idx } => {
                let val = self
                    .ctx
                    .module()
                    .float_value(*idx)
                    .ok_or_else(|| anyhow!("float constant {idx} out of range"))?;
                let v = self.b.ins().f64const(val);
                self.def(*dst, v)?;
            }
            Instr::Bool { dst, value } => {
                let v = self.b.ins().iconst(types::I8, i64::from(*value));
                self.def(*dst, v)?;
            }
            Instr::String { dst, idx } => {
                let addr = self.ctx.string_ptr(*idx)?;
                let v = self.b.ins().iconst(types::I64, addr as i64);
                self.def(*dst, v)?;
            }
            // The same shape as `String`, over the raw byte blob instead of
            // the UTF-16 one. The interpreter puts `bytes_pos[idx]` — an
            // offset, not an address — in the register, so the LLVM tier's
            // constant global is the reference here.
            Instr::Bytes { dst, idx } => {
                let addr = self.ctx.bytes_ptr(*idx)?;
                let v = self.b.ins().iconst(types::I64, addr as i64);
                self.def(*dst, v)?;
            }
            Instr::Null { dst } => {
                // Haxe constructors commonly carry an unused HVOID Null, but
                // trap handlers also use an HVOID-typed null as the raw zero
                // argument of an untyped call. Materialize that latter shape
                // as one word; dropping every HVOID Null left its handler use
                // undefined (Base2D findex 4422).
                if self.is_void(*dst) {
                    self.define_void_word_if_used(*dst);
                    return Ok(());
                }
                let ty = self.value_clif_ty(*dst)?;
                if ty.is_float() {
                    bail!("Null into a float value");
                }
                let v = self.b.ins().iconst(ty, 0);
                self.def(*dst, v)?;
            }

            Instr::BinOp { op, dst, a, b } => self.emit_binop(*op, *dst, *a, *b)?,

            // One rounding, like the interpreter's `mul_add` and the LLVM
            // tier's `llvm.fma`: the AIR peephole decides which pairs fuse and
            // every backend computes the same number for them, so a promoted
            // function answers what the interpreted one did.
            Instr::Fma { dst, a, b, c } => {
                let (va, vb, vc) = (self.get(*a)?, self.get(*b)?, self.get(*c)?);
                let t = self.b.func.dfg.value_type(va);
                if !t.is_float() {
                    bail!("Fma on non-float operands");
                }
                let r = self.b.ins().fma(va, vb, vc);
                self.def(*dst, r)?;
            }

            Instr::UnOp { op, dst, src } => {
                let v = self.get(*src)?;
                let t = self.b.func.dfg.value_type(v);
                let r = match op {
                    UnOp::Neg => {
                        if t.is_float() {
                            self.b.ins().fneg(v)
                        } else {
                            self.b.ins().ineg(v)
                        }
                    }
                    UnOp::Not => {
                        if self.class_of(*src)? == AbiClass::Bool {
                            // Logical not on a 0/1 byte.
                            self.b.ins().bxor_imm(v, 1)
                        } else if t.is_int() {
                            self.b.ins().bnot(v)
                        } else {
                            bail!("Not on a float value");
                        }
                    }
                    UnOp::Incr => {
                        if t.is_float() {
                            bail!("Incr on a float value");
                        }
                        self.b.ins().iadd_imm(v, 1)
                    }
                    UnOp::Decr => {
                        if t.is_float() {
                            bail!("Decr on a float value");
                        }
                        self.b.ins().iadd_imm(v, -1)
                    }
                };
                self.def(*dst, r)?;
            }

            Instr::Call { dst, fun, args } => self.emit_call(*dst, *fun, args)?,

            // A stdlib operation the IR knows outright — one machine
            // sequence, no FFI, and `Effect::Pure` upstream means LICM was
            // free to move it (and the loads around it).
            Instr::VecOp {
                v, dst, out, args, ..
            } => self.emit_vec_op(*v, *dst, *out, args)?,
            Instr::VecExtract {
                elem,
                lane,
                dst,
                src,
            } => {
                let ty = Self::vec_lane_ty(*elem);
                let flags =
                    MemFlagsData::new().with_endianness(cranelift_codegen::ir::Endianness::Little);
                let x = self.get(*src)?;
                let x = self.b.ins().bitcast(ty, flags, x);
                let r = self.b.ins().extractlane(x, *lane);
                self.def(*dst, r)?;
            }
            Instr::VecInsert {
                elem,
                lane,
                dst,
                src,
                value,
            } => {
                let ty = Self::vec_lane_ty(*elem);
                let flags =
                    MemFlagsData::new().with_endianness(cranelift_codegen::ir::Endianness::Little);
                let x = self.get(*src)?;
                let x = self.b.ins().bitcast(ty, flags, x);
                let v = self.get(*value)?;
                let r = self.b.ins().insertlane(x, v, *lane);
                let r = self.b.ins().bitcast(types::I32X4, flags, r);
                self.def(*dst, r)?;
            }
            Instr::Intrinsic {
                kind, dst, args, ..
            } => {
                if *kind == air::v2::ir::IntrinsicKind::PtrCompare {
                    // Three-way identity compare, ash_std's hlp_ptr_compare
                    // verbatim: (a > b) as i32 - (a < b) as i32, unsigned —
                    // it compares usize addresses, never contents.
                    let a = self.get(args[0])?;
                    let b = self.get(args[1])?;
                    let gt = self.b.ins().icmp(IntCC::UnsignedGreaterThan, a, b);
                    let lt = self.b.ins().icmp(IntCC::UnsignedLessThan, a, b);
                    let gt32 = self.b.ins().uextend(types::I32, gt);
                    let lt32 = self.b.ins().uextend(types::I32, lt);
                    let v = self.b.ins().isub(gt32, lt32);
                    self.def(*dst, v)?;
                } else {
                    let x = self.get(*args.first().ok_or_else(|| anyhow!("intrinsic arity"))?)?;
                    let native = crate::intrinsics::NativeIntrinsic::of_kind(*kind)
                        .ok_or_else(|| anyhow!("intrinsic {kind:?} is not unary"))?;
                    let v = self.emit_native_intrinsic(native, x);
                    self.def(*dst, v)?;
                }
            }

            Instr::GetGlobal { dst, global } => {
                if self.class_of(*dst)? != AbiClass::Ptr {
                    bail!("GetGlobal into a non-pointer value");
                }
                let addr = self.ctx.global_slot_addr(*global)?;
                let base = self.b.ins().iconst(types::I64, addr as i64);
                let v = self
                    .b
                    .ins()
                    .load(types::I64, MemFlagsData::trusted(), base, 0);
                self.def(*dst, v)?;
            }
            Instr::SetGlobal { global, src } => {
                if self.class_of(*src)? != AbiClass::Ptr {
                    bail!("SetGlobal from a non-pointer value");
                }
                let addr = self.ctx.global_slot_addr(*global)?;
                let base = self.b.ins().iconst(types::I64, addr as i64);
                let v = self.get(*src)?;
                self.b.ins().store(MemFlagsData::trusted(), v, base, 0);
            }

            // The object type comes from AIR, which resolved it at lowering
            // time — not from the destination register's declared type.
            Instr::FieldGet {
                dst,
                obj,
                obj_ty,
                field,
            } => {
                self.emit_field_get(*dst, *obj, *obj_ty, *field)?;
            }
            Instr::FieldSet {
                obj,
                obj_ty,
                field,
                src,
            } => {
                self.emit_field_set(*obj, *obj_ty, *field, *src)?;
            }

            Instr::VecLoad {
                kind,
                dst,
                base,
                index,
                stride,
            } => self.emit_vec_load(*kind, *dst, *base, *index, *stride)?,
            Instr::VecStore {
                kind,
                base,
                index,
                src,
                stride,
            } => self.emit_vec_store(*kind, *base, *index, *src, *stride)?,
            Instr::VecSplat { dst, src } => {
                let ty = self.value_clif_ty(*dst)?;
                let scalar = self.get(*src)?;
                let v = self.b.ins().splat(ty, scalar);
                self.def(*dst, v)?;
            }
            Instr::VecBinOp { op, dst, a, b } => self.emit_binop(*op, *dst, *a, *b)?,
            Instr::VecReduce { op, dst, src } => self.emit_vec_reduce(*op, *dst, *src)?,
            Instr::MemGet {
                kind,
                dst,
                base,
                index,
            } => self.emit_mem_get(*kind, *dst, *base, *index)?,
            Instr::MemSet {
                kind,
                base,
                index,
                src,
            } => self.emit_mem_set(*kind, *base, *index, *src)?,

            Instr::ArraySize { dst, array } => {
                let base = self.get(*array)?;
                let raw = self.b.ins().load(
                    types::I32,
                    MemFlagsData::trusted(),
                    base,
                    crate::layout::VARRAY_SIZE_OFFSET,
                );
                self.def(*dst, raw)?;
            }

            // The runtime type identity, not the decoded description: an
            // object header holds this pointer and the allocators key on it.
            Instr::TypeConst { dst, ty } => {
                let p = self.ctx.type_ptr(ty.0 as usize)?;
                let v = self.b.ins().iconst(types::I64, p as i64);
                self.def(*dst, v)?;
            }

            // The type a value carries at run time. Header-bearing values
            // yield word zero, raw pointer/scalar families yield their static
            // type, and a null header-bearing value is HashLink's HVOID type.
            Instr::GetType { dst, src } => {
                let src_ty = self.f.value_ty(*src).0 as usize;
                let kind = self.ctx.type_kind(src_ty)?;
                let stat = self.ctx.type_ptr(src_ty)?;
                let stat = self.b.ins().iconst(types::I64, stat as i64);
                let v = if header_typed(kind) {
                    let p = self.get(*src)?;
                    let void_ty = self
                        .ctx
                        .bytecode()?
                        .types
                        .iter()
                        .position(|t| t.kind == hl::hl_type_kind_HVOID)
                        .ok_or_else(|| anyhow!("bytecode has no HVOID type"))?;
                    let void_ty = self.ctx.type_ptr(void_ty)?;
                    let void_ty = self.b.ins().iconst(types::I64, void_ty as i64);
                    self.guarded_header_load(p, types::I64, void_ty)?
                } else {
                    stat
                };
                self.def(*dst, v)?;
            }

            // `kind` is `hl_type`'s first field, so this is a single load
            // from the type pointer the opcode is handed — and it is handed
            // one: the compiler types `OGetTID`'s operand `HTYPE`. A source
            // of any other pointer kind is declined rather than guessed,
            // since the LLVM tier walks that value's header first and the
            // interpreters read its word 0 straight.
            Instr::GetTID { dst, src } => {
                let src_ty = self.f.value_ty(*src).0 as usize;
                let kind = self.ctx.type_kind(src_ty)?;
                if kind != hl::hl_type_kind_HTYPE && abi_class(kind) == AbiClass::Ptr {
                    bail!("GetTID on type kind {kind}: reference tiers disagree");
                }
                let stat = self.b.ins().iconst(types::I32, i64::from(kind));
                let v = if kind == hl::hl_type_kind_HTYPE {
                    let p = self.get(*src)?;
                    self.guarded_header_load(p, types::I32, stat)?
                } else {
                    stat
                };
                self.def(*dst, v)?;
            }

            // `new C()`. Which allocator runs is decided by the destination's
            // type kind, the same three-way split the LLVM tier makes.
            Instr::New { dst } => {
                let ty = self.f.value_ty(*dst);
                let kind = self.ctx.type_kind(ty.0 as usize)?;
                let (addr, takes_type) = self.ctx.alloc_helper(kind)?;
                let callee = self.b.ins().iconst(types::I64, addr as i64);
                let args: Vec<Value> = if takes_type {
                    let p = self.ctx.type_ptr(ty.0 as usize)?;
                    vec![self.b.ins().iconst(types::I64, p as i64)]
                } else {
                    vec![]
                };
                let params: Vec<Type> = args.iter().map(|_| types::I64).collect();
                let sig = self.helper_sigref(&params, Some(types::I64));
                let call = self.b.ins().call_indirect(sig, callee, &args);
                let v = self.b.inst_results(call)[0];
                self.def(*dst, v)?;
            }

            Instr::CallMethod { dst, field, args } => self.emit_call_method(*dst, *field, args)?,

            Instr::StaticClosure { dst, fun } => self.emit_static_closure(*dst, *fun, None)?,
            Instr::InstanceClosure { dst, fun, obj } => {
                self.emit_static_closure(*dst, *fun, Some(*obj))?
            }
            Instr::VirtualClosure { dst, obj, field } => {
                self.emit_virtual_closure(*dst, *obj, *field)?
            }
            Instr::CallClosure { dst, fun, args } => self.emit_call_closure(*dst, *fun, args)?,

            Instr::DynGet { dst, obj, field } => self.emit_dyn_get(*dst, *obj, *field)?,
            Instr::DynSet { obj, field, src } => self.emit_dyn_set(*obj, *field, *src)?,

            // venum: `t` at 0, `index` at 8, then the live construct's
            // parameters. `MakeEnum` is the allocation plus one store per
            // parameter; `EnumAlloc` is the allocation alone, with the stores
            // left to the `SetEnumField`s that follow it.
            Instr::EnumAlloc { dst, construct } => {
                let ty = self.f.value_ty(*dst);
                let v = self.emit_enum_alloc(ty, *construct)?;
                self.def(*dst, v)?;
            }
            Instr::MakeEnum {
                dst,
                construct,
                args,
            } => {
                let ty = self.f.value_ty(*dst);
                let e = self.emit_enum_alloc(ty, *construct)?;
                for (j, a) in args.iter().enumerate() {
                    let (off, pty) = self.enum_param(ty, *construct, j)?;
                    let raw = self.get(*a)?;
                    let widen = self.widen_of_value(*a)?;
                    // Narrowed to the parameter's own width for the reason
                    // `FieldSet` narrows: the next parameter is laid out
                    // immediately after this one.
                    let v = self.coerce(raw, pty, widen)?;
                    self.b.ins().store(MemFlagsData::trusted(), v, e, off);
                }
                self.def(*dst, e)?;
            }
            Instr::EnumIndex { dst, value } => {
                let e = self.get(*value)?;
                let v = self.b.ins().load(types::I32, MemFlagsData::trusted(), e, 8);
                self.def(*dst, v)?;
            }
            Instr::EnumField {
                dst,
                value,
                construct,
                field,
            } => {
                let (off, pty) = self.enum_param(self.f.value_ty(*value), *construct, *field)?;
                let e = self.get(*value)?;
                let v = self.b.ins().load(pty, MemFlagsData::trusted(), e, off);
                self.def(*dst, v)?;
            }
            // The construct comes off the instruction, where AIR put it once
            // at lowering time — it is the result of the same backward scan
            // the LLVM tier re-runs per opcode, so both tiers place the store
            // at the same offset.
            Instr::SetEnumField {
                value,
                construct,
                field,
                src,
            } => {
                let (off, pty) = self.enum_param(self.f.value_ty(*value), *construct, *field)?;
                let e = self.get(*value)?;
                let raw = self.get(*src)?;
                let widen = self.widen_of_value(*src)?;
                let v = self.coerce(raw, pty, widen)?;
                self.b.ins().store(MemFlagsData::trusted(), v, e, off);
                let addr = self.b.ins().iadd_imm(e, off as i64);
                self.emit_write_barrier(addr, *src)?;
            }

            Instr::Cast { kind, dst, src } => self.emit_cast(*kind, *dst, *src)?,

            Instr::NullCheck { value } => self.emit_null_check(*value)?,

            // `Ref` / `Unref` / `Setref`, which the opcode lowerer refuses by
            // construction: it holds registers in `Variable`s, which have no
            // address. AIR already isolated the address-taken registers as
            // cells, and a cell is a stack slot.
            Instr::CellRef { dst, cell } => {
                let slot = self.cell_slot(*cell)?;
                let v = self.b.ins().stack_addr(types::I64, slot, 0);
                self.def(*dst, v)?;
            }
            Instr::CellGet { dst, cell } => {
                let slot = self.cell_slot(*cell)?;
                let ty = self.cell_clif_ty(self.f.cells[cell.idx()].ty)?;
                let v = self.b.ins().stack_load(types::I64, ty, slot, 0);
                self.def(*dst, v)?;
            }
            Instr::CellSet { cell, src } => {
                let slot = self.cell_slot(*cell)?;
                let ty = self.cell_clif_ty(self.f.cells[cell.idx()].ty)?;
                let raw = self.get(*src)?;
                let widen = self.widen_of_value(*src)?;
                let v = self.coerce(raw, ty, widen)?;
                self.b.ins().stack_store(types::I64, v, slot, 0);
            }
            Instr::CellIncr { cell } => self.emit_cell_step(*cell, 1)?,
            Instr::CellDecr { cell } => self.emit_cell_step(*cell, -1)?,

            // The trap terminator arms the runtime context. Reaching EndTrap
            // on the normal path pops it; the exception path was already
            // popped by `hlp_throw` before its longjmp.
            Instr::EndTrap { .. } => {
                let helper = self
                    .b
                    .ins()
                    .iconst(types::I64, self.ctx.remove_trap_helper()? as i64);
                let sig = self.helper_sigref(&[], None);
                self.b.ins().call_indirect(sig, helper, &[]);
            }

            Instr::Unref { dst, src } => {
                let ty = self.value_clif_ty(*dst)?;
                let p = self.get(*src)?;
                let v = self.b.ins().load(ty, MemFlagsData::trusted(), p, 0);
                self.def(*dst, v)?;
            }
            Instr::SetRef { r, value } => {
                let p = self.get(*r)?;
                let v = self.get(*value)?;
                self.b.ins().store(MemFlagsData::trusted(), v, p, 0);
                self.emit_write_barrier(p, *value)?;
            }

            // HashLink defines ORefOffset in elements of the destination
            // HREF's parameter type (`hl_type_size(dst->t->tparam)`), not in
            // bytes. This distinction was hidden while every Ash engine made
            // the same raw-byte mistake; pointer and i64 refs happened to be
            // the only common cases where a factor of eight exposed it.
            Instr::RefOffset { dst, base, offset } => {
                let raw = self.get(*base)?;
                let p = self.coerce(raw, types::I64, Widen::Signed)?;
                let index = self.index_as_addr(*offset)?;
                let dst_ty = self.f.value_ty(*dst);
                let module = self.ctx.module();
                match module.type_kind(dst_ty) {
                    Some(air::v2::TypeKind::Ref) => {}
                    Some(other) => bail!("RefOffset destination type kind {other:?} is not Ref"),
                    None => bail!("RefOffset destination type {} out of range", dst_ty.0),
                }
                let inner = module.type_param(dst_ty).ok_or_else(|| {
                    anyhow!("RefOffset Ref type {} has no parameter", dst_ty.0)
                })?;
                let stride = module
                    .type_size(inner)
                    .ok_or_else(|| anyhow!("RefOffset Ref type {} has no element size", dst_ty.0))?
                    as i64;
                let off = if stride == 1 {
                    index
                } else {
                    self.b.ins().imul_imm(index, stride)
                };
                let v = self.b.ins().iadd(p, off);
                self.def(*dst, v)?;
            }

            // ORefData points at the first element after the varray header.
            // It does not dereference offset 8 (the former LLVM behavior),
            // which is part of the header and corrupted pointer atomics.
            Instr::RefData { dst, src } => {
                let base = self.coerce(self.get(*src)?, types::I64, Widen::Signed)?;
                let data = self
                    .b
                    .ins()
                    .iadd_imm(base, std::mem::size_of::<hl::varray>() as i64);
                self.def(*dst, data)?;
            }

            // Upstream OAssert is hl_assert(): hl_error("assert"), a
            // catchable exception the unit suite triggers on purpose — a
            // debug break here took the whole process down instead of the
            // one test. Same emission as emit_null_check's throw block;
            // hlp_error longjmps out of this frame, so nothing after the
            // call executes and the block's remaining instructions keep
            // their dominator.
            Instr::Assert => {
                let addr = self.ctx.hl_error_addr()?;
                let msg = self.ctx.utf16_message("assert");
                let sig = self.helper_sigref(&[types::I64], None);
                let callee = self.b.ins().iconst(types::I64, addr as i64);
                let msg_val = self.b.ins().iconst(types::I64, msg as i64);
                self.b.ins().call_indirect(sig, callee, &[msg_val]);
            }

            // A cache hint with no CLIF spelling — Cranelift has neither a
            // prefetch instruction nor inline assembly, and AIR classifies
            // this `Effect::Pure`, so dropping it changes nothing an observer
            // can see. The interpreter drops it too.
            Instr::Prefetch { .. } => {}

            // Compile-time only: the marker emits no code, it labels the
            // code that follows. Cranelift carries the label through
            // regalloc and emission and hands back the runs it covers, which
            // is how a compiled frame reports the line it is stopped on
            // rather than the line its function opens with.
            Instr::Pos { file, line, site } => {
                let loc = self.srcloc_for(*file, *line, *site);
                self.b.set_srcloc(SourceLoc::new(loc));
            }

            // HashLink `$asm` embeds x86-64 machine code. Cranelift cannot
            // embed bytes, so the LLVM tier compiles these functions.
            Instr::Asm { .. } => bail!("$asm needs the LLVM tier"),

            other => bail!("unhandled AIR instruction {:?}", instr_reject(other)),
        }
        Ok(())
    }

    fn emit_cell_step(&mut self, cell: CellId, delta: i64) -> Result<()> {
        let slot = self.cell_slot(cell)?;
        let ty = self.cell_clif_ty(self.f.cells[cell.idx()].ty)?;
        if ty.is_float() {
            bail!("Incr/Decr on a float cell");
        }
        let cur = self.b.ins().stack_load(types::I64, ty, slot, 0);
        let next = self.b.ins().iadd_imm(cur, delta);
        self.b.ins().stack_store(types::I64, next, slot, 0);
        Ok(())
    }

    fn cell_slot(&self, cell: CellId) -> Result<StackSlot> {
        self.cells
            .get(cell.idx())
            .copied()
            .ok_or_else(|| anyhow!("cell {} out of range", cell.0))
    }

    /// Emit an AIR field read. Ordinary objects use their compile-time
    /// layout; virtuals use their resolved field pointer and fall back to a
    /// name-hash lookup on the wrapped value, matching HashLink's vvirtual
    /// representation and the LLVM tier.
    fn emit_field_get(
        &mut self,
        dst: ValueId,
        obj: ValueId,
        obj_ty: AirTypeRef,
        field: usize,
    ) -> Result<()> {
        let type_index = obj_ty.0 as usize;
        match self.ctx.type_kind(type_index)? {
            hl::hl_type_kind_HOBJ | hl::hl_type_kind_HSTRUCT => {
                let (off, fty) = self.field_offset(obj_ty, field)?;
                let base = self.get(obj)?;
                let raw = self.b.ins().load(fty, MemFlagsData::trusted(), base, off);
                self.def(dst, raw)
            }
            hl::hl_type_kind_HVIRTUAL => {
                let base = self.get(obj)?;
                let field_ptr = self.b.ins().load(
                    types::I64,
                    MemFlagsData::trusted(),
                    base,
                    (24 + field * std::mem::size_of::<usize>()) as i32,
                );
                let direct_bb = self.b.create_block();
                let fallback_bb = self.b.create_block();
                let join_bb = self.b.create_block();
                let result_ty = self.value_clif_ty(dst)?;
                let result = self.b.append_block_param(join_bb, result_ty);
                let field_kind = self.ctx.virtual_field_kind(type_index, field)?;
                let function_field =
                    matches!(field_kind, hl::hl_type_kind_HFUN | hl::hl_type_kind_HMETHOD);
                if function_field {
                    // A view over an object stores a raw method entry here,
                    // not an address to an HFUN slot. In Ash it can also be a
                    // lazy findex sentinel. Dynamic lookup materializes the
                    // bound vclosure in both cases. A self-backed virtual has
                    // `value == null` and its vfield really is a data address.
                    let wrapped = self
                        .b
                        .ins()
                        .load(types::I64, MemFlagsData::trusted(), base, 8);
                    self.b.ins().brif(wrapped, fallback_bb, &[], direct_bb, &[]);
                } else {
                    self.b
                        .ins()
                        .brif(field_ptr, direct_bb, &[], fallback_bb, &[]);
                }

                self.b.switch_to_block(direct_bb);
                let direct = self
                    .b
                    .ins()
                    .load(result_ty, MemFlagsData::trusted(), field_ptr, 0);
                self.b.ins().jump(join_bb, &[BlockArg::Value(direct)]);

                self.b.switch_to_block(fallback_bb);
                let wrapped = self
                    .b
                    .ins()
                    .load(types::I64, MemFlagsData::trusted(), base, 8);
                let hash = self.ctx.virtual_field_hash(type_index, field)?;
                let hash = self.b.ins().iconst(types::I32, hash as i64);
                // The dynamic integer getter returns i32 for UI8/UI16/Bool,
                // while the AIR value and the direct field load retain their
                // declared narrow width. Block parameters require exact CLIF
                // types, so narrow before joining the two paths.
                let fallback = self.emit_dyn_get_value(dst, wrapped, hash)?;
                let fallback = self.coerce(fallback, result_ty, Widen::Signed)?;
                self.b.ins().jump(join_bb, &[BlockArg::Value(fallback)]);

                self.b.switch_to_block(join_bb);
                self.def(dst, result)
            }
            kind => bail!("field access needs a runtime lookup for type kind {kind}"),
        }
    }

    /// Emit the write half of [`Self::emit_field_get`].
    fn emit_field_set(
        &mut self,
        obj: ValueId,
        obj_ty: AirTypeRef,
        field: usize,
        src: ValueId,
    ) -> Result<()> {
        let type_index = obj_ty.0 as usize;
        match self.ctx.type_kind(type_index)? {
            hl::hl_type_kind_HOBJ | hl::hl_type_kind_HSTRUCT => {
                let (off, fty) = self.field_offset(obj_ty, field)?;
                let base = self.get(obj)?;
                let raw = self.get(src)?;
                let widen = self.widen_of_value(src)?;
                // Narrow to the field's own width first, so the store cannot
                // spill into whatever is laid out next to it.
                let v = self.coerce(raw, fty, widen)?;
                self.b.ins().store(MemFlagsData::trusted(), v, base, off);
                let addr = self.b.ins().iadd_imm(base, off as i64);
                self.emit_write_barrier(addr, src)?;
                Ok(())
            }
            hl::hl_type_kind_HVIRTUAL => {
                let base = self.get(obj)?;
                let field_ptr = self.b.ins().load(
                    types::I64,
                    MemFlagsData::trusted(),
                    base,
                    (24 + field * std::mem::size_of::<usize>()) as i32,
                );
                let direct_bb = self.b.create_block();
                let fallback_bb = self.b.create_block();
                let join_bb = self.b.create_block();
                self.b
                    .ins()
                    .brif(field_ptr, direct_bb, &[], fallback_bb, &[]);

                self.b.switch_to_block(direct_bb);
                let value = self.get(src)?;
                self.b
                    .ins()
                    .store(MemFlagsData::trusted(), value, field_ptr, 0);
                self.emit_write_barrier(field_ptr, src)?;
                self.b.ins().jump(join_bb, &[]);

                self.b.switch_to_block(fallback_bb);
                let wrapped = self
                    .b
                    .ins()
                    .load(types::I64, MemFlagsData::trusted(), base, 8);
                let hash = self.ctx.virtual_field_hash(type_index, field)?;
                let hash = self.b.ins().iconst(types::I32, hash as i64);
                self.emit_dyn_set_value(src, wrapped, hash)?;
                self.b.ins().jump(join_bb, &[]);

                self.b.switch_to_block(join_bb);
                Ok(())
            }
            kind => bail!("field access needs a runtime lookup for type kind {kind}"),
        }
    }

    /// Compile-time byte offset and machine type of a statically laid-out
    /// object field.
    fn field_offset(&self, obj_ty: AirTypeRef, field: usize) -> Result<(i32, Type)> {
        let type_index = obj_ty.0 as usize;
        let bytecode = self.ctx.bytecode()?;
        let kind = bytecode
            .types
            .get(type_index)
            .ok_or_else(|| anyhow!("field access on unknown type {type_index}"))?
            .kind;
        if kind != hl::hl_type_kind_HOBJ && kind != hl::hl_type_kind_HSTRUCT {
            bail!("field access needs a runtime lookup for type kind {kind}");
        }
        let (offset, field_kind) =
            crate::layout::field_offset_and_kind(&bytecode.types, type_index, field)
                .ok_or_else(|| anyhow!("no static layout for type {type_index} field {field}"))?;
        let ty = abi_class(field_kind)
            .clif_type()
            .ok_or_else(|| anyhow!("field of kind {field_kind} has no machine type"))?;
        Ok((offset, ty))
    }

    /// An index widened to pointer width. HL indices are signed 32-bit, so
    /// this sign-extends — matching the LLVM tier rather than computing a
    /// different wrong address for an out-of-range index.
    fn index_as_addr(&mut self, index: ValueId) -> Result<Value> {
        let v = self.get(index)?;
        let have = self.b.func.dfg.value_type(v);
        Ok(match have.bits().cmp(&64) {
            std::cmp::Ordering::Less => self.b.ins().sextend(types::I64, v),
            std::cmp::Ordering::Equal => v,
            std::cmp::Ordering::Greater => bail!("index wider than a pointer"),
        })
    }

    /// Address of the first lane, shared by the vector load and store.
    ///
    /// The vector is contiguous -- the analysis refuses anything else, and
    /// `stride` records the step it proved -- so one wide access at the base
    /// address covers every lane.
    fn vec_addr(
        &mut self,
        kind: MemAccess,
        base: ValueId,
        index: ValueId,
        elem_bits: u32,
        stride: u32,
    ) -> Result<(Value, i32)> {
        let vbase = self.get(base)?;
        let idx = self.index_as_addr(index)?;
        Ok(match kind {
            MemAccess::Mem | MemAccess::I8 | MemAccess::I16 => {
                if stride as u32 != elem_bits / 8 {
                    bail!(
                        "vector access stride {stride} is not contiguous for {elem_bits}-bit lanes"
                    );
                }
                (self.b.ins().iadd(vbase, idx), 0)
            }
            MemAccess::Array => {
                if stride != 1 {
                    bail!("vector array access stride {stride} is not contiguous");
                }
                let byte = self.b.ins().imul_imm(idx, (elem_bits / 8) as i64);
                (
                    self.b.ins().iadd(vbase, byte),
                    crate::layout::VARRAY_DATA_OFFSET,
                )
            }
        })
    }

    fn emit_vec_load(
        &mut self,
        kind: MemAccess,
        dst: ValueId,
        base: ValueId,
        index: ValueId,
        stride: u32,
    ) -> Result<()> {
        let ty = self.value_clif_ty(dst)?;
        let (addr, off) = self.vec_addr(kind, base, index, ty.lane_bits(), stride)?;
        let v = self.b.ins().load(ty, MemFlagsData::trusted(), addr, off);
        self.def(dst, v)
    }

    fn emit_vec_store(
        &mut self,
        kind: MemAccess,
        base: ValueId,
        index: ValueId,
        src: ValueId,
        stride: u32,
    ) -> Result<()> {
        let ty = self.value_clif_ty(src)?;
        let (addr, off) = self.vec_addr(kind, base, index, ty.lane_bits(), stride)?;
        let v = self.get(src)?;
        self.b.ins().store(MemFlagsData::trusted(), v, addr, off);
        Ok(())
    }

    /// A `simd` primitive in place of its call: each operand loaded from its
    /// slot or taken as a value, the lane operation, the result stored or
    /// defined. Semantics follow `ash_simd`'s bodies lane for lane; the
    /// parity fixture holds the two together. A vector value is `I32X4` and
    /// is bitcast to the operation's lane type on the way in and out.
    /// The CLIF vector type of 16 bytes of `elem` lanes.
    fn vec_lane_ty(elem: air::v2::ir::VecElem) -> Type {
        use air::v2::ir::VecElem;
        match elem {
            VecElem::F32 => types::F32X4,
            VecElem::F64 => types::F64X2,
            VecElem::I32 => types::I32X4,
            VecElem::I16 => types::I16X8,
            VecElem::I8 | VecElem::U8 => types::I8X16,
            VecElem::I64 => types::I64X2,
        }
    }

    fn emit_vec_op(
        &mut self,
        v: air::v2::ir::VecIntrinsic,
        dst: ValueId,
        out: air::v2::ir::VecOut,
        args: &[air::v2::ir::VecArg],
    ) -> Result<()> {
        use air::v2::ir::{VecArg, VecElem, VecOp, VecOut};
        let ty = Self::vec_lane_ty(v.elem);
        let signed = v.elem.is_signed();
        let float = v.elem.is_float();
        let (_, shapes) = v.op.layout();
        if args.len() != shapes.len() {
            bail!(
                "simd {:?} takes {} operands, got {}",
                v.op,
                shapes.len(),
                args.len()
            );
        }
        // Slots are unaligned: the bytes come from wherever the program put
        // them.
        let flags = MemFlagsData::new().with_notrap();
        // A vector value is four `Int` lanes; reinterpreting it as another
        // lane shape is a bitcast that must say which way the bytes lie.
        let lanes_flags =
            MemFlagsData::new().with_endianness(cranelift_codegen::ir::Endianness::Little);
        let elem_bytes = v.elem.bytes() as i64;
        let operand = |this: &mut Self, a: VecArg| -> Result<Value> {
            Ok(match a {
                VecArg::Value(x) => {
                    let x = this.get(x)?;
                    this.b.ins().bitcast(ty, lanes_flags, x)
                }
                VecArg::Slot { base, off } => {
                    let b = this.get(base)?;
                    let o = this.index_as_addr(off)?;
                    let addr = this.b.ins().iadd(b, o);
                    this.b.ins().load(ty, flags, addr, 0)
                }
                VecArg::Array { arr, index } => {
                    let arr = this.get(arr)?;
                    let idx = this.index_as_addr(index)?;
                    let byte = this.b.ins().imul_imm(idx, elem_bytes);
                    let addr = this.b.ins().iadd(arr, byte);
                    this.b
                        .ins()
                        .load(ty, flags, addr, crate::layout::VARRAY_DATA_OFFSET)
                }
                VecArg::Scalar(x) => this.get(x)?,
            })
        };
        let lanes = v.elem.lanes() as u8;
        let r = match v.op {
            VecOp::Add | VecOp::Sub | VecOp::Mul | VecOp::Div | VecOp::Min | VecOp::Max => {
                let a = operand(self, args[0])?;
                let b = operand(self, args[1])?;
                match (v.op, float) {
                    (VecOp::Add, true) => self.b.ins().fadd(a, b),
                    (VecOp::Sub, true) => self.b.ins().fsub(a, b),
                    (VecOp::Mul, true) => self.b.ins().fmul(a, b),
                    (VecOp::Div, true) => self.b.ins().fdiv(a, b),
                    (VecOp::Min, true) => self.b.ins().fmin(a, b),
                    (VecOp::Max, true) => self.b.ins().fmax(a, b),
                    (VecOp::Add, false) => self.b.ins().iadd(a, b),
                    (VecOp::Sub, false) => self.b.ins().isub(a, b),
                    (VecOp::Mul, false) if ty == types::I8X16 => {
                        // No byte multiply on x64: widen to 16-bit halves,
                        // multiply, keep the low byte of each product.
                        let (al, ah) = (self.b.ins().swiden_low(a), self.b.ins().swiden_high(a));
                        let (bl, bh) = (self.b.ins().swiden_low(b), self.b.ins().swiden_high(b));
                        let lo = self.b.ins().imul(al, bl);
                        let hi = self.b.ins().imul(ah, bh);
                        let byte = self.b.ins().iconst(types::I16, 0xff);
                        let byte = self.b.ins().splat(types::I16X8, byte);
                        let lo = self.b.ins().band(lo, byte);
                        let hi = self.b.ins().band(hi, byte);
                        self.b.ins().unarrow(lo, hi)
                    }
                    (VecOp::Mul, false) => self.b.ins().imul(a, b),
                    (VecOp::Min, false) if signed => self.b.ins().smin(a, b),
                    (VecOp::Min, false) => self.b.ins().umin(a, b),
                    (VecOp::Max, false) if signed => self.b.ins().smax(a, b),
                    (VecOp::Max, false) => self.b.ins().umax(a, b),
                    (VecOp::Div, false) => bail!("integer vector division"),
                    _ => unreachable!(),
                }
            }
            VecOp::Abs
            | VecOp::Neg
            | VecOp::Sqrt
            | VecOp::Not
            | VecOp::ToI32
            | VecOp::ToF32
            | VecOp::Copy => {
                let a = operand(self, args[0])?;
                match (v.op, float) {
                    (VecOp::Abs, true) => self.b.ins().fabs(a),
                    (VecOp::Neg, true) => self.b.ins().fneg(a),
                    (VecOp::Sqrt, true) => self.b.ins().sqrt(a),
                    (VecOp::Abs, false) => self.b.ins().iabs(a),
                    (VecOp::Neg, false) => self.b.ins().ineg(a),
                    (VecOp::Not, _) => self.b.ins().bnot(a),
                    (VecOp::Copy, _) => a,
                    // Saturating, NaN to zero: the definition of the native.
                    (VecOp::ToI32, _) => self.b.ins().fcvt_to_sint_sat(types::I32X4, a),
                    (VecOp::ToF32, _) => self.b.ins().fcvt_from_sint(types::F32X4, a),
                    _ => bail!("simd {:?} on {:?} lanes", v.op, v.elem),
                }
            }
            VecOp::Fma => {
                let a = operand(self, args[0])?;
                let b = operand(self, args[1])?;
                let c = operand(self, args[2])?;
                self.b.ins().fma(a, b, c)
            }
            VecOp::Splat => {
                let x = operand(self, args[0])?;
                let x = match v.elem {
                    // The scalar arrives as an i32; the lane keeps its low
                    // bits, as the native's `as` does.
                    VecElem::I16 => self.b.ins().ireduce(types::I16, x),
                    VecElem::I8 | VecElem::U8 => self.b.ins().ireduce(types::I8, x),
                    _ => x,
                };
                self.b.ins().splat(ty, x)
            }
            VecOp::Shl | VecOp::Shr => {
                let a = operand(self, args[0])?;
                let n = operand(self, args[1])?;
                let n = self.b.ins().band_imm(n, (ty.lane_bits() - 1) as i64);
                match (v.op, signed) {
                    (VecOp::Shl, _) => self.b.ins().ishl(a, n),
                    (VecOp::Shr, true) => self.b.ins().sshr(a, n),
                    (VecOp::Shr, false) => self.b.ins().ushr(a, n),
                    _ => unreachable!(),
                }
            }
            VecOp::Eq | VecOp::Ne | VecOp::Lt | VecOp::Le | VecOp::Gt | VecOp::Ge => {
                let a = operand(self, args[0])?;
                let b = operand(self, args[1])?;
                if float {
                    let cc = match v.op {
                        VecOp::Eq => FloatCC::Equal,
                        VecOp::Ne => FloatCC::NotEqual,
                        VecOp::Lt => FloatCC::LessThan,
                        VecOp::Le => FloatCC::LessThanOrEqual,
                        VecOp::Gt => FloatCC::GreaterThan,
                        VecOp::Ge => FloatCC::GreaterThanOrEqual,
                        _ => unreachable!(),
                    };
                    self.b.ins().fcmp(cc, a, b)
                } else {
                    let cc = match (v.op, signed) {
                        (VecOp::Eq, _) => IntCC::Equal,
                        (VecOp::Ne, _) => IntCC::NotEqual,
                        (VecOp::Lt, true) => IntCC::SignedLessThan,
                        (VecOp::Le, true) => IntCC::SignedLessThanOrEqual,
                        (VecOp::Gt, true) => IntCC::SignedGreaterThan,
                        (VecOp::Ge, true) => IntCC::SignedGreaterThanOrEqual,
                        (VecOp::Lt, false) => IntCC::UnsignedLessThan,
                        (VecOp::Le, false) => IntCC::UnsignedLessThanOrEqual,
                        (VecOp::Gt, false) => IntCC::UnsignedGreaterThan,
                        (VecOp::Ge, false) => IntCC::UnsignedGreaterThanOrEqual,
                        _ => unreachable!(),
                    };
                    self.b.ins().icmp(cc, a, b)
                }
            }
            VecOp::Sum | VecOp::MinLane | VecOp::MaxLane => {
                // In lane order from lane 0, as the native folds.
                let a = operand(self, args[0])?;
                let mut acc = self.b.ins().extractlane(a, 0);
                for lane in 1..lanes {
                    let e = self.b.ins().extractlane(a, lane);
                    acc = match (v.op, float, signed) {
                        (VecOp::Sum, true, _) => self.b.ins().fadd(acc, e),
                        (VecOp::Sum, false, _) => self.b.ins().iadd(acc, e),
                        (VecOp::MinLane, true, _) => self.b.ins().fmin(acc, e),
                        (VecOp::MaxLane, true, _) => self.b.ins().fmax(acc, e),
                        (VecOp::MinLane, false, true) => self.b.ins().smin(acc, e),
                        (VecOp::MaxLane, false, true) => self.b.ins().smax(acc, e),
                        (VecOp::MinLane, false, false) => self.b.ins().umin(acc, e),
                        (VecOp::MaxLane, false, false) => self.b.ins().umax(acc, e),
                        _ => unreachable!(),
                    };
                }
                // Integer lanes narrower than `Int` widen after the fold, so
                // the sum wraps in the lane width.
                let acc = match v.elem {
                    VecElem::I16 | VecElem::I8 => self.b.ins().sextend(types::I32, acc),
                    VecElem::U8 => self.b.ins().uextend(types::I32, acc),
                    _ => acc,
                };
                return self.def(dst, acc);
            }
            VecOp::LoadArray | VecOp::StoreArray => operand(self, args[0])?,
            VecOp::And | VecOp::Or | VecOp::Xor => {
                let a = operand(self, args[0])?;
                let b = operand(self, args[1])?;
                match v.op {
                    VecOp::And => self.b.ins().band(a, b),
                    VecOp::Or => self.b.ins().bor(a, b),
                    VecOp::Xor => self.b.ins().bxor(a, b),
                    _ => unreachable!(),
                }
            }
            VecOp::Select => {
                let m = operand(self, args[0])?;
                let a = operand(self, args[1])?;
                let b = operand(self, args[2])?;
                self.b.ins().bitselect(m, a, b)
            }
        };
        match out {
            VecOut::Value => {
                let r = self.b.ins().bitcast(types::I32X4, lanes_flags, r);
                self.def(dst, r)
            }
            VecOut::Scalar => bail!("simd {:?} does not return a scalar", v.op),
            VecOut::Slot { base, off } => {
                let b = self.get(base)?;
                let o = self.index_as_addr(off)?;
                let addr = self.b.ins().iadd(b, o);
                self.b.ins().store(flags, r, addr, 0);
                self.define_void_word_if_used(dst);
                Ok(())
            }
            VecOut::Array { arr, index } => {
                let arr = self.get(arr)?;
                let idx = self.index_as_addr(index)?;
                let byte = self.b.ins().imul_imm(idx, elem_bytes);
                let addr = self.b.ins().iadd(arr, byte);
                self.b
                    .ins()
                    .store(flags, r, addr, crate::layout::VARRAY_DATA_OFFSET);
                self.define_void_word_if_used(dst);
                Ok(())
            }
        }
    }

    /// Fold a vector's lanes into a scalar by extracting and combining.
    ///
    /// Cranelift has no general horizontal reduction, and the extract-and-
    /// combine tree is what its backends pattern-match anyway.
    fn emit_vec_reduce(&mut self, op: BinOp, dst: ValueId, src: ValueId) -> Result<()> {
        let vty = self.value_clif_ty(src)?;
        let lanes = vty.lane_count();
        if lanes == 0 {
            bail!("VecReduce over an empty vector");
        }
        let v = self.get(src)?;
        let mut acc = self.b.ins().extractlane(v, 0);
        for lane in 1..lanes {
            let e = self.b.ins().extractlane(v, lane as u8);
            acc = self.combine_scalar(op, acc, e)?;
        }
        self.def(dst, acc)
    }

    /// One combine step of a reduction, on scalars.
    fn combine_scalar(&mut self, op: BinOp, a: Value, b: Value) -> Result<Value> {
        let ty = self.b.func.dfg.value_type(a);
        Ok(if ty.is_float() {
            match op {
                BinOp::Add => self.b.ins().fadd(a, b),
                BinOp::Sub => self.b.ins().fsub(a, b),
                BinOp::Mul => self.b.ins().fmul(a, b),
                BinOp::SDiv | BinOp::UDiv => self.b.ins().fdiv(a, b),
                _ => bail!("unsupported float reduction {op:?}"),
            }
        } else {
            match op {
                BinOp::Add => self.b.ins().iadd(a, b),
                BinOp::Sub => self.b.ins().isub(a, b),
                BinOp::Mul => self.b.ins().imul(a, b),
                BinOp::And => self.b.ins().band(a, b),
                BinOp::Or => self.b.ins().bor(a, b),
                BinOp::Xor => self.b.ins().bxor(a, b),
                _ => bail!("unsupported integer reduction {op:?}"),
            }
        })
    }

    fn emit_mem_get(
        &mut self,
        kind: MemAccess,
        dst: ValueId,
        base: ValueId,
        index: ValueId,
    ) -> Result<()> {
        let vbase = self.get(base)?;
        let idx = self.index_as_addr(index)?;
        match kind {
            // Raw bytes: a byte offset with no stride and no header.
            MemAccess::Mem => {
                let ty = self.value_clif_ty(dst)?;
                let addr = self.b.ins().iadd(vbase, idx);
                let v = self.b.ins().load(ty, MemFlagsData::trusted(), addr, 0);
                self.def(dst, v)
            }
            MemAccess::Array => {
                let hl_kind = self.ctx.type_kind(self.f.value_ty(dst).0 as usize)?;
                let ty = abi_class(hl_kind).clif_type().ok_or_else(|| {
                    anyhow!("array element of kind {hl_kind} has no machine type")
                })?;
                let stride = crate::layout::array_elem_size(hl_kind) as i64;
                let byte_off = self.b.ins().imul_imm(idx, stride);
                let addr = self.b.ins().iadd(vbase, byte_off);
                let v = self.b.ins().load(
                    ty,
                    MemFlagsData::trusted(),
                    addr,
                    crate::layout::VARRAY_DATA_OFFSET,
                );
                self.def(dst, v)
            }
            // A raw byte offset read through an unsigned C type, then
            // widened — `*(unsigned char*)` and `*(unsigned short*)`, which
            // is what `ash_interp` does and what HashLink's own opcodes mean.
            MemAccess::I8 | MemAccess::I16 => {
                let ty = if kind == MemAccess::I8 {
                    types::I8
                } else {
                    types::I16
                };
                let addr = self.b.ins().iadd(vbase, idx);
                let raw = self.b.ins().load(ty, MemFlagsData::trusted(), addr, 0);
                let want = self.value_clif_ty(dst)?;
                let v = if want.bits() > ty.bits() {
                    self.b.ins().uextend(want, raw)
                } else {
                    self.coerce(raw, want, Widen::Signed)?
                };
                self.def(dst, v)
            }
        }
    }

    fn emit_mem_set(
        &mut self,
        kind: MemAccess,
        base: ValueId,
        index: ValueId,
        src: ValueId,
    ) -> Result<()> {
        let vbase = self.get(base)?;
        let idx = self.index_as_addr(index)?;
        let raw = self.get(src)?;
        match kind {
            MemAccess::Mem => {
                let addr = self.b.ins().iadd(vbase, idx);
                self.b.ins().store(MemFlagsData::trusted(), raw, addr, 0);
                self.emit_write_barrier(addr, src)?;
                Ok(())
            }
            MemAccess::Array => {
                let hl_kind = self.ctx.type_kind(self.f.value_ty(src).0 as usize)?;
                let ty = abi_class(hl_kind).clif_type().ok_or_else(|| {
                    anyhow!("array element of kind {hl_kind} has no machine type")
                })?;
                let stride = crate::layout::array_elem_size(hl_kind) as i64;
                let byte_off = self.b.ins().imul_imm(idx, stride);
                let addr = self.b.ins().iadd(vbase, byte_off);
                let v = self.coerce(raw, ty, widen_of(hl_kind))?;
                self.b.ins().store(
                    MemFlagsData::trusted(),
                    v,
                    addr,
                    crate::layout::VARRAY_DATA_OFFSET,
                );
                let at = self
                    .b
                    .ins()
                    .iadd_imm(addr, crate::layout::VARRAY_DATA_OFFSET as i64);
                self.emit_write_barrier(at, src)?;
                Ok(())
            }
            MemAccess::I8 | MemAccess::I16 => {
                let ty = if kind == MemAccess::I8 {
                    types::I8
                } else {
                    types::I16
                };
                let addr = self.b.ins().iadd(vbase, idx);
                let widen = self.widen_of_value(src)?;
                let v = self.coerce(raw, ty, widen)?;
                self.b.ins().store(MemFlagsData::trusted(), v, addr, 0);
                Ok(())
            }
        }
    }

    /// `DynGet`: read a field of a dynamic value, resolved by name hash.
    ///
    /// The accessor is chosen by the *destination's* declared kind, not by
    /// anything about the object: the helper reads whatever the field really
    /// holds and casts it to the type asked for, so the choice is a static
    /// property of the instruction. That is why this needs no runtime lookup
    /// and `FieldGet` on an `HVIRTUAL`/`HDYNOBJ` still does.
    ///
    /// No null guard on the object, matching the LLVM tier and HashLink's own
    /// JIT: both call the accessor unconditionally, and the accessor reads
    /// `obj->t->kind` before anything else. `ash_interp` is the odd one out —
    /// it answers null (and no-ops on a set) rather than faulting — so a
    /// program that reaches here with null is a crash under either compiled
    /// tier and a silent null under the interpreter. Adding the branch here
    /// alone would just move the divergence.
    fn emit_dyn_get(&mut self, dst: ValueId, obj: ValueId, field: usize) -> Result<()> {
        let obj_val = self.dyn_obj(obj)?;
        let hash = self.field_hash(field)?;

        let v = self.emit_dyn_get_value(dst, obj_val, hash)?;
        // A void destination still runs the call: the lookup can fall through
        // to a user `__get_field`, which is a side effect.
        self.def(dst, v)
    }

    /// Dynamic getter once the object and field hash have already been
    /// resolved. Virtual field fallback uses the same accessor family.
    fn emit_dyn_get_value(&mut self, dst: ValueId, obj_val: Value, hash: Value) -> Result<Value> {
        let ty = self.f.value_ty(dst);
        let kind = self.ctx.type_kind(ty.0 as usize)?;
        let (addr, shape) = self.ctx.dyn_get_helper(kind)?;

        let mut args = vec![obj_val, hash];
        let mut params = vec![types::I64, types::I32];
        if shape.takes_type() {
            let p = self.ctx.type_ptr(ty.0 as usize)?;
            args.push(self.b.ins().iconst(types::I64, p as i64));
            params.push(types::I64);
        }

        let sig = self.helper_sigref(&params, Some(dyn_value_ty(shape)));
        let callee = self.b.ins().iconst(types::I64, addr as i64);
        let call = self.b.ins().call_indirect(sig, callee, &args);
        Ok(self.b.inst_results(call)[0])
    }

    /// `DynSet`: write a field of a dynamic value, resolved by name hash.
    /// The accessor is chosen by the source's declared kind, the mirror of
    /// [`Self::emit_dyn_get`].
    fn emit_dyn_set(&mut self, obj: ValueId, field: usize, src: ValueId) -> Result<()> {
        let obj_val = self.dyn_obj(obj)?;
        let hash = self.field_hash(field)?;

        self.emit_dyn_set_value(src, obj_val, hash)
    }

    /// Dynamic setter once the object and field hash have already been
    /// resolved. Virtual field fallback uses the same accessor family.
    fn emit_dyn_set_value(&mut self, src: ValueId, obj_val: Value, hash: Value) -> Result<()> {
        let ty = self.f.value_ty(src);
        let kind = self.ctx.type_kind(ty.0 as usize)?;
        let (addr, shape) = self.ctx.dyn_set_helper(kind)?;

        let want = dyn_value_ty(shape);
        let raw = self.get(src)?;
        let have = self.b.func.dfg.value_type(raw);
        // Every narrow kind reaching the `int` accessor — HBOOL, HUI8, HUI16
        // — is unsigned in HashLink, so widening to its `int` parameter is a
        // zero-extension. `coerce` sign-extends, which would turn a byte of
        // 0x80..0xFF into a negative field value.
        let src_val = if have.is_int() && want.is_int() && have.bits() < want.bits() {
            self.b.ins().uextend(want, raw)
        } else {
            self.coerce(raw, want, Widen::Signed)?
        };

        let mut args = vec![obj_val, hash];
        let mut params = vec![types::I64, types::I32];
        if shape.takes_type() {
            let p = self.ctx.type_ptr(ty.0 as usize)?;
            args.push(self.b.ins().iconst(types::I64, p as i64));
            params.push(types::I64);
        }
        args.push(src_val);
        params.push(want);

        let sig = self.helper_sigref(&params, None);
        let callee = self.b.ins().iconst(types::I64, addr as i64);
        self.b.ins().call_indirect(sig, callee, &args);
        Ok(())
    }

    /// The object operand of a dynamic accessor.
    ///
    /// Declines a non-pointer class outright instead of widening it: the
    /// accessors dereference this before looking at anything else, so a
    /// sign-extended scalar would be a wild pointer rather than a wrong
    /// answer.
    fn dyn_obj(&mut self, obj: ValueId) -> Result<Value> {
        if self.class_of(obj)? != AbiClass::Ptr {
            bail!("dynamic field access on a non-pointer object");
        }
        self.get(obj)
    }

    /// Turn one statically typed AIR value into the `vdynamic*` representation
    /// native dynamic helpers consume. Heap values already carry an
    /// `hl_type*` header and are their own box; every non-dynamic kind needs
    /// `hlp_make_dyn` over an addressable copy. Pointer-shaped does not imply
    /// dynamically self-describing: HREF, HBYTES, HTYPE, HABSTRACT, HMETHOD,
    /// HSTRUCT, and HPACKED all carry raw pointers without a `vdynamic`
    /// header. Passing one of those through unchanged makes `hlp_dyn_castp`
    /// interpret the pointed-to payload as an `hl_type*`.
    fn box_dynamic(&mut self, value: ValueId) -> Result<Value> {
        let raw = self.get(value)?;
        let ty = self.f.value_ty(value);
        let kind = self.ctx.type_kind(ty.0 as usize)?;
        if crate::types::kind_is_dynamic(kind) {
            return self.coerce(raw, types::I64, Widen::Signed);
        }

        let slot =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        self.b.ins().stack_store(types::I64, raw, slot, 0);
        let data = self.b.ins().stack_addr(types::I64, slot, 0);
        let type_ptr = self.ctx.type_ptr(ty.0 as usize)?;
        let type_val = self.b.ins().iconst(types::I64, type_ptr as i64);
        let helper = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.make_dyn_helper()? as i64);
        let sig = self.helper_sigref(&[types::I64, types::I64], Some(types::I64));
        let call = self.b.ins().call_indirect(sig, helper, &[data, type_val]);
        Ok(self.b.inst_results(call)[0])
    }

    /// Convert the boxed result of a dynamic call to the destination's
    /// declared machine representation.
    ///
    /// `hlp_dyn_call` and `hlp_vcall_dyn` always return `vdynamic*`. Heap
    /// values may be their own dynamic box, but that does not make the box
    /// pointer interchangeable with every pointer-shaped destination. In
    /// particular, a generic method can return an HOBJ wrapped in an HDYN;
    /// using the wrapper as the object makes its payload look like object
    /// fields. Route reference results through the ordinary checked dynamic
    /// cast so exact object/array types and virtual wrappers are recovered.
    fn unbox_dynamic_result(&mut self, dst: ValueId, boxed: Value) -> Result<Value> {
        let dst_ty = self.f.value_ty(dst);
        let dst_kind = self.ctx.type_kind(dst_ty.0 as usize)?;
        if abi_class(dst_kind) != AbiClass::Ptr {
            let (addr, shape) = self.ctx.dyn_unbox_helper(dst_kind)?;
            let callee = self.b.ins().iconst(types::I64, addr as i64);
            let sig = self.helper_sigref(&[types::I64], Some(dyn_value_ty(shape)));
            let call = self.b.ins().call_indirect(sig, callee, &[boxed]);
            return Ok(self.b.inst_results(call)[0]);
        }

        if dst_kind == hl::hl_type_kind_HDYN {
            return Ok(boxed);
        }

        let dyn_type_index = self
            .ctx
            .bytecode()?
            .types
            .iter()
            .position(|ty| ty.kind == hl::hl_type_kind_HDYN)
            .ok_or_else(|| anyhow!("module has no HDYN runtime type"))?;
        let src_type = self.ctx.type_ptr(dyn_type_index)?;
        let dst_type = self.ctx.type_ptr(dst_ty.0 as usize)?;
        let slot =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        self.b.ins().stack_store(types::I64, boxed, slot, 0);
        let data = self.b.ins().stack_addr(types::I64, slot, 0);
        let src_type = self.b.ins().iconst(types::I64, src_type as i64);
        let dst_type = self.b.ins().iconst(types::I64, dst_type as i64);
        let helper = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.dyn_castp_helper()? as i64);
        let sig = self.helper_sigref(&[types::I64, types::I64, types::I64], Some(types::I64));
        let call = self
            .b
            .ins()
            .call_indirect(sig, helper, &[data, src_type, dst_type]);
        Ok(self.b.inst_results(call)[0])
    }

    /// The collision-resolved field-name hash as an immediate. Resolving it
    /// also caches the UTF-16 spelling in ash_std, which Reflect.fields needs
    /// to map dynamic-object hashes back to names.
    fn field_hash(&mut self, field: usize) -> Result<Value> {
        let h = self.ctx.field_name_hash(field)?;
        Ok(self.b.ins().iconst(types::I32, h as i64))
    }

    fn emit_cast(&mut self, kind: CastKind, dst: ValueId, src: ValueId) -> Result<()> {
        let v = self.get(src)?;
        let t = self.b.func.dfg.value_type(v);
        let r = match kind {
            CastKind::UnsafeCast => v,
            // Saturating: the non-saturating conversion traps on NaN and on
            // out-of-range inputs, which would abort the process where LLVM's
            // `fptosi` is merely undefined.
            CastKind::ToInt => {
                if t.is_float() {
                    self.b.ins().fcvt_to_sint_sat(types::I32, v)
                } else {
                    let widen = self.widen_of_value(src)?;
                    self.coerce(v, types::I32, widen)?
                }
            }
            CastKind::ToSFloat => {
                if t.is_float() {
                    self.coerce(v, types::F64, Widen::Signed)?
                } else if self.widen_of_value(src)? == Widen::Unsigned {
                    self.b.ins().fcvt_from_uint(types::F64, v)
                } else {
                    self.b.ins().fcvt_from_sint(types::F64, v)
                }
            }
            CastKind::ToUFloat => {
                if t.is_float() {
                    self.coerce(v, types::F64, Widen::Signed)?
                } else {
                    self.b.ins().fcvt_from_uint(types::F64, v)
                }
            }
            // The three helper-backed casts. Each mirrors the LLVM tier's
            // choice of helper; the argument each one wants is the reason
            // they are not one shared shape.
            CastKind::ToDyn => {
                // Pointer-shaped heap values are already dynamic values;
                // primitives and abstracts are boxed by the shared helper.
                self.box_dynamic(src)?
            }
            CastKind::SafeCast => {
                let dst_kind = self.ctx.type_kind(self.f.value_ty(dst).0 as usize)?;
                let src_ty = self.f.value_ty(src);
                let src_kind = self.ctx.type_kind(src_ty.0 as usize)?;
                if abi_class(dst_kind) != AbiClass::Ptr {
                    // SafeCast is checked even when the source's static type
                    // is not Dynamic. Returning `v` here used to turn
                    // `cast("foo", Int)` into the low 32 bits of the String
                    // object's address instead of raising. Materialize the
                    // source exactly as HashLink's helpers expect and let
                    // them either coerce a numeric/null value or throw.
                    let slot = self.b.create_sized_stack_slot(StackSlotData::new(
                        StackSlotKind::ExplicitSlot,
                        8,
                        3,
                    ));
                    self.b.ins().stack_store(t, v, slot, 0);
                    let data = self.b.ins().stack_addr(types::I64, slot, 0);
                    let src_type = self.ctx.type_ptr(src_ty.0 as usize)?;
                    let dst_type = self.ctx.type_ptr(self.f.value_ty(dst).0 as usize)?;
                    let src_type = self.b.ins().iconst(types::I64, src_type as i64);
                    let dst_type = self.b.ins().iconst(types::I64, dst_type as i64);
                    let (addr, shape, takes_dst_type) = self.ctx.scalar_cast_helper(dst_kind)?;
                    let callee = self.b.ins().iconst(types::I64, addr as i64);
                    let (sig, call) = if takes_dst_type {
                        let sig = self.helper_sigref(
                            &[types::I64, types::I64, types::I64],
                            Some(dyn_value_ty(shape)),
                        );
                        let call =
                            self.b
                                .ins()
                                .call_indirect(sig, callee, &[data, src_type, dst_type]);
                        (sig, call)
                    } else {
                        let sig = self
                            .helper_sigref(&[types::I64, types::I64], Some(dyn_value_ty(shape)));
                        let call = self.b.ins().call_indirect(sig, callee, &[data, src_type]);
                        (sig, call)
                    };
                    let _ = sig;
                    self.b.inst_results(call)[0]
                } else {
                    let sp = self.ctx.type_ptr(src_ty.0 as usize)?;
                    let dp = self.ctx.type_ptr(self.f.value_ty(dst).0 as usize)?;
                    // `hlp_dyn_castp` takes `void *data`, where `data` points
                    // to the source value in its native representation.
                    // Passing a pointer value itself makes the helper read an
                    // object header as the slot; coercing a float to i64 is
                    // not a legal representation conversion. LLVM passes its
                    // register alloca here, so materialize the equivalent
                    // Cranelift slot for every source class.
                    let slot = self.b.create_sized_stack_slot(StackSlotData::new(
                        StackSlotKind::ExplicitSlot,
                        8,
                        3,
                    ));
                    self.b.ins().stack_store(types::I64, v, slot, 0);
                    let data = self.b.ins().stack_addr(types::I64, slot, 0);
                    let stv = self.b.ins().iconst(types::I64, sp as i64);
                    let dtv = self.b.ins().iconst(types::I64, dp as i64);
                    let callee = self
                        .b
                        .ins()
                        .iconst(types::I64, self.ctx.dyn_castp_helper()? as i64);
                    let sig =
                        self.helper_sigref(&[types::I64, types::I64, types::I64], Some(types::I64));
                    let call = self.b.ins().call_indirect(sig, callee, &[data, stv, dtv]);
                    self.b.inst_results(call)[0]
                }
            }
            CastKind::ToVirtual => {
                let dp = self.ctx.type_ptr(self.f.value_ty(dst).0 as usize)?;
                let vt = self.b.ins().iconst(types::I64, dp as i64);
                let obj = self.coerce(v, types::I64, Widen::Signed)?;
                let callee = self
                    .b
                    .ins()
                    .iconst(types::I64, self.ctx.to_virtual_helper()? as i64);
                let sig = self.helper_sigref(&[types::I64, types::I64], Some(types::I64));
                let call = self.b.ins().call_indirect(sig, callee, &[vt, obj]);
                self.b.inst_results(call)[0]
            }
        };
        self.def_from(dst, src, r)
    }

    /// Read word 0 of `p`, answering `fallback` when `p` is null.
    ///
    /// The branch is the interpreters' behaviour, not decoration: a null
    /// receiver reaching `GetType` / `GetTID` gets the register's declared
    /// type there, and this tier is checked against them. The LLVM tier
    /// faults on that input instead.
    fn guarded_header_load(&mut self, p: Value, ty: Type, fallback: Value) -> Result<Value> {
        let load_bb = self.b.create_block();
        let null_bb = self.b.create_block();
        let join_bb = self.b.create_block();
        let out = self.b.append_block_param(join_bb, ty);

        self.b.ins().brif(p, load_bb, &[], null_bb, &[]);

        self.b.switch_to_block(load_bb);
        let loaded = self.b.ins().load(ty, MemFlagsData::trusted(), p, 0);
        self.b.ins().jump(join_bb, &[BlockArg::Value(loaded)]);

        self.b.switch_to_block(null_bb);
        self.b.ins().jump(join_bb, &[BlockArg::Value(fallback)]);

        self.b.switch_to_block(join_bb);
        Ok(out)
    }

    /// `if value == null throw`.
    ///
    /// Throwing *out* of a Cranelift frame is sound: `hlp_error` longjmps to
    /// the interpreter's per-call trap, strictly outside this frame. Only
    /// resuming *into* one would need more.
    fn emit_null_check(&mut self, value: ValueId) -> Result<()> {
        if self.class_of(value)? != AbiClass::Ptr {
            return Ok(()); // scalars are never null
        }
        let v = self.get(value)?;
        let throw_block = self.b.create_block();
        let cont_block = self.b.create_block();
        self.b.ins().brif(v, cont_block, &[], throw_block, &[]);

        self.b.switch_to_block(throw_block);
        let addr = self.ctx.hl_error_addr()?;
        let msg = self.ctx.utf16_message("Null access");
        let sig = self.helper_sigref(&[types::I64], None);
        let callee = self.b.ins().iconst(types::I64, addr as i64);
        let msg_val = self.b.ins().iconst(types::I64, msg as i64);
        self.b.ins().call_indirect(sig, callee, &[msg_val]);
        self.b
            .ins()
            .trap(cranelift_codegen::ir::TrapCode::unwrap_user(1));

        self.b.switch_to_block(cont_block);
        Ok(())
    }

    fn emit_binop(&mut self, op: BinOp, dst: ValueId, a: ValueId, b: ValueId) -> Result<()> {
        let va = self.get(a)?;
        let vb = self.get(b)?;
        let ta = self.b.func.dfg.value_type(va);
        let tb = self.b.func.dfg.value_type(vb);
        if ta != tb {
            bail!("mismatched operand types {ta}/{tb}");
        }
        // HUI8 and HUI16 operands keep their narrow width here, and they are
        // unsigned: read at that width, the signed forms answer for a
        // different number. The other tiers hold these in an i32 that is
        // already zero-extended, which is why only this one has to say so.
        let op = if self.widen_of_value(a)? == Widen::Unsigned {
            match op {
                BinOp::SDiv => BinOp::UDiv,
                BinOp::SMod => BinOp::UMod,
                BinOp::SShr => BinOp::UShr,
                other => other,
            }
        } else {
            op
        };
        let r = if ta.lane_type().is_float() {
            match op {
                BinOp::Add => self.b.ins().fadd(va, vb),
                BinOp::Sub => self.b.ins().fsub(va, vb),
                BinOp::Mul => self.b.ins().fmul(va, vb),
                BinOp::SDiv | BinOp::UDiv => self.b.ins().fdiv(va, vb),
                BinOp::SMod | BinOp::UMod => {
                    let addr = if ta == types::F32 {
                        ash_fmod_f32 as usize
                    } else {
                        ash_fmod_f64 as usize
                    };
                    let callee = self.b.ins().iconst(types::I64, addr as i64);
                    let sig = self.helper_sigref(&[ta, ta], Some(ta));
                    let call = self.b.ins().call_indirect(sig, callee, &[va, vb]);
                    self.b.inst_results(call)[0]
                }
                _ => bail!("bitwise op on floats"),
            }
        } else {
            match op {
                BinOp::Add => self.b.ins().iadd(va, vb),
                BinOp::Sub => self.b.ins().isub(va, vb),
                BinOp::Mul => match self.int_const_of(b) {
                    Some(c) => self.const_mul(va, ta, c),
                    None => self.b.ins().imul(va, vb),
                },
                BinOp::And => self.b.ins().band(va, vb),
                BinOp::Or => self.b.ins().bor(va, vb),
                BinOp::Xor => self.b.ins().bxor(va, vb),
                // Cranelift masks the shift amount to the operand width, the
                // same as the aarch64 instruction the LLVM tier lowers to.
                BinOp::Shl => self.b.ins().ishl(va, vb),
                BinOp::SShr => self.b.ins().sshr(va, vb),
                BinOp::UShr => self.b.ins().ushr(va, vb),
                BinOp::SDiv | BinOp::UDiv | BinOp::SMod | BinOp::UMod => {
                    match self.int_const_of(b) {
                        Some(c) => self.const_div(va, ta, op, c),
                        None => self.guarded_div(va, vb, ta, op),
                    }
                }
            }
        };
        self.def_from(dst, a, r)
    }

    /// `v` as the address of its cell in this frame when a `CellRef` defines
    /// it, else None.
    fn emit_cell_ref_def(&mut self, v: ValueId) -> Result<Option<Value>> {
        let cell = self
            .f
            .blocks
            .iter()
            .flat_map(|b| b.instrs.iter())
            .find_map(|i| match i {
                Instr::CellRef { dst, cell } if *dst == v => Some(*cell),
                _ => None,
            });
        let Some(cell) = cell else {
            return Ok(None);
        };
        let slot = self.cell_slot(cell)?;
        Ok(Some(self.b.ins().stack_addr(types::I64, slot, 0)))
    }

    /// `v` as a fresh constant when an `Int`, `Float`, `Bool` or `Null`
    /// instruction defines it, else None.
    fn emit_constant_def(&mut self, v: ValueId) -> Result<Option<Value>> {
        let mut found = None;
        'scan: for blk in &self.f.blocks {
            for ins in &blk.instrs {
                match ins {
                    Instr::Int { dst, idx } if *dst == v => {
                        found = Some(Instr::Int {
                            dst: *dst,
                            idx: *idx,
                        });
                        break 'scan;
                    }
                    Instr::Float { dst, idx } if *dst == v => {
                        found = Some(Instr::Float {
                            dst: *dst,
                            idx: *idx,
                        });
                        break 'scan;
                    }
                    Instr::Bool { dst, value } if *dst == v => {
                        found = Some(Instr::Bool {
                            dst: *dst,
                            value: *value,
                        });
                        break 'scan;
                    }
                    Instr::Null { dst } if *dst == v => {
                        found = Some(Instr::Null { dst: *dst });
                        break 'scan;
                    }
                    _ => {}
                }
            }
        }
        Ok(match found {
            Some(Instr::Int { idx, .. }) => {
                let module = self.ctx.module();
                let val = self
                    .f
                    .int_at(idx, |i| module.int_value(i))
                    .ok_or_else(|| anyhow!("int constant {idx} out of range"))?;
                Some(self.b.ins().iconst(types::I32, val as i64))
            }
            Some(Instr::Float { idx, .. }) => {
                let val = self
                    .ctx
                    .module()
                    .float_value(idx)
                    .ok_or_else(|| anyhow!("float constant {idx} out of range"))?;
                Some(self.b.ins().f64const(val))
            }
            Some(Instr::Bool { value, .. }) => {
                Some(self.b.ins().iconst(types::I8, i64::from(value)))
            }
            Some(Instr::Null { .. }) => {
                let ty = self.value_clif_ty(v)?;
                if ty.is_float() {
                    None
                } else {
                    Some(self.b.ins().iconst(ty, 0))
                }
            }
            _ => None,
        })
    }

    /// The literal behind `v` when its definition is `Instr::Int`. Divisions
    /// are rare enough that a scan beats carrying a map.
    fn int_const_of(&self, v: ValueId) -> Option<i64> {
        for blk in &self.f.blocks {
            for ins in &blk.instrs {
                if let Instr::Int { dst, idx } = ins {
                    if *dst == v {
                        // Through `int_at`: a minted constant is named by an
                        // index past the pool, and the pool alone answers None
                        // for it, silently skipping the peephole.
                        return self
                            .f
                            .int_at(*idx, |i| self.ctx.module().int_value(i))
                            .map(|i| i as i64);
                    }
                }
            }
        }
        None
    }

    /// Multiplication by a compile-time constant, strength-reduced.
    ///
    /// `imul` is a 3-cycle-latency instruction, and when the multiply sits on
    /// a loop-carried dependence every one of those cycles is the loop's
    /// period. Shifts and adds are one cycle each, so a constant one away
    /// from a power of two costs two cycles instead of three — which is the
    /// whole gap on the call benchmarks, whose accumulator is `sum * 31`:
    /// gcc emits `(sum << 5) - sum` there and runs the loop in 3 cycles
    /// against our 4, a 1.33x ratio that matched the measured 99ms against
    /// 76ms almost exactly.
    ///
    /// Only the forms that are unambiguously cheaper are taken. A general
    /// decomposition into shift-add chains can cost more than the multiply it
    /// replaces once it needs three or more terms, and Cranelift's own
    /// lowering already handles the plain powers of two.
    fn const_mul(&mut self, va: Value, ty: Type, c: i64) -> Value {
        let bits = i64::from(ty.bits());
        let pow2 = |v: i64| v > 0 && v & (v - 1) == 0;
        // Shifting by the full width is undefined; leave those to `imul`.
        let fits = |k: u32| i64::from(k) < bits;

        match c {
            0 => self.b.ins().iconst(ty, 0),
            1 => va,
            -1 => self.b.ins().ineg(va),
            _ if pow2(c) && fits(c.trailing_zeros()) => {
                self.b.ins().ishl_imm(va, i64::from(c.trailing_zeros()))
            }
            // 2^k - 1, e.g. 31 => (x << 5) - x
            _ if c > 0 && pow2(c + 1) && fits((c + 1).trailing_zeros()) => {
                let sh = self
                    .b
                    .ins()
                    .ishl_imm(va, i64::from((c + 1).trailing_zeros()));
                self.b.ins().isub(sh, va)
            }
            // 2^k + 1, e.g. 33 => (x << 5) + x
            _ if c > 1 && pow2(c - 1) && fits((c - 1).trailing_zeros()) => {
                let sh = self
                    .b
                    .ins()
                    .ishl_imm(va, i64::from((c - 1).trailing_zeros()));
                self.b.ins().iadd(sh, va)
            }
            _ => {
                let vb = self.b.ins().iconst(ty, c);
                self.b.ins().imul(va, vb)
            }
        }
    }

    /// Division/remainder by a compile-time constant. The zero and INT_MIN/-1
    /// guards of [`guarded_div`] fold away, and a power-of-two divisor
    /// strength-reduces to shifts and masks — Cranelift's mid-end does not do
    /// this for `srem`/`sdiv`, and on x86-64 the difference is a ~25-cycle
    /// `idiv` per iteration in a `% 8` reduction loop. Semantics are HL's:
    /// truncated division, remainder takes the dividend's sign, and the
    /// INT_MIN edge cases wrap exactly as the guarded path's answers do.
    fn const_div(&mut self, va: Value, ty: Type, op: BinOp, c: i64) -> Value {
        let bits = i64::from(ty.bits());
        let abs = c.unsigned_abs() as i64;
        if c == 0 {
            // HL yields 0 for a zero divisor (division) and 0 for modulo.
            return self.b.ins().iconst(ty, 0);
        }
        if abs == 1 {
            return match op {
                // x / -1 = -x; `ineg` wraps, which is exactly the
                // INT_MIN / -1 answer the guarded path selects.
                BinOp::SDiv if c < 0 => self.b.ins().ineg(va),
                BinOp::SDiv | BinOp::UDiv => va,
                _ => self.b.ins().iconst(ty, 0),
            };
        }
        let pow2 = abs & (abs - 1) == 0;
        if pow2 && matches!(op, BinOp::SDiv | BinOp::SMod) {
            let k = i64::from(abs.trailing_zeros());
            // Truncated division needs the bias 2^k - 1 added for negative
            // dividends; the arithmetic shift of the sign produces it.
            let sign = self.b.ins().sshr_imm(va, bits - 1);
            let bias = self.b.ins().ushr_imm(sign, bits - k);
            let sum = self.b.ins().iadd(va, bias);
            return match op {
                BinOp::SDiv => {
                    let q = self.b.ins().sshr_imm(sum, k);
                    if c < 0 { self.b.ins().ineg(q) } else { q }
                }
                _ => {
                    // Remainder keeps the dividend's sign: mask the biased
                    // value, un-bias. |x % c| depends only on |c|.
                    let m = self.b.ins().band_imm(sum, abs - 1);
                    self.b.ins().isub(m, bias)
                }
            };
        }
        if pow2 && c > 0 {
            match op {
                BinOp::UDiv => return self.b.ins().ushr_imm(va, abs.trailing_zeros() as i64),
                BinOp::UMod => return self.b.ins().band_imm(va, abs - 1),
                _ => {}
            }
        }
        // Any other non-zero, non-(-1) constant: the guards can never fire,
        // so emit the raw operation. (-1 is handled above for signed; for
        // unsigned it is just a huge divisor and this is still exact.)
        let vb = self.b.ins().iconst(ty, c);
        match op {
            BinOp::SDiv => self.b.ins().sdiv(va, vb),
            BinOp::UDiv => self.b.ins().udiv(va, vb),
            BinOp::SMod => self.b.ins().srem(va, vb),
            _ => self.b.ins().urem(va, vb),
        }
    }

    /// Integer division and remainder without Cranelift's trapping edge cases.
    ///
    /// CLIF `sdiv`/`srem`/`udiv`/`urem` trap on a zero divisor (and, signed,
    /// on `INT_MIN / -1`) — a process abort, where the interpreter merely
    /// errors. Normalise the divisor and select instead: zero divisor yields
    /// 0, and `INT_MIN / -1` yields the `wrapping_div` / `wrapping_rem`
    /// answers. This mirrors [`super::lower`] exactly, because the two tiers
    /// must agree on the same program.
    fn guarded_div(&mut self, va: Value, vb: Value, ty: Type, op: BinOp) -> Value {
        let signed = matches!(op, BinOp::SDiv | BinOp::SMod);
        let is_div = matches!(op, BinOp::SDiv | BinOp::UDiv);

        let zero_div = self.b.ins().icmp_imm_s(IntCC::Equal, vb, 0);
        let bad = if signed {
            let min = 1i64 << (ty.bits() - 1);
            let a_is_min = self
                .b
                .ins()
                .icmp_imm_s(IntCC::Equal, va, min.wrapping_neg());
            let b_is_neg1 = self.b.ins().icmp_imm_s(IntCC::Equal, vb, -1);
            let overflow = self.b.ins().band(a_is_min, b_is_neg1);
            self.b.ins().bor(zero_div, overflow)
        } else {
            zero_div
        };

        let one = self.b.ins().iconst(ty, 1);
        let safe_b = self.b.ins().select(bad, one, vb);
        let quot = match op {
            BinOp::SDiv => self.b.ins().sdiv(va, safe_b),
            BinOp::UDiv => self.b.ins().udiv(va, safe_b),
            BinOp::SMod => self.b.ins().srem(va, safe_b),
            _ => self.b.ins().urem(va, safe_b),
        };

        let zero = self.b.ins().iconst(ty, 0);
        let fallback = if is_div {
            self.b.ins().select(zero_div, zero, va)
        } else {
            zero
        };
        self.b.ins().select(bad, fallback, quot)
    }

    // ── Enums ───────────────────────────────────────────────────────────────

    /// The decoded description of one enum construct.
    ///
    /// Looking it up also proves the construct index is in range, which
    /// `hlp_alloc_enum` does not check for itself — it indexes the construct
    /// array to size the allocation, so a bad index there is a wild read.
    fn enum_construct(
        &self,
        enum_ty: AirTypeRef,
        construct: usize,
    ) -> Result<&crate::types::HLEnumConstruct> {
        let idx = enum_ty.0 as usize;
        let tenum = self
            .ctx
            .bytecode()?
            .types
            .get(idx)
            .and_then(|t| t.tenum.as_ref())
            .ok_or_else(|| anyhow!("enum access on type {idx}, which is not an enum"))?;
        tenum
            .constructs
            .get(construct)
            .ok_or_else(|| anyhow!("enum type {idx} has no construct {construct}"))
    }

    /// Byte offset and machine type of one parameter of an enum construct.
    ///
    /// The offsets are the loader's: HL bytecode names a construct's
    /// parameter types and nothing else, so `DecodedBytecode` computes the
    /// venum layout at load time and every tier reads it from there rather
    /// than laying the payload out again.
    fn enum_param(
        &self,
        enum_ty: AirTypeRef,
        construct: usize,
        field: usize,
    ) -> Result<(i32, Type)> {
        let c = self.enum_construct(enum_ty, construct)?;
        let (off, param) = c
            .offsets
            .get(field)
            .zip(c.params.get(field))
            .map(|(off, param)| (*off, param.0))
            .ok_or_else(|| {
                anyhow!(
                    "construct {construct} of enum {} has no parameter {field}",
                    enum_ty.0
                )
            })?;
        let kind = self.ctx.type_kind(param)?;
        let ty = abi_class(kind)
            .clif_type()
            .ok_or_else(|| anyhow!("enum parameter of kind {kind} has no machine type"))?;
        Ok((off, ty))
    }

    /// The allocation `EnumAlloc` and `MakeEnum` share:
    /// `hlp_alloc_enum(t, construct)`, which sizes the venum from the
    /// construct and zeroes the payload when it holds pointers.
    ///
    /// `t` is the runtime `hl_type*`, not a description of one — the
    /// allocator reads `tenum` off it, and the header keeps it for
    /// `EnumIndex` and the dynamic side to read back.
    fn emit_enum_alloc(&mut self, enum_ty: AirTypeRef, construct: usize) -> Result<Value> {
        let idx = enum_ty.0 as usize;
        let kind = self.ctx.type_kind(idx)?;
        if kind != hl::hl_type_kind_HENUM {
            bail!("enum allocation on type kind {kind}");
        }
        self.enum_construct(enum_ty, construct)?;
        let helper = self.ctx.alloc_enum_helper()?;
        let type_ptr = self.ctx.type_ptr(idx)?;

        let callee = self.b.ins().iconst(types::I64, helper as i64);
        let t = self.b.ins().iconst(types::I64, type_ptr as i64);
        let ci = self.b.ins().iconst(types::I32, construct as i64);
        let sig = self.helper_sigref(&[types::I64, types::I32], Some(types::I64));
        let call = self.b.ins().call_indirect(sig, callee, &[t, ci]);
        Ok(self.b.inst_results(call)[0])
    }

    // ── Calls ───────────────────────────────────────────────────────────────

    fn helper_sigref(&mut self, params: &[Type], ret: Option<Type>) -> SigRef {
        let mut sig = Signature::new(self.ctx.call_conv());
        for p in params {
            sig.params.push(AbiParam::new(*p));
        }
        if let Some(r) = ret {
            sig.returns.push(AbiParam::new(r));
        }
        self.b.import_signature(sig)
    }

    /// `StaticClosure` / `InstanceClosure`: allocate a `vclosure` over a
    /// bytecode function, optionally binding a receiver.
    ///
    /// The function address is LOADED from `functions_ptrs[findex]` rather
    /// than baked in, for the same reason the LLVM tier loads it: the slot
    /// holds a stub sentinel until that function is promoted, and a closure
    /// built from a baked-in stale address would keep calling the stub after
    /// the real code exists. Loading at construction time also means a
    /// closure made after promotion carries the compiled address directly.
    fn emit_static_closure(
        &mut self,
        dst: ValueId,
        fun: usize,
        value: Option<ValueId>,
    ) -> Result<()> {
        let slot_addr = self.ctx.function_slot_addr(fun)?;
        let slot = self.b.ins().iconst(types::I64, slot_addr as i64);
        let fn_addr = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), slot, 0);

        let type_ptr = self.ctx.func_type_ptr(fun)?;
        let ty = self.b.ins().iconst(types::I64, type_ptr as i64);

        let helper = self.ctx.closure_helper(value.is_some())?;
        let callee = self.b.ins().iconst(types::I64, helper as i64);

        let mut args = vec![ty, fn_addr];
        let mut params = vec![types::I64, types::I64];
        if let Some(v) = value {
            let raw = self.get(v)?;
            args.push(self.coerce(raw, types::I64, Widen::Signed)?);
            params.push(types::I64);
        }
        let sig = self.helper_sigref(&params, Some(types::I64));
        let call = self.b.ins().call_indirect(sig, callee, &args);
        let out = self.b.inst_results(call)[0];
        self.def(dst, out)
    }

    /// `VirtualClosure`: bind the receiver to the implementation currently
    /// installed in its runtime vtable. `field` is the vtable `pindex`, not a
    /// position in the static proto array; inherited methods therefore require
    /// the same super-chain search as `CallMethod`.
    fn emit_virtual_closure(&mut self, dst: ValueId, obj: ValueId, field: usize) -> Result<()> {
        let obj_type_idx = self.f.value_ty(obj).0 as usize;
        let bytecode = self.ctx.bytecode()?;
        let kind = self.ctx.type_kind(obj_type_idx)?;
        if kind != hl::hl_type_kind_HOBJ && kind != hl::hl_type_kind_HSTRUCT {
            bail!("VirtualClosure on type kind {kind}");
        }

        let findex = {
            let mut current = bytecode.types[obj_type_idx].obj.as_ref();
            let mut found = None;
            while let Some(info) = current {
                if let Some(proto) = info.proto.iter().find(|p| p.pindex as usize == field) {
                    found = Some(proto.findex as usize);
                    break;
                }
                current = info
                    .super_
                    .as_ref()
                    .and_then(|s| bytecode.types[s.0].obj.as_ref());
            }
            found.ok_or_else(|| {
                anyhow!("VirtualClosure: no proto pindex {field} on type {obj_type_idx}")
            })?
        };

        let receiver = self.coerce(self.get(obj)?, types::I64, Widen::Signed)?;
        let runtime_type = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), receiver, 0);
        let init = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.get_obj_proto_helper()? as i64);
        let init_sig = self.helper_sigref(&[types::I64], Some(types::I64));
        self.b.ins().call_indirect(init_sig, init, &[runtime_type]);
        let vtable = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), runtime_type, 16);
        let method = self.b.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            vtable,
            (field * std::mem::size_of::<usize>()) as i32,
        );

        let full_type = self.ctx.func_type_ptr(findex)?;
        let type_value = self.b.ins().iconst(types::I64, full_type as i64);
        let alloc = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.closure_helper(true)? as i64);
        let alloc_sig = self.helper_sigref(&[types::I64, types::I64, types::I64], Some(types::I64));
        let call = self
            .b
            .ins()
            .call_indirect(alloc_sig, alloc, &[type_value, method, receiver]);
        let closure = self.b.inst_results(call)[0];
        self.def(dst, closure)
    }

    /// `CallClosure`: call through a `vclosure`, prepending its bound value
    /// when it has one.
    ///
    /// vclosure layout, which this reads directly rather than through a
    /// helper: `t` at 0, `fun` at 8, `hasValue` (i32) at 16, `value` at 24.
    /// `hasValue` is a runtime property of the closure, not of the call
    /// site, so both shapes are emitted and selected at run time — a bound
    /// closure takes the receiver as its first argument.
    fn emit_call_closure(&mut self, dst: ValueId, fun: ValueId, args: &[ValueId]) -> Result<()> {
        let fun_kind = self.ctx.type_kind(self.f.value_ty(fun).0 as usize)?;
        if !matches!(fun_kind, hl::hl_type_kind_HFUN | hl::hl_type_kind_HMETHOD) {
            return self.emit_dynamic_call_closure(dst, fun, args);
        }

        let closure = self.coerce(self.get(fun)?, types::I64, Widen::Signed)?;
        let runtime_type = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), closure, 0);
        let expected_type = self.ctx.type_ptr(self.f.value_ty(fun).0 as usize)?;
        let expected_type = self.b.ins().iconst(types::I64, expected_type as i64);
        let pointer_exact = self.b.ins().icmp(IntCC::Equal, runtime_type, expected_type);
        // A bound method carries the closure type embedded in its full
        // function type, while AIR's register can refer to an independently
        // interned but structurally identical HFUN. Pointer identity sent
        // those ordinary calls through `hlp_dyn_call`; on AArch64 that also
        // exposed the generic marshaller to I64 arguments unnecessarily.
        // HashLink type equality is structural for function signatures, so
        // use the runtime's own predicate to choose the direct ABI path.
        let structural_bb = self.b.create_block();
        let direct_bb = self.b.create_block();
        let dynamic_bb = self.b.create_block();
        let merge_bb = self.b.create_block();
        let result_ty = if self.is_void(dst) {
            None
        } else {
            Some(self.value_clif_ty(dst)?)
        };
        if let Some(ty) = result_ty {
            self.b.append_block_param(merge_bb, ty);
        }
        self.b
            .ins()
            .brif(pointer_exact, direct_bb, &[], structural_bb, &[]);

        // Pointer identity is overwhelmingly the ordinary case and costs one
        // compare. Only independently interned but structurally equivalent
        // signatures need the runtime equality helper.
        self.b.switch_to_block(structural_bb);
        let same_type = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.same_type_addr()? as i64);
        let same_type_sig = self.helper_sigref(&[types::I64, types::I64], Some(types::I8));
        let same_type_call =
            self.b
                .ins()
                .call_indirect(same_type_sig, same_type, &[runtime_type, expected_type]);
        let structurally_exact = self.b.inst_results(same_type_call)[0];
        self.b
            .ins()
            .brif(structurally_exact, direct_bb, &[], dynamic_bb, &[]);

        self.b.switch_to_block(direct_bb);
        let direct = self.emit_direct_call_closure(closure, dst, args)?;
        let direct_args: Vec<BlockArg> = direct.into_iter().map(BlockArg::Value).collect();
        self.b.ins().jump(merge_bb, &direct_args);

        self.b.switch_to_block(dynamic_bb);
        let dynamic = self.emit_dynamic_call_closure_value(dst, closure, args)?;
        let dynamic_args: Vec<BlockArg> = dynamic.into_iter().map(BlockArg::Value).collect();
        self.b.ins().jump(merge_bb, &dynamic_args);

        self.b.switch_to_block(merge_bb);
        if result_ty.is_some() {
            self.def(dst, self.b.block_params(merge_bb)[0])?;
        } else {
            self.define_void_word_if_used(dst);
        }
        Ok(())
    }

    /// Fast closure call for an exact runtime/static function-type match.
    fn emit_direct_call_closure(
        &mut self,
        closure: Value,
        dst: ValueId,
        args: &[ValueId],
    ) -> Result<Option<Value>> {
        let fn_addr = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), closure, 8);
        let has_value = self
            .b
            .ins()
            .load(types::I32, MemFlagsData::trusted(), closure, 16);
        let bound_value = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), closure, 24);

        // Argument classes come from the closure's own signature in AIR: the
        // destination's type gives the return, the argument values give the
        // parameters.
        let mut arg_vals = Vec::with_capacity(args.len() + 1);
        let mut classes = Vec::with_capacity(args.len() + 1);
        for a in args {
            let c = argument_abi_class(self.ctx.type_kind(self.f.value_ty(*a).0 as usize)?);
            let want = c
                .clif_type()
                .ok_or_else(|| anyhow!("void argument to closure call"))?;
            let raw = self.get(*a)?;
            let widen = self.widen_of_value(*a)?;
            arg_vals.push(self.coerce(raw, want, widen)?);
            classes.push(c);
        }
        let ret_class = if self.is_void(dst) {
            AbiClass::Void
        } else {
            self.class_of(dst)?
        };

        let bound_bb = self.b.create_block();
        let plain_bb = self.b.create_block();
        let merge_bb = self.b.create_block();
        if let Some(t) = ret_class.clif_type() {
            self.b.append_block_param(merge_bb, t);
        }
        self.b.ins().brif(has_value, bound_bb, &[], plain_bb, &[]);

        // Bound: the receiver is argument zero.
        self.b.switch_to_block(bound_bb);
        let mut bound_args = vec![bound_value];
        bound_args.extend_from_slice(&arg_vals);
        let mut bound_classes = vec![AbiClass::Ptr];
        bound_classes.extend_from_slice(&classes);
        let r = self.stub_guarded_indirect(fn_addr, &bound_args, &bound_classes, ret_class)?;
        let bound_out: Vec<BlockArg> = r.into_iter().map(BlockArg::Value).collect();
        self.b.ins().jump(merge_bb, &bound_out);

        self.b.switch_to_block(plain_bb);
        let r = self.stub_guarded_indirect(fn_addr, &arg_vals, &classes, ret_class)?;
        let plain_out: Vec<BlockArg> = r.into_iter().map(BlockArg::Value).collect();
        self.b.ins().jump(merge_bb, &plain_out);

        self.b.switch_to_block(merge_bb);
        Ok(ret_class
            .clif_type()
            .map(|_| self.b.block_params(merge_bb)[0]))
    }

    /// Call a closure whose AIR type does not carry its concrete function
    /// signature. A direct indirect-call cannot be correct here: a getter
    /// fetched through `Reflect.getProperty`, for example, is `Dynamic` at
    /// the call site but may return an unboxed `Int`. Treating that machine
    /// result as the site's `vdynamic*` gives pointers such as `0x5`.
    ///
    /// The runtime helper reads the closure's actual `hl_type`, boxes each
    /// argument according to that signature, and always returns a boxed
    /// value. We only pay for this path at an explicitly dynamic boundary;
    /// ordinary `HFUN`/`HMETHOD` calls retain the direct fast path above.
    fn emit_dynamic_call_closure(
        &mut self,
        dst: ValueId,
        fun: ValueId,
        args: &[ValueId],
    ) -> Result<()> {
        let closure = self.coerce(self.get(fun)?, types::I64, Widen::Signed)?;
        let value = self.emit_dynamic_call_closure_value(dst, closure, args)?;
        if let Some(value) = value {
            self.def(dst, value)
        } else {
            self.define_void_word_if_used(dst);
            Ok(())
        }
    }

    fn emit_dynamic_call_closure_value(
        &mut self,
        dst: ValueId,
        closure: Value,
        args: &[ValueId],
    ) -> Result<Option<Value>> {
        let slot = self.b.create_sized_stack_slot(StackSlotData::new(
            StackSlotKind::ExplicitSlot,
            (args.len().max(1) * std::mem::size_of::<usize>()) as u32,
            3,
        ));
        for (index, arg) in args.iter().copied().enumerate() {
            let boxed = self.box_dynamic(arg)?;
            self.b
                .ins()
                .stack_store(types::I64, boxed, slot, (index * 8) as i32);
        }
        let argv = self.b.ins().stack_addr(types::I64, slot, 0);
        let nargs = self.b.ins().iconst(types::I32, args.len() as i64);
        let helper = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.dyn_call_helper()? as i64);
        let sig = self.helper_sigref(&[types::I64, types::I64, types::I32], Some(types::I64));
        let call = self
            .b
            .ins()
            .call_indirect(sig, helper, &[closure, argv, nargs]);
        let boxed = self.b.inst_results(call)[0];

        if self.is_void(dst) {
            return Ok(None);
        }

        let value = self.unbox_dynamic_result(dst, boxed)?;
        let want = self.value_clif_ty(dst)?;
        let widen = self.widen_of_value(dst)?;
        Ok(Some(self.coerce(value, want, widen)?))
    }

    fn emit_call(&mut self, dst: ValueId, target: usize, args: &[ValueId]) -> Result<()> {
        let module = self.ctx.module();
        let tf = module
            .fun_sig(target)
            .ok_or_else(|| anyhow!("unknown call target findex {target}"))?;
        let native = module.native(target);
        let is_native = native.is_some();
        if is_native && self.ctx.bytecode().is_err() {
            bail!("native findex {target}: the host's native tables are not available for this program yet");
        }

        if args.len() != tf.args.len() {
            bail!("call arity mismatch for findex {target}");
        }

        let param_classes: Vec<AbiClass> = tf
            .args
            .iter()
            .map(|a| Ok(argument_abi_class(self.ctx.type_kind(a.0 as usize)?)))
            .collect::<Result<_>>()?;
        let ret_class = abi_class(self.ctx.type_kind(tf.ret.0 as usize)?);
        let ret_ty = ret_class.clif_type();

        let mut arg_vals = Vec::with_capacity(args.len());
        for (idx, v) in args.iter().enumerate() {
            let want = param_classes[idx]
                .clif_type()
                .ok_or_else(|| anyhow!("void parameter"))?;
            let raw = self.get(*v)?;
            let widen = self.widen_of_value(*v)?;
            arg_vals.push(self.coerce(raw, want, widen)?);
        }

        // Primitives that are single instructions rather than calls into
        // ash_std. Every entry in the table is unary. See crate::intrinsics.
        if is_native && arg_vals.len() == 1 {
            if let Some(intr) = native
                .as_ref()
                .and_then(|n| crate::intrinsics::lookup(n.lib.as_str(), n.name.as_str()))
            {
                let v = self.emit_native_intrinsic(intr, arg_vals[0]);
                return self.def(dst, v);
            }
        }

        let result = if is_native {
            let fref = *self
                .native_refs
                .get(&target)
                .ok_or_else(|| anyhow!("native findex {target} not declared by AIR"))?;
            let native_idx = self.ctx.native_index(target);
            // A host native's context word goes first.
            let context = native_idx.map_or(0, |ni| self.ctx.native_context(ni));
            let ptr = self.fcfg.pointer_type();
            if native_idx.is_some_and(|ni| self.ctx.native_record(ni)) {
                // By record: the arguments as words in a stack slot, the
                // result as one word (`native_lib::HostNative::record`).
                let slot = self.b.create_sized_stack_slot(StackSlotData::new(
                    StackSlotKind::ExplicitSlot,
                    (arg_vals.len().max(1) * 8) as u32,
                    3,
                ));
                for (idx, v) in arg_vals.iter().enumerate() {
                    let word = record_word(&mut self.b, *v);
                    self.b
                        .ins()
                        .stack_store(types::I64, word, slot, (idx * 8) as i32);
                }
                let record = self.b.ins().stack_addr(ptr, slot, 0);
                let word = self.b.ins().iconst(ptr, context as i64);
                let call = self.b.ins().call(fref, &[word, record]);
                let raw = self.b.inst_results(call)[0];
                ret_ty.map(|t| record_result(&mut self.b, raw, t))
            } else {
                if context != 0 {
                    let word = self.b.ins().iconst(ptr, context as i64);
                    arg_vals.insert(0, word);
                }
                let call = self.b.ins().call(fref, &arg_vals);
                ret_ty.map(|_| self.b.inst_results(call)[0])
            }
        } else {
            self.stub_guarded_call(target, &arg_vals, &param_classes, ret_class)?
        };

        if let Some(v) = result {
            // Normalise a boolean result to 0/1: the callee may be an
            // LLVM-tier `i1` return whose upper bits are undefined.
            let v = if ret_class == AbiClass::Bool {
                self.b.ins().band_imm(v, 1)
            } else {
                v
            };
            self.def(dst, v)?;
        } else {
            self.define_void_word_if_used(dst);
        }
        Ok(())
    }

    fn emit_native_intrinsic(
        &mut self,
        intr: crate::intrinsics::NativeIntrinsic,
        x: Value,
    ) -> Value {
        use crate::intrinsics::NativeIntrinsic as NI;
        match intr {
            NI::IsNaN => self.b.ins().fcmp(FloatCC::Unordered, x, x),
            NI::IsFinite => {
                let abs = self.b.ins().fabs(x);
                let inf = self.b.ins().f64const(f64::INFINITY);
                self.b.ins().fcmp(FloatCC::LessThan, abs, inf)
            }
            _ => {
                let base = match intr {
                    NI::Sqrt => self.b.ins().sqrt(x),
                    NI::Abs => self.b.ins().fabs(x),
                    NI::Floor | NI::FloorToI32 => self.b.ins().floor(x),
                    NI::Ceil | NI::CeilToI32 => self.b.ins().ceil(x),
                    NI::RoundHalfUp | NI::RoundHalfUpToI32 => {
                        let half = self.b.ins().f64const(0.5);
                        let shifted = self.b.ins().fadd(x, half);
                        self.b.ins().floor(shifted)
                    }
                    NI::IsNaN | NI::IsFinite => unreachable!("handled above"),
                };
                if intr.returns_i32() {
                    self.b.ins().fcvt_to_sint_sat(types::I32, base)
                } else {
                    base
                }
            }
        }
    }

    /// Indirect call through `functions_ptrs[findex]`, guarded against the
    /// interpreter's stub sentinels — the same protocol
    /// [`super::lower::Lowerer::stub_guarded_call`] implements and the same
    /// one the LLVM tier's `build_stub_guarded_indirect_call` does.
    fn stub_guarded_call(
        &mut self,
        target: usize,
        args: &[Value],
        param_classes: &[AbiClass],
        ret_class: AbiClass,
    ) -> Result<Option<Value>> {
        let slot_addr = self.ctx.function_slot_addr(target)?;
        let slot_base = self.b.ins().iconst(types::I64, slot_addr as i64);
        let fn_addr = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), slot_base, 0);
        self.stub_guarded_indirect(fn_addr, args, param_classes, ret_class)
    }

    /// The same protocol against a callee address that is already in a
    /// register — a vtable slot, rather than a `functions_ptrs` entry.
    fn stub_guarded_indirect(
        &mut self,
        fn_addr: Value,
        args: &[Value],
        param_classes: &[AbiClass],
        ret_class: AbiClass,
    ) -> Result<Option<Value>> {
        let ret_ty = ret_class.clif_type();
        let is_stub =
            self.b
                .ins()
                .icmp_imm_s(IntCC::UnsignedLessThan, fn_addr, STUB_SENTINEL_LIMIT as i64);

        let direct_bb = self.b.create_block();
        let stub_bb = self.b.create_block();
        let merge_bb = self.b.create_block();
        if let Some(t) = ret_ty {
            self.b.append_block_param(merge_bb, t);
        }
        self.b.ins().brif(is_stub, stub_bb, &[], direct_bb, &[]);

        self.b.switch_to_block(direct_bb);
        let mut sig = Signature::new(self.ctx.call_conv());
        for c in param_classes {
            sig.params.push(AbiParam::new(
                c.clif_type().ok_or_else(|| anyhow!("void parameter"))?,
            ));
        }
        if let Some(t) = ret_ty {
            sig.returns.push(AbiParam::new(t));
        }
        let sigref = self.b.import_signature(sig);
        let call = self.b.ins().call_indirect(sigref, fn_addr, args);
        let direct_vals: Vec<BlockArg> = if ret_ty.is_some() {
            vec![BlockArg::Value(self.b.inst_results(call)[0])]
        } else {
            vec![]
        };
        self.b.ins().jump(merge_bb, &direct_vals);

        // The stub path, with the LLVM tier's self-heal in front of it.
        //
        // A sentinel means "this findex was not compiled when the caller
        // captured its address" — which for a closure is decided once, at
        // construction, and then never revisited. Without this, a closure
        // built before its target promoted sends every later call through the
        // interpreter bridge for the life of the program: measured at 8.2s
        // against 0.39s on bench_closure_call. Re-read the slot instead; the
        // sentinel encodes `findex + 1`, so the real address is one load
        // away, and calls made after promotion go direct.
        self.b.switch_to_block(stub_bb);
        let ptrs_base = self.ctx.functions_ptrs_base();
        if ptrs_base != 0 {
            let heal_bb = self.b.create_block();
            let bridge_bb = self.b.create_block();
            let findex = self.b.ins().iadd_imm(fn_addr, -1);
            let off = self.b.ins().imul_imm(findex, 8);
            let base = self.b.ins().iconst(types::I64, ptrs_base as i64);
            let slot = self.b.ins().iadd(base, off);
            let real = self
                .b
                .ins()
                .load(types::I64, MemFlagsData::trusted(), slot, 0);
            let healed = self.b.ins().icmp_imm_s(
                IntCC::UnsignedGreaterThanOrEqual,
                real,
                STUB_SENTINEL_LIMIT as i64,
            );
            self.b.ins().brif(healed, heal_bb, &[], bridge_bb, &[]);

            self.b.switch_to_block(heal_bb);
            let mut hsig = Signature::new(self.ctx.call_conv());
            for c in param_classes {
                hsig.params.push(AbiParam::new(
                    c.clif_type().ok_or_else(|| anyhow!("void parameter"))?,
                ));
            }
            if let Some(t) = ret_ty {
                hsig.returns.push(AbiParam::new(t));
            }
            let hsigref = self.b.import_signature(hsig);
            let hcall = self.b.ins().call_indirect(hsigref, real, args);
            let hvals: Vec<BlockArg> = if ret_ty.is_some() {
                vec![BlockArg::Value(self.b.inst_results(hcall)[0])]
            } else {
                vec![]
            };
            self.b.ins().jump(merge_bb, &hvals);

            self.b.switch_to_block(bridge_bb);
        }

        // Compiled-only workers must never re-enter the single main-thread
        // interpreter. Ask the shared AIR V2 compiler for this one findex,
        // then invoke the resolved pointer with this call site's exact ABI.
        // Hybrid mode returns null and continues to the interpreter bridge.
        let resolved_bb = self.b.create_block();
        let interpreter_bb = self.b.create_block();
        let resolve_sig = self.helper_sigref(&[types::I64], Some(types::I64));
        let resolve_addr = self
            .b
            .ins()
            .iconst(types::I64, ash_jit_resolve_stub as usize as i64);
        let resolve_call = self
            .b
            .ins()
            .call_indirect(resolve_sig, resolve_addr, &[fn_addr]);
        let resolved = self.b.inst_results(resolve_call)[0];
        let resolved_real = self.b.ins().icmp_imm_s(
            IntCC::UnsignedGreaterThanOrEqual,
            resolved,
            STUB_SENTINEL_LIMIT as i64,
        );
        self.b
            .ins()
            .brif(resolved_real, resolved_bb, &[], interpreter_bb, &[]);

        self.b.switch_to_block(resolved_bb);
        let resolved_call = self.b.ins().call_indirect(sigref, resolved, args);
        let resolved_vals: Vec<BlockArg> = if ret_ty.is_some() {
            vec![BlockArg::Value(self.b.inst_results(resolved_call)[0])]
        } else {
            vec![]
        };
        self.b.ins().jump(merge_bb, &resolved_vals);

        self.b.switch_to_block(interpreter_bb);
        let nargs = args.len();
        let slot = self.b.create_sized_stack_slot(StackSlotData::new(
            StackSlotKind::ExplicitSlot,
            (nargs.max(1) * 8) as u32,
            3,
        ));
        for (idx, v) in args.iter().enumerate() {
            let ty = self.b.func.dfg.value_type(*v);
            let word = if ty == types::F64 {
                self.b.ins().bitcast(types::I64, MemFlagsData::new(), *v)
            } else if ty == types::F32 {
                let wide = self.b.ins().fpromote(types::F64, *v);
                self.b.ins().bitcast(types::I64, MemFlagsData::new(), wide)
            } else if ty.bits() < 64 {
                self.b.ins().uextend(types::I64, *v)
            } else {
                *v
            };
            self.b
                .ins()
                .stack_store(types::I64, word, slot, (idx * 8) as i32);
        }
        let buf = self.b.ins().stack_addr(types::I64, slot, 0);
        let stub_sig = self.helper_sigref(
            &[types::I64, types::I32, types::I64, types::I32],
            Some(types::I64),
        );
        let stub_addr = self
            .b
            .ins()
            .iconst(types::I64, ash_jit_call_stub as usize as i64);
        let nargs_val = self.b.ins().iconst(types::I32, nargs as i64);
        let caller = self.b.ins().iconst(types::I32, self.findex as i64);
        let stub_call =
            self.b
                .ins()
                .call_indirect(stub_sig, stub_addr, &[fn_addr, caller, buf, nargs_val]);
        let stub_vals: Vec<BlockArg> = match ret_ty {
            None => vec![],
            Some(t) => {
                let raw = self.b.inst_results(stub_call)[0];
                let decoded = if t == types::F64 {
                    self.b.ins().bitcast(types::F64, MemFlagsData::new(), raw)
                } else if t == types::F32 {
                    let wide = self.b.ins().bitcast(types::F64, MemFlagsData::new(), raw);
                    self.b.ins().fdemote(types::F32, wide)
                } else if t.bits() < 64 {
                    self.b.ins().ireduce(t, raw)
                } else {
                    raw
                };
                vec![BlockArg::Value(decoded)]
            }
        };
        self.b.ins().jump(merge_bb, &stub_vals);

        self.b.switch_to_block(merge_bb);
        Ok(ret_ty.map(|_| self.b.block_params(merge_bb)[0]))
    }

    /// Call a virtual method through its ABI-checked slot when possible.
    /// `hl_to_virtual` leaves the slot null if the implementation's method
    /// type cannot be called through the interface's declared signature.
    /// Generic specializations and plain objects in virtual-typed registers
    /// retain the boxed, hash-based dispatch below.
    fn emit_virtual_call(
        &mut self,
        dst: ValueId,
        obj_type_idx: usize,
        field: usize,
        args: &[ValueId],
    ) -> Result<()> {
        let receiver = self.dyn_obj(args[0])?;
        let tail = &args[1..];

        // A method slot is a raw code pointer only for HMETHOD on an HOBJ
        // view. HFUN fields hold closures, and self-backed or HDYNOBJ views
        // store addresses into data. Keep those on the dynamic path. Requiring
        // the result kind to match the AIR destination also avoids treating a
        // generic Dynamic result as an unboxed primitive (or vice versa).
        let direct_abi = {
            let bc = self.ctx.bytecode()?;
            bc.types
                .get(obj_type_idx)
                .and_then(|t| t.virt.as_ref())
                .and_then(|v| v.fields.get(field))
                .and_then(|f| bc.types.get(f.type_.0))
                .filter(|t| t.kind == hl::hl_type_kind_HMETHOD)
                .and_then(|t| t.fun.as_ref())
                .filter(|fun| {
                    fun.args.len() == tail.len() && fun.ret.0 == self.f.value_ty(dst).0 as usize
                })
                .map(|fun| {
                    let params: Vec<AbiClass> = fun
                        .args
                        .iter()
                        .map(|a| argument_abi_class(bc.types[a.0].kind))
                        .collect();
                    let ret = abi_class(bc.types[fun.ret.0].kind);
                    (params, ret)
                })
                .filter(|(params, _)| params.iter().all(|c| *c != AbiClass::Void))
        };

        let direct_blocks = if let Some((params, ret_class)) = direct_abi {
            let nonnull_bb = self.b.create_block();
            let virtual_bb = self.b.create_block();
            let object_bb = self.b.create_block();
            let slot_bb = self.b.create_block();
            let direct_bb = self.b.create_block();
            let fallback_bb = self.b.create_block();
            let merge_bb = self.b.create_block();
            let result_ty = ret_class.clif_type();
            if let Some(ty) = result_ty {
                self.b.append_block_param(merge_bb, ty);
            }

            self.b
                .ins()
                .brif(receiver, nonnull_bb, &[], fallback_bb, &[]);
            self.b.switch_to_block(nonnull_bb);
            let header = self
                .b
                .ins()
                .load(types::I64, MemFlagsData::trusted(), receiver, 0);
            let kind = self
                .b
                .ins()
                .load(types::I32, MemFlagsData::trusted(), header, 0);
            let is_virtual =
                self.b
                    .ins()
                    .icmp_imm(IntCC::Equal, kind, hl::hl_type_kind_HVIRTUAL as i64);
            self.b
                .ins()
                .brif(is_virtual, virtual_bb, &[], fallback_bb, &[]);

            self.b.switch_to_block(virtual_bb);
            let wrapped = self
                .b
                .ins()
                .load(types::I64, MemFlagsData::trusted(), receiver, 8);
            self.b.ins().brif(wrapped, object_bb, &[], fallback_bb, &[]);

            self.b.switch_to_block(object_bb);
            let wrapped_type = self
                .b
                .ins()
                .load(types::I64, MemFlagsData::trusted(), wrapped, 0);
            let wrapped_kind =
                self.b
                    .ins()
                    .load(types::I32, MemFlagsData::trusted(), wrapped_type, 0);
            let is_object =
                self.b
                    .ins()
                    .icmp_imm(IntCC::Equal, wrapped_kind, hl::hl_type_kind_HOBJ as i64);
            self.b.ins().brif(is_object, slot_bb, &[], fallback_bb, &[]);

            self.b.switch_to_block(slot_bb);
            let offset = std::mem::size_of::<hl::vvirtual>() + field * std::mem::size_of::<usize>();
            let method =
                self.b
                    .ins()
                    .load(types::I64, MemFlagsData::trusted(), receiver, offset as i32);
            self.b.ins().brif(method, direct_bb, &[], fallback_bb, &[]);

            self.b.switch_to_block(direct_bb);
            let mut values = Vec::with_capacity(args.len());
            let mut classes = Vec::with_capacity(args.len());
            values.push(wrapped);
            classes.push(AbiClass::Ptr);
            for (arg, class) in tail.iter().zip(&params) {
                let want = class.clif_type().expect("void arguments were excluded");
                let raw = self.get(*arg)?;
                values.push(self.coerce(raw, want, self.widen_of_value(*arg)?)?);
                classes.push(*class);
            }
            let result = self.stub_guarded_indirect(method, &values, &classes, ret_class)?;
            if let Some(value) = result {
                let value = if ret_class == AbiClass::Bool {
                    self.b.ins().band_imm(value, 1)
                } else {
                    value
                };
                self.b.ins().jump(merge_bb, &[BlockArg::Value(value)]);
            } else {
                self.b.ins().jump(merge_bb, &[]);
            }
            self.b.switch_to_block(fallback_bb);
            Some((merge_bb, result_ty))
        } else {
            None
        };

        let hash = self.ctx.virtual_field_hash(obj_type_idx, field)?;
        let hash = self.b.ins().iconst(types::I32, i64::from(hash));

        let array = if tail.is_empty() {
            self.b.ins().iconst(types::I64, 0)
        } else {
            let helper = self
                .b
                .ins()
                .iconst(types::I64, self.ctx.alloc_dyn_array_helper()? as i64);
            let count = self.b.ins().iconst(types::I32, tail.len() as i64);
            let sig = self.helper_sigref(&[types::I32], Some(types::I64));
            let call = self.b.ins().call_indirect(sig, helper, &[count]);
            self.b.inst_results(call)[0]
        };

        for (idx, arg) in tail.iter().copied().enumerate() {
            let boxed = self.box_dynamic(arg)?;
            let offset = std::mem::size_of::<hl::varray>() + idx * std::mem::size_of::<usize>();
            self.b
                .ins()
                .store(MemFlagsData::trusted(), boxed, array, offset as i32);
        }

        let helper = self
            .b
            .ins()
            .iconst(types::I64, self.ctx.vcall_dyn_helper()? as i64);
        let sig = self.helper_sigref(&[types::I64, types::I32, types::I64], Some(types::I64));
        let call = self
            .b
            .ins()
            .call_indirect(sig, helper, &[receiver, hash, array]);
        let boxed = self.b.inst_results(call)[0];
        if self.is_void(dst) {
            if let Some((merge_bb, _)) = direct_blocks {
                self.b.ins().jump(merge_bb, &[]);
                self.b.switch_to_block(merge_bb);
            }
            self.define_void_word_if_used(dst);
            return Ok(());
        }

        let value = self.unbox_dynamic_result(dst, boxed)?;
        let want = self.value_clif_ty(dst)?;
        let widen = self.widen_of_value(dst)?;
        let value = self.coerce(value, want, widen)?;
        if let Some((merge_bb, _)) = direct_blocks {
            self.b.ins().jump(merge_bb, &[BlockArg::Value(value)]);
            self.b.switch_to_block(merge_bb);
            self.def(dst, self.b.block_params(merge_bb)[0])
        } else {
            self.def(dst, value)
        }
    }

    /// Virtual dispatch through the receiver's vtable slot.
    ///
    /// `field` is the `vobj_proto` slot index directly — not an index into the
    /// proto array. The proto array is only consulted to find the entry whose
    /// `pindex` matches, because that entry names the findex whose declared
    /// type gives the call signature. Getting this backwards once produced
    /// reads at `vobj_proto[-1]`; see the note in MEMORY.md.
    ///
    /// Layout: `obj->t` at offset 0, `t->vobj_proto` at offset 16,
    /// `vobj_proto[slot]` — the same three loads the LLVM tier emits.
    fn emit_call_method(&mut self, dst: ValueId, field: usize, args: &[ValueId]) -> Result<()> {
        let recv = *args
            .first()
            .ok_or_else(|| anyhow!("CallMethod with no receiver"))?;
        let obj_type_idx = self.f.value_ty(recv).0 as usize;
        let bytecode = self.ctx.bytecode()?;
        let kind = self.ctx.type_kind(obj_type_idx)?;
        if kind == hl::hl_type_kind_HVIRTUAL {
            return self.emit_virtual_call(dst, obj_type_idx, field, args);
        }
        if kind != hl::hl_type_kind_HOBJ && kind != hl::hl_type_kind_HSTRUCT {
            bail!("CallMethod on type kind {kind}");
        }

        // Walk the super chain: a call often resolves to an ancestor's method.
        let findex = {
            let mut found: Option<usize> = None;
            let mut cur = bytecode.types[obj_type_idx].obj.as_ref();
            while let Some(obj) = cur {
                if let Some(p) = obj.proto.iter().find(|p| p.pindex as usize == field) {
                    found = Some(p.findex as usize);
                    break;
                }
                cur = obj
                    .super_
                    .as_ref()
                    .and_then(|s| bytecode.types[s.0].obj.as_ref());
            }
            found.ok_or_else(|| {
                anyhow!("CallMethod: no proto entry with pindex {field} on type {obj_type_idx}")
            })?
        };

        let fi = self
            .ctx
            .func_index(findex)
            .ok_or_else(|| anyhow!("vtable slot {field} names findex {findex}, not a function"))?;
        let tf = bytecode.types[bytecode.functions[fi].type_.0]
            .fun
            .as_ref()
            .ok_or_else(|| anyhow!("method findex {findex} has no function type"))?;
        if args.len() != tf.args.len() {
            bail!("CallMethod arity mismatch for findex {findex}");
        }

        let param_classes: Vec<AbiClass> = tf
            .args
            .iter()
            .map(|a| argument_abi_class(bytecode.types[a.0].kind))
            .collect();
        let ret_class = abi_class(bytecode.types[tf.ret.0].kind);

        let mut arg_vals = Vec::with_capacity(args.len());
        for (idx, v) in args.iter().enumerate() {
            let want = param_classes[idx]
                .clif_type()
                .ok_or_else(|| anyhow!("void parameter"))?;
            let raw = self.get(*v)?;
            let widen = self.widen_of_value(*v)?;
            arg_vals.push(self.coerce(raw, want, widen)?);
        }

        let obj = self.get(recv)?;
        let type_ptr = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), obj, 0);
        let proto = self
            .b
            .ins()
            .load(types::I64, MemFlagsData::trusted(), type_ptr, 16);
        let method = self.b.ins().load(
            types::I64,
            MemFlagsData::trusted(),
            proto,
            (field * std::mem::size_of::<usize>()) as i32,
        );

        // Vtable slots can hold interpreter stub sentinels exactly like
        // `functions_ptrs` entries do, so the same guard applies.
        let result = self.stub_guarded_indirect(method, &arg_vals, &param_classes, ret_class)?;
        if let Some(v) = result {
            let v = if ret_class == AbiClass::Bool {
                self.b.ins().band_imm(v, 1)
            } else {
                v
            };
            self.def(dst, v)?;
        } else {
            self.define_void_word_if_used(dst);
        }
        Ok(())
    }

    // ── Terminators ─────────────────────────────────────────────────────────

    /// The arguments block `to` expects from predecessor `from`, in the order
    /// its phis are listed.
    fn phi_args(&mut self, from: BlockId, to: BlockId) -> Result<Vec<BlockArg>> {
        let n = self.f.blocks[to.idx()].phis.len();
        let mut out = Vec::with_capacity(n);
        for pi in 0..n {
            let phi = &self.f.blocks[to.idx()].phis[pi];
            let dst = phi.dst;
            if !self.has_machine_value(dst) {
                continue; // void phis have no block parameter
            }
            let src = phi
                .incoming
                .iter()
                .find(|(p, _)| *p == from)
                .map(|(_, v)| *v)
                .ok_or_else(|| {
                    anyhow!(
                        "phi in b{} has no incoming value for predecessor b{}",
                        to.0,
                        from.0
                    )
                })?;
            let want = self.value_clif_ty(dst)?;
            let raw = self.get(src)?;
            let widen = self.widen_of_value(src)?;
            let v = self.coerce(raw, want, widen)?;
            out.push(BlockArg::Value(v));
        }
        Ok(out)
    }

    fn clif_block(&self, b: BlockId) -> Result<Block> {
        self.blocks
            .get(b.idx())
            .copied()
            .flatten()
            .ok_or_else(|| anyhow!("branch to unreachable block b{}", b.0))
    }

    fn emit_term(&mut self, bid: BlockId, term: &Terminator) -> Result<()> {
        match term {
            Terminator::Ret { value } => self.emit_ret(*value),

            // `hlp_throw` does not return: it longjmps to the nearest armed
            // trap, or exits. The block still needs a terminator for the
            // verifier, and `trap` is the honest one — reaching it would mean
            // the helper returned, which it cannot.
            Terminator::Throw { exc } | Terminator::Rethrow { exc } => {
                let is_rethrow = matches!(term, Terminator::Rethrow { .. });
                let v = self.get(*exc)?;
                let v = self.coerce(v, types::I64, Widen::Signed)?;
                let callee = self
                    .b
                    .ins()
                    .iconst(types::I64, self.ctx.throw_helper(is_rethrow)? as i64);
                let sig = self.helper_sigref(&[types::I64], None);
                self.b.ins().call_indirect(sig, callee, &[v]);
                self.b
                    .ins()
                    .trap(cranelift_codegen::ir::TrapCode::unwrap_user(2));
                Ok(())
            }

            Terminator::Jump { target } => {
                let args = self.phi_args(bid, *target)?;
                let t = self.clif_block(*target)?;
                self.b.ins().jump(t, &args);
                Ok(())
            }

            Terminator::CondJump {
                cond,
                a,
                b,
                if_true,
                if_false,
            } => {
                let c = self.emit_cond(*cond, *a, *b)?;
                // Both argument lists are computed before the branch, in this
                // block, which dominates both successors.
                let t_args = self.phi_args(bid, *if_true)?;
                let f_args = self.phi_args(bid, *if_false)?;
                let (tb, fb) = (self.clif_block(*if_true)?, self.clif_block(*if_false)?);
                match c {
                    Cond::Value(v) => {
                        self.b.ins().brif(v, tb, &t_args, fb, &f_args);
                    }
                    // A condition the type system settles statically, e.g.
                    // `JNull` on a non-pointer.
                    Cond::Always(true) => {
                        self.b.ins().jump(tb, &t_args);
                    }
                    Cond::Always(false) => {
                        self.b.ins().jump(fb, &f_args);
                    }
                }
                Ok(())
            }

            Terminator::Switch {
                value,
                targets,
                default,
            } => self.emit_switch(bid, *value, targets, *default),

            Terminator::Trap {
                exc_cell,
                handler,
                normal,
            } => {
                // Arm ash_std's thread-local trap chain, then establish the
                // jmp_buf in this generated frame. `hlp_throw` pops that trap
                // before longjmp returns here with a non-zero result.
                let setup = self
                    .b
                    .ins()
                    .iconst(types::I64, self.ctx.setup_trap_helper()? as i64);
                let setup_sig = self.helper_sigref(&[], Some(types::I64));
                let setup_call = self.b.ins().call_indirect(setup_sig, setup, &[]);
                let buf = self.b.inst_results(setup_call)[0];

                let setjmp = self
                    .b
                    .ins()
                    .iconst(types::I64, crate::hl::_setjmp as usize as i64);
                // Win64 spells it `_setjmp(env, frame)`, and its `longjmp`
                // unwinds with SEH whenever the frame is non-zero. The frames
                // a throw abandons are abandoned on purpose, and these carry
                // no unwind tables for it to walk, so the frame passed is the
                // null one -- Win64's own spelling for "do not unwind". Left
                // out, the register holds whatever the last call left there.
                // Everywhere else the buffer is the only argument.
                let takes_frame = self.ctx.call_conv() == CallConv::WindowsFastcall;
                let mut params = vec![types::I64];
                let mut args = vec![buf];
                if takes_frame {
                    params.push(types::I64);
                    args.push(self.b.ins().iconst(types::I64, 0));
                }
                let setjmp_sig = self.helper_sigref(&params, Some(types::I32));
                let setjmp_call = self.b.ins().call_indirect(setjmp_sig, setjmp, &args);
                let jumped = self.b.inst_results(setjmp_call)[0];
                let caught = self.b.ins().icmp_imm(IntCC::NotEqual, jumped, 0);

                let caught_bb = self.b.create_block();
                let normal_bb = self.b.create_block();
                self.b.ins().brif(caught, caught_bb, &[], normal_bb, &[]);

                self.b.switch_to_block(normal_bb);
                let normal_args = self.phi_args(bid, *normal)?;
                let normal_target = self.clif_block(*normal)?;
                self.b.ins().jump(normal_target, &normal_args);

                self.b.switch_to_block(caught_bb);
                let get = self
                    .b
                    .ins()
                    .iconst(types::I64, self.ctx.get_exc_helper()? as i64);
                let get_sig = self.helper_sigref(&[], Some(types::I64));
                let get_call = self.b.ins().call_indirect(get_sig, get, &[]);
                let exception = self.b.inst_results(get_call)[0];
                let cell = self.cell_slot(*exc_cell)?;
                self.b.ins().stack_store(types::I64, exception, cell, 0);

                let clear = self
                    .b
                    .ins()
                    .iconst(types::I64, self.ctx.clear_exc_helper()? as i64);
                let clear_sig = self.helper_sigref(&[], None);
                self.b.ins().call_indirect(clear_sig, clear, &[]);

                let handler_args = self.phi_args(bid, *handler)?;
                let handler_target = self.clif_block(*handler)?;
                self.b.ins().jump(handler_target, &handler_args);
                Ok(())
            }
        }
    }

    fn emit_ret(&mut self, value: ValueId) -> Result<()> {
        if self.ret_class == AbiClass::Void {
            self.b.ins().return_(&[]);
            return Ok(());
        }
        let want = self
            .ret_class
            .clif_type()
            .ok_or_else(|| anyhow!("void return class with a value"))?;
        let src_class = self.class_of(value)?;
        let v = self.get(value)?;
        // Sub-word results are zero-extended, not sign-extended: the
        // interpreter reads the raw word and tests `!= 0` (HBOOL) or
        // truncates (HUI8/HUI16).
        let widen = self.widen_of_value(value)?;
        let v = if matches!(src_class, AbiClass::Bool | AbiClass::I8 | AbiClass::I16) {
            let have = self.b.func.dfg.value_type(v);
            if have.bits() < want.bits() {
                self.b.ins().uextend(want, v)
            } else {
                self.coerce(v, want, Widen::Unsigned)?
            }
        } else {
            self.coerce(v, want, widen)?
        };
        self.b.ins().return_(&[v]);
        Ok(())
    }

    fn emit_switch(
        &mut self,
        bid: BlockId,
        value: ValueId,
        targets: &[BlockId],
        default: BlockId,
    ) -> Result<()> {
        let raw = self.get(value)?;
        let widen = self.widen_of_value(value)?;
        let idx = self.coerce(raw, types::I32, widen)?;

        // Jump-table entries carry no arguments, so any target with phis gets
        // a trampoline that jumps on with them. The arguments are computed
        // here, in the block that dominates every trampoline.
        let mut entries: Vec<Block> = Vec::with_capacity(targets.len());
        let mut trampolines: Vec<(Block, Block, Vec<BlockArg>)> = Vec::new();
        let mut route = |cg: &mut Self,
                         to: BlockId,
                         tramps: &mut Vec<(Block, Block, Vec<BlockArg>)>|
         -> Result<Block> {
            let args = cg.phi_args(bid, to)?;
            let dest = cg.clif_block(to)?;
            if args.is_empty() {
                return Ok(dest);
            }
            let tramp = cg.b.create_block();
            tramps.push((tramp, dest, args));
            Ok(tramp)
        };

        for t in targets {
            let blk = route(self, *t, &mut trampolines)?;
            entries.push(blk);
        }
        let def_blk = route(self, default, &mut trampolines)?;

        let calls: Vec<BlockCall> = entries
            .iter()
            .map(|blk| BlockCall::new(*blk, [], &mut self.b.func.dfg.value_lists))
            .collect();
        let def_call = BlockCall::new(def_blk, [], &mut self.b.func.dfg.value_lists);
        let jt = self
            .b
            .create_jump_table(JumpTableData::new(def_call, &calls));
        self.b.ins().br_table(idx, jt);

        for (tramp, dest, args) in trampolines {
            self.b.switch_to_block(tramp);
            self.b.ins().jump(dest, &args);
        }
        Ok(())
    }

    /// A branch condition, or the constant the type system already settles.
    fn emit_cond(&mut self, kind: CondKind, a: ValueId, b: Option<ValueId>) -> Result<Cond> {
        let class = self.class_of(a)?;
        let va = self.get(a)?;

        if kind.is_unary() {
            return Ok(match kind {
                CondKind::True => Cond::Value(va),
                CondKind::False => {
                    let z = self.b.ins().icmp_imm_s(IntCC::Equal, va, 0);
                    Cond::Value(z)
                }
                // Non-pointer values are never null, so the branch is decided
                // without a comparison.
                CondKind::Null if class != AbiClass::Ptr => Cond::Always(false),
                CondKind::NotNull if class != AbiClass::Ptr => Cond::Always(true),
                CondKind::Null => {
                    let z = self.b.ins().icmp_imm_s(IntCC::Equal, va, 0);
                    Cond::Value(z)
                }
                CondKind::NotNull => {
                    let z = self.b.ins().icmp_imm_s(IntCC::NotEqual, va, 0);
                    Cond::Value(z)
                }
                _ => unreachable!("is_unary covers exactly these"),
            });
        }

        let b = b.ok_or_else(|| anyhow!("binary condition {kind:?} without a second operand"))?;
        let vb = self.get(b)?;
        let ta = self.b.func.dfg.value_type(va);
        let tb = self.b.func.dfg.value_type(vb);
        if ta != tb {
            bail!("mismatched comparison operands {ta}/{tb}");
        }

        // HashLink's NotLt/NotGte are logical negations, not ordered >=/<
        // aliases. Their float forms therefore include unordered (NaN), while
        // their integer forms remain the ordinary complementary predicates.
        let (icc, fcc) = match kind {
            CondKind::SLt => (IntCC::SignedLessThan, FloatCC::LessThan),
            CondKind::SGte => (IntCC::SignedGreaterThanOrEqual, FloatCC::GreaterThanOrEqual),
            CondKind::SGt => (IntCC::SignedGreaterThan, FloatCC::GreaterThan),
            CondKind::SLte => (IntCC::SignedLessThanOrEqual, FloatCC::LessThanOrEqual),
            CondKind::ULt => (IntCC::UnsignedLessThan, FloatCC::LessThan),
            CondKind::UGte => (
                IntCC::UnsignedGreaterThanOrEqual,
                FloatCC::GreaterThanOrEqual,
            ),
            CondKind::NotLt => (
                IntCC::SignedGreaterThanOrEqual,
                FloatCC::UnorderedOrGreaterThanOrEqual,
            ),
            CondKind::NotGte => (IntCC::SignedLessThan, FloatCC::UnorderedOrLessThan),
            CondKind::Eq => (IntCC::Equal, FloatCC::Equal),
            CondKind::NotEq => (IntCC::NotEqual, FloatCC::NotEqual),
            _ => unreachable!("unary conditions returned above"),
        };

        // Narrow unsigned operands keep their width here, so the signed
        // predicates would order 0x8000..0xFFFF below zero.
        let icc = if self.widen_of_value(a)? == Widen::Unsigned {
            match icc {
                IntCC::SignedLessThan => IntCC::UnsignedLessThan,
                IntCC::SignedLessThanOrEqual => IntCC::UnsignedLessThanOrEqual,
                IntCC::SignedGreaterThan => IntCC::UnsignedGreaterThan,
                IntCC::SignedGreaterThanOrEqual => IntCC::UnsignedGreaterThanOrEqual,
                other => other,
            }
        } else {
            icc
        };

        let cond = if ta.is_float() {
            self.b.ins().fcmp(fcc, va, vb)
        } else if class == AbiClass::Ptr {
            // A String's identity is not its value, and hlp_dyn_compare is the
            // one place that knows the difference: it uses the type's compareFun
            // when there is one, then compares the UTF-16 payload of
            // String-shaped objects, and only then falls back to pointers — so
            // routing HOBJ through it fixes `a == b` on strings while leaving
            // identity semantics intact for every other object.
            //
            // Passing an object pointer as a vdynamic* is sound because an
            // object's first word IS its hl_type*, which is all dyn_compare
            // reads of it. HBYTES and HSTRUCT must NOT come here: a raw byte
            // buffer and a struct both lack that header, so dyn_compare would
            // read their payload as a type.
            let hl_kind = self.ctx.type_kind(self.f.value_ty(a).0 as usize)?;
            if hl_kind == hl::hl_type_kind_HDYN
                || hl_kind == hl::hl_type_kind_HNULL
                || hl_kind == hl::hl_type_kind_HOBJ
                || hl_kind == hl::hl_type_kind_HVIRTUAL
            {
                let addr = self.ctx.dyn_compare_addr()?;
                let sig = self.helper_sigref(&[types::I64, types::I64], Some(types::I32));
                let callee = self.b.ins().iconst(types::I64, addr as i64);
                let call = self.b.ins().call_indirect(sig, callee, &[va, vb]);
                let res = self.b.inst_results(call)[0];
                let by_order = self.b.ins().icmp_imm_s(icc, res, 0);
                // A pair with no order (NaN) answers the invalid-comparison
                // sentinel. It is nonzero, so `==` is already false; an
                // ordering test has to refuse it, as the sentinel is negative.
                if matches!(icc, IntCC::Equal | IntCC::NotEqual) {
                    by_order
                } else {
                    let ordered = self.b.ins().icmp_imm(
                        IntCC::NotEqual,
                        res,
                        i64::from(hl::hl_invalid_comparison as i32),
                    );
                    self.b.ins().band(by_order, ordered)
                }
            } else {
                self.b.ins().icmp(icc, va, vb)
            }
        } else {
            self.b.ins().icmp(icc, va, vb)
        };
        Ok(Cond::Value(cond))
    }
}

/// [`air::v2::ir::IntrinsicKind`] → the backend emitter's own enum. A match
/// so a new kind fails the build here instead of silently declining.
/// Machine type of the value a `DynShape`'s accessor returns or takes.
fn dyn_value_ty(shape: DynShape) -> Type {
    match shape {
        DynShape::F64 => types::F64,
        DynShape::F32 => types::F32,
        DynShape::I64 | DynShape::Ptr => types::I64,
        DynShape::Int => types::I32,
    }
}

/// Mirror HashLink's `hl_is_dynamic`: these values carry an `hl_type*` in
/// their first machine word and can therefore be passed as `vdynamic*`
/// without allocating a wrapper.

/// A lowered branch condition.
enum Cond {
    Value(Value),
    /// Decided at compile time — a null test on a value that cannot be null.
    Always(bool),
}
