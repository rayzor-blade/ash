//! What the AIR passes ask a module: natives, constants, types, callee bodies.
//!
//! The passes live in the `air` crate and take any [`ModuleInfo`], so the lowered functions are
//! optimized with them directly: the inliner copies the lowered callees (`CalleeBody::Air`), and
//! no bytecode is involved.

use air::v2::facts::{self, CallSummary, FieldSet, Summaries};
use air::v2::ir::{Function, Instr, TypeRef};
use air::v2::module::{CalleeBody, FunSig, ModuleInfo, NativeImport, TypeKind};
use air::v2::passes::{OptLevel, PassManager, PassOptions, PassReport};
use air::v2::{FxHashMap, FxHashSet};
use std::sync::Arc;

use crate::hl::HlType;
use crate::lower::{Lowered, Module};

pub struct NairModule {
    ints: Vec<i32>,
    floats: Vec<f64>,
    strings: Vec<String>,
    /// The text of the string constant each global holds.
    constants: FxHashMap<usize, String>,
    types: Vec<HlType>,
    natives: FxHashMap<usize, NativeImport>,
    callees: FxHashMap<usize, Function>,
    sigs: FxHashMap<usize, FunSig>,
    names: FxHashMap<usize, String>,
    /// The fields nothing in the function writes and nothing it runs can, by function.
    immutable: FxHashMap<usize, FieldSet>,
    summaries: Summaries,
}

impl NairModule {
    /// A snapshot of the module as lowered: the callees are the unoptimized bodies. It copies the
    /// functions; [`NairModule::from_lowered`] takes them.
    pub fn new(module: &Module, lowered: &[Lowered]) -> NairModule {
        NairModule::from_lowered(module, lowered.to_vec())
    }

    /// [`NairModule::new`], keeping the functions it is given as the callee bodies.
    pub fn from_lowered(module: &Module, lowered: Vec<Lowered>) -> NairModule {
        let types = module.types.table.types.clone();
        let mut natives = FxHashMap::default();
        for n in &module.natives {
            if let HlType::Fun(args, ret) = &types[n.ty] {
                let args = args.iter().map(|a| TypeRef(*a as u32)).collect();
                natives.insert(
                    n.findex as usize,
                    NativeImport::new(
                        n.findex as usize,
                        n.lib.clone(),
                        n.name.clone(),
                        args,
                        TypeRef(*ret as u32),
                    ),
                );
            }
        }
        let immutable = immutable_by_function(module, &lowered);
        let mut sigs = FxHashMap::default();
        let mut names = FxHashMap::default();
        let mut callees: FxHashMap<usize, Function> = FxHashMap::default();
        for l in lowered {
            let findex = l.findex as usize;
            if let HlType::Fun(args, ret) = &types[l.sig] {
                sigs.insert(
                    findex,
                    FunSig {
                        args: args.iter().map(|a| TypeRef(*a as u32)).collect(),
                        ret: TypeRef(*ret as u32),
                    },
                );
            }
            names.insert(findex, l.name);
            callees.insert(findex, l.function.with_findex(findex));
        }
        for (i, f) in callees.iter_mut() {
            f.facts.immutable = immutable.get(i).cloned().unwrap_or_default();
            // the pool may have grown since the function was lowered; see `Module::lower_all`
            if f.pending_ints.is_empty() {
                f.int_pool_base = module.ints.len();
            }
        }
        let summaries =
            facts::summarize_with(callees.iter().map(|(i, f)| (*i, f)), &module.table_calls);
        for f in callees.values_mut() {
            facts::attach_all(f, &summaries);
        }
        NairModule {
            ints: module.ints.clone(),
            floats: module.floats.clone(),
            strings: module.strings.clone(),
            constants: module
                .constants
                .iter()
                .map(|c| (c.global as usize, module.strings[c.text].clone()))
                .collect(),
            types,
            natives,
            callees,
            sigs,
            immutable,
            names,
            summaries,
        }
    }

    /// The same module with the facts the front end attached taken off its functions: what the
    /// lowering says is still there, and what the typed program adds is not. It is what a
    /// program from bytecode has, which is how to see what the facts are worth.
    pub fn without_facts(mut self) -> NairModule {
        for f in self.callees.values_mut() {
            f.facts = air::v2::facts::Facts::default();
        }
        self.immutable.clear();
        self.summaries = Summaries::default();
        self
    }

    /// The fields that nothing in the function writes, and nothing it runs can, because they
    /// are written only while their object is built: by declaring class type and index.
    pub fn immutable_fields_of(&self, findex: usize) -> Option<&FieldSet> {
        self.immutable.get(&findex)
    }

    /// What a call to the function may write, from the bodies lowered so far.
    pub fn summary(&self, findex: usize) -> Option<&CallSummary> {
        self.summaries.calls.get(&findex)
    }

    fn ty(&self, t: TypeRef) -> Option<&HlType> {
        self.types.get(t.0 as usize)
    }
}

impl ModuleInfo for NairModule {
    fn native(&self, findex: usize) -> Option<NativeImport> {
        self.natives.get(&findex).cloned()
    }

    fn int_value(&self, idx: usize) -> Option<i32> {
        self.ints.get(idx).copied()
    }

    fn int_pool_len(&self) -> usize {
        self.ints.len()
    }

    fn float_value(&self, idx: usize) -> Option<f64> {
        self.floats.get(idx).copied()
    }

    fn float_pool_len(&self) -> usize {
        self.floats.len()
    }

    fn string_value(&self, idx: usize) -> Option<String> {
        self.strings.get(idx).cloned()
    }

    fn string_pool_len(&self) -> usize {
        self.strings.len()
    }

    fn string_constant(&self, global: usize) -> Option<String> {
        self.constants.get(&global).cloned()
    }

    fn type_param(&self, ty: TypeRef) -> Option<TypeRef> {
        match self.ty(ty)? {
            HlType::Ref(t) | HlType::Null(t) | HlType::Packed(t) => Some(TypeRef(*t as u32)),
            _ => None,
        }
    }

    fn type_kind(&self, ty: TypeRef) -> Option<TypeKind> {
        Some(match self.ty(ty)? {
            HlType::Void => TypeKind::Void,
            HlType::UI8 => TypeKind::UI8,
            HlType::UI16 => TypeKind::UI16,
            HlType::I32 => TypeKind::I32,
            HlType::I64 => TypeKind::I64,
            HlType::F32 => TypeKind::F32,
            HlType::F64 => TypeKind::F64,
            HlType::Bool => TypeKind::Bool,
            HlType::Bytes => TypeKind::Bytes,
            HlType::Dyn => TypeKind::Dyn,
            HlType::Array => TypeKind::Array,
            HlType::Type => TypeKind::Type,
            HlType::DynObj => TypeKind::DynObj,
            HlType::Fun(..) => TypeKind::Fun,
            HlType::Method(..) => TypeKind::Method,
            HlType::Obj(_) => TypeKind::Obj,
            HlType::Struct(_) => TypeKind::Struct,
            HlType::Enum(_) => TypeKind::Enum,
            HlType::Virtual(_) => TypeKind::Virtual,
            HlType::Ref(_) => TypeKind::Ref,
            HlType::Null(_) => TypeKind::Null,
            HlType::Packed(_) => TypeKind::Packed,
            HlType::Abstract(_) => TypeKind::Abstract,
        })
    }

    fn function_name(&self, findex: usize) -> Option<String> {
        self.names.get(&findex).cloned()
    }

    fn fun_sig(&self, findex: usize) -> Option<FunSig> {
        if let Some(sig) = self.sigs.get(&findex) {
            return Some(sig.clone());
        }
        let n = self.natives.get(&findex)?;
        Some(FunSig {
            args: n.args.clone(),
            ret: n.ret,
        })
    }

    fn type_size(&self, ty: TypeRef) -> Option<u32> {
        Some(match self.ty(ty)? {
            HlType::UI8 | HlType::Bool => 1,
            HlType::UI16 => 2,
            HlType::I32 | HlType::F32 => 4,
            HlType::I64 | HlType::F64 => 8,
            _ => return None,
        })
    }

    fn callee(&self, findex: usize) -> Option<CalleeBody> {
        self.callees
            .get(&findex)
            .map(|f| CalleeBody::Air(Box::new(f.clone())))
    }

    fn callee_ops(&self, findex: usize) -> Option<usize> {
        self.callees.get(&findex).map(instruction_count)
    }
}

/// For each lowered function, the fields it may treat as fixed: those the program writes only
/// while their object is built, except the ones the function itself builds, which it writes.
/// Functions with the same set share one table.
fn immutable_by_function(module: &Module, lowered: &[Lowered]) -> FxHashMap<usize, FieldSet> {
    let tast = module.types.tast();
    let mut by_class: FxHashMap<u32, Vec<(TypeRef, usize)>> = FxHashMap::default();
    for field in crate::immutable::immutable_fields(tast) {
        // a class no lowered code touches has no type to name
        if let Some(slot) = module.types.built_field_slot(field) {
            let owner = tast.fields()[field as usize].owner.get();
            by_class
                .entry(owner)
                .or_default()
                .push((TypeRef(slot.owner as u32), slot.index as usize));
        }
    }
    let all: Arc<FxHashSet<(TypeRef, usize)>> =
        Arc::new(by_class.values().flatten().copied().collect());
    let mut by_ctor: FxHashMap<u32, FieldSet> = FxHashMap::default();
    lowered
        .iter()
        .map(|l| {
            let set = match l.ctor_of {
                None => FieldSet::from(all.clone()),
                Some(class) => by_ctor
                    .entry(class)
                    .or_insert_with(|| {
                        let mut set = (*all).clone();
                        // a constructor writes the fields of its class and of the classes above it
                        let mut at = Some(class);
                        while let Some(class) = at {
                            for key in by_class.get(&class).into_iter().flatten() {
                                set.remove(key);
                            }
                            at = module.types.superclass(class);
                        }
                        if set.len() == all.len() {
                            FieldSet::from(all.clone())
                        } else {
                            FieldSet::from(set)
                        }
                    })
                    .clone(),
            };
            (l.findex as usize, set)
        })
        .collect()
}

/// Instructions in `f`, terminators included.
pub fn instruction_count(f: &Function) -> usize {
    f.blocks.iter().map(|b| b.instrs.len() + 1).sum()
}

/// Runs the AIR passes over `f` at `level`, with the module's call summaries attached to it.
///
/// `fma` forms fused multiply-adds, which change the rounding of float arithmetic on purpose;
/// turn it off for results that must match unfused arithmetic bit for bit.
pub fn optimize(
    module: &NairModule,
    f: &mut Function,
    level: OptLevel,
    fma: bool,
) -> Result<PassReport, String> {
    facts::attach_all(f, &module.summaries);
    if f.pending_ints.is_empty() {
        f.int_pool_base = module.ints.len();
    }
    if let Some(i) = f.findex
        && let Some(set) = module.immutable.get(&i)
    {
        f.facts.immutable = set.clone();
    }
    let opts = PassOptions {
        fma,
        verify_each: true,
        ..PassOptions::default()
    };
    PassManager::with_module(level, module)
        .with_options(opts)
        .run(f)
        .map_err(|e| format!("{e:#}"))
}

/// The calls and loads a function makes, to see what the passes changed.
pub fn describe_mix(f: &Function) -> String {
    let (mut calls, mut other) = (0, 0);
    for b in &f.blocks {
        for i in &b.instrs {
            match i {
                Instr::Call { .. } => calls += 1,
                _ => other += 1,
            }
        }
    }
    format!(
        "{} blocks, {} calls, {} other instructions",
        f.blocks.len(),
        calls,
        other
    )
}
