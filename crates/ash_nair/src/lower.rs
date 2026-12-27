//! Lowers a function body from the typed program to an AIR [`Function`].
//!
//! This covers what a numeric kernel is made of: integer, float and bool values, locals,
//! arithmetic and comparisons, `if` and loops, `break` and `continue`, `return`, and direct calls
//! of static functions; and objects of non-generic classes: `new`, instance variables, `this`,
//! calls of methods, and `null` with `==` and `!=` against it; `new Array<T>()`, and reads and
//! writes of array elements by index, and their `length`; strings joined with numbers; and
//! object literals. Anything else is refused with a message that names it, so a body that does
//! not lower is never half lowered.
//!
//! Locals are put in SSA form as the body is walked (Braun et al., "Simple and Efficient
//! Construction of Static Single Assignment Form"): a block is sealed once all its predecessors
//! are known, a read in an unsealed block makes an incomplete phi, and a phi that turns out to
//! merge one value is removed. Control flow is built from structure, so there is no goto.

use air::v2::ir::*;
use air::v2::{FxHashMap, FxHashSet};
use ash_tast::Tast;
use ash_tast::format::*;

use crate::hl::{HlType, TypeIx};

mod anons;
mod arrays;
mod call_results;
mod class_values;
mod closures;
mod defaults;
mod enums;
mod init;
mod intrinsics;
mod maps;
mod methods;
mod module;
mod nulls;
mod objects;
mod statics;
mod strings;
mod trycatch;
mod types;
mod wrappers;

pub use self::module::{Constant, Lowered, Module, Native};

pub type Result<T> = std::result::Result<T, String>;

/// The locals the body of `node` takes the address of with `$ref`.
fn address_taken(tast: Tast, node: u32, out: &mut FxHashSet<Var>) {
    let n = *tast.node(node);
    let kids: Vec<u32> = tast.kid_ids(&n).collect();
    if n.kind == node_kind::CALL && kids.len() == 2 {
        let callee = *tast.node(kids[0]);
        let arg = *tast.node(kids[1]);
        if callee.kind == node_kind::IDENT
            && tast.string(callee.a.get()) == "$ref"
            && arg.kind == node_kind::LOCAL
        {
            out.insert(arg.a.get());
        }
    }
    for k in kids {
        address_taken(tast, k, out);
    }
}

/// A variable of the body: a local of the file, or a temporary the lowering made.
type Var = u32;
const TEMP: Var = 0x8000_0000;
/// `this`, which is a variable of a method like any local.
const THIS: Var = 0x4000_0000;

struct FnLower<'m, 'a> {
    m: &'m mut Module<'a>,
    tast: Tast<'a>,
    f: Function,
    /// The terminator of each block, until the block is finished.
    term: Vec<Option<Terminator>>,
    cur: Option<BlockId>,
    preds: Vec<Vec<BlockId>>,
    sealed: Vec<bool>,
    defs: Vec<FxHashMap<Var, ValueId>>,
    incomplete: Vec<Vec<(Var, ValueId)>>,
    phi_block: FxHashMap<ValueId, BlockId>,
    /// Phis whose operands are still being collected: not yet fit to be called trivial.
    building: FxHashSet<ValueId>,
    var_ty: FxHashMap<Var, TypeIx>,
    replace: FxHashMap<ValueId, ValueId>,
    /// `(where continue goes, where break goes)` for each open loop.
    loops: Vec<(BlockId, BlockId)>,
    temps: u32,
    ret_ty: TypeIx,
    func: u32,
    this_ty: Option<TypeIx>,
    /// The class whose method this is.
    this_class: Option<u32>,
    /// The variables whose address the body takes with `$ref`: they live in memory cells, read and
    /// written there, instead of being SSA values.
    address_taken: FxHashSet<Var>,
    cell_of: FxHashMap<Var, CellId>,
    /// What a function expression's first argument holds, for the body of that expression.
    captures: Option<closures::Captures>,
    /// The environment that argument is, when it is one.
    env: Option<ValueId>,
    /// The trap regions open at this point of the body, innermost last.
    traps: Vec<trycatch::TrapRegion>,
    /// How many regions were open when each open loop began.
    loop_traps: Vec<usize>,
    /// The locals a `catch` binds, which `throw` raises again.
    caught: FxHashSet<Var>,
    /// The parameters with a default, which the body starts by settling.
    defaults: Vec<DefaultArg>,
    proxies: methods::Proxies,
}

/// A parameter with a default value: the local it is, the value the caller passed, the type the
/// local has in the body, and the node of the default.
struct DefaultArg {
    var: Var,
    passed: ValueId,
    ty: TypeIx,
    default: u32,
}

/// The type of a parameter's local in the body, and the type of the argument: a parameter with a
/// default that cannot be null is passed as a reference, which is null when the caller left it out.
fn param_types(m: &mut Module, p: &ParamRec, local_ty: u32) -> Result<(TypeIx, TypeIx)> {
    let var = m.types.to_type(local_ty)?;
    if p.default_value.get() != NONE && !m.types.table.is_nullable(var) {
        let arg = m.types.table.add(HlType::Ref(var));
        return Ok((var, arg));
    }
    Ok((var, var))
}

impl<'m, 'a> FnLower<'m, 'a> {
    fn new(m: &'m mut Module<'a>, func: u32, this: Option<(TypeIx, u32)>) -> Result<Self> {
        FnLower::new_in(m, func, this, None)
    }

    /// The lowering of `func`, a method, with `this`, or a function expression, with what it
    /// captures.
    fn new_in(
        m: &'m mut Module<'a>,
        func: u32,
        this: Option<(TypeIx, u32)>,
        captures: Option<&closures::Captures>,
    ) -> Result<Self> {
        let this_ty = this.map(|(t, _)| t);
        let this_class = this.map(|(_, c)| c);
        let tast = m.tast;
        let rec = tast.funcs()[func as usize];
        let ret_ty = m.types.to_type(rec.ret.get())?;
        let env_ty = captures.filter(|c| !c.vars.is_empty()).map(|c| c.ty);
        let mut param_tys = Vec::new();
        param_tys.extend(this_ty);
        param_tys.extend(env_ty);
        let mut var_tys = Vec::new();
        for p in tast.func_params(&rec) {
            let local = tast.locals()[p.local.get() as usize];
            let (var, arg) = param_types(m, p, local.ty.get())?;
            var_tys.push(var);
            param_tys.push(arg);
        }
        let f = Function::new(param_tys.iter().map(|t| TypeRef(*t as u32)).collect());
        let mut s = FnLower {
            m,
            tast,
            f,
            term: Vec::new(),
            cur: None,
            preds: Vec::new(),
            sealed: Vec::new(),
            defs: Vec::new(),
            incomplete: Vec::new(),
            phi_block: FxHashMap::default(),
            building: FxHashSet::default(),
            var_ty: FxHashMap::default(),
            replace: FxHashMap::default(),
            loops: Vec::new(),
            temps: 0,
            ret_ty,
            func,
            this_ty,
            this_class,
            address_taken: FxHashSet::default(),
            cell_of: FxHashMap::default(),
            captures: None,
            env: None,
            traps: Vec::new(),
            loop_traps: Vec::new(),
            caught: FxHashSet::default(),
            defaults: Vec::new(),
            proxies: methods::Proxies::default(),
        };
        if rec.root.get() != NONE {
            trycatch::assigned_in(tast, rec.root.get(), &mut s.proxies.assigned);
            address_taken(tast, rec.root.get(), &mut s.address_taken);
            trycatch::trap_written(tast, rec.root.get(), &mut s.address_taken);
        }
        // block 0 holds the parameters and falls into the body
        let entry = s.new_block();
        s.seal(entry);
        s.cur = Some(entry);
        let offset = usize::from(this_ty.is_some()) + usize::from(env_ty.is_some());
        if let Some(t) = this_ty {
            let v = s.f.new_value(TypeRef(t as u32), 0);
            s.emit(Instr::Param { dst: v, reg: 0 });
            s.var_ty.insert(THIS, t);
            s.write_var(THIS, entry, v);
        }
        if let (Some(t), Some(c)) = (env_ty, captures) {
            let at = usize::from(this_ty.is_some());
            let v = s.f.new_value(TypeRef(t as u32), at as u32);
            s.emit(Instr::Param {
                dst: v,
                reg: at as u32,
            });
            if c.group {
                s.env = Some(v);
                s.captures = Some(c.clone());
            } else {
                // the one captured local is the argument itself
                s.var_ty.insert(c.vars[0], t);
                s.write_var(c.vars[0], entry, v);
            }
        }
        for (i, p) in tast.func_params(&rec).iter().enumerate() {
            let at = i + offset;
            let arg_ty = param_tys[at];
            let v = s.f.new_value(TypeRef(arg_ty as u32), at as u32);
            s.emit(Instr::Param {
                dst: v,
                reg: at as u32,
            });
            let local = p.local.get();
            s.var_ty.insert(local, var_tys[i]);
            let default = p.default_value.get();
            let null_default = default != NONE && {
                let d = tast.node(default);
                d.kind == node_kind::CONST && d.flags == const_kind::NULL
            };
            if default != NONE && !null_default {
                s.defaults.push(DefaultArg {
                    var: local,
                    passed: v,
                    ty: var_tys[i],
                    default,
                });
            } else {
                s.write_var(local, entry, v);
            }
        }
        Ok(s)
    }

    /// A function of these parameter types whose body asserts and returns the default of `ret`.
    fn stub(m: &'m mut Module<'a>, params: &[TypeIx], ret: TypeIx) -> Result<Function> {
        let mut s = FnLower::bare_with(m, params, ret);
        for (at, ty) in params.iter().enumerate() {
            let v = s.f.new_value(TypeRef(*ty as u32), at as u32);
            s.emit(Instr::Param {
                dst: v,
                reg: at as u32,
            });
        }
        s.emit(Instr::Assert);
        let value = s.default_value(ret)?;
        s.terminate(Terminator::Ret { value });
        s.finish()
    }

    /// A function that takes nothing and has no body in the file, which the lowering builds from
    /// pieces: see [`Module::lower_init`].
    fn bare(m: &'m mut Module<'a>) -> Self {
        let void = m.types.table.add(HlType::Void);
        FnLower::bare_with(m, &[], void)
    }

    fn bare_with(m: &'m mut Module<'a>, params: &[TypeIx], ret_ty: TypeIx) -> Self {
        let tast = m.tast;
        let mut s = FnLower {
            m,
            tast,
            f: Function::new(params.iter().map(|t| TypeRef(*t as u32)).collect()),
            term: Vec::new(),
            cur: None,
            preds: Vec::new(),
            sealed: Vec::new(),
            defs: Vec::new(),
            incomplete: Vec::new(),
            phi_block: FxHashMap::default(),
            building: FxHashSet::default(),
            var_ty: FxHashMap::default(),
            replace: FxHashMap::default(),
            loops: Vec::new(),
            temps: 0,
            ret_ty,
            func: NONE,
            this_ty: None,
            this_class: None,
            address_taken: FxHashSet::default(),
            cell_of: FxHashMap::default(),
            captures: None,
            env: None,
            traps: Vec::new(),
            loop_traps: Vec::new(),
            caught: FxHashSet::default(),
            defaults: Vec::new(),
            proxies: methods::Proxies::default(),
        };
        let entry = s.new_block();
        s.seal(entry);
        s.cur = Some(entry);
        s
    }

    fn run(mut self) -> Result<Function> {
        let rec = self.tast.funcs()[self.func as usize];
        let body = rec.root.get();
        if body == NONE {
            return Err("the function has no body".into());
        }
        let first = self.new_block();
        self.jump(first);
        self.seal(first);
        self.cur = Some(first);
        self.settle_defaults()?;
        let v = self.expr(body)?;
        if self.cur.is_some() {
            // falling off the end returns the default of the return type
            let ret = self.ret_ty;
            let value = match v {
                Some(v) if !self.is_void(ret) => self.coerce(v, ret)?,
                _ => self.default_value(ret)?,
            };
            self.terminate(Terminator::Ret { value });
        }
        self.finish()
    }

    // ---- blocks and values

    fn new_block(&mut self) -> BlockId {
        let id = BlockId(self.f.blocks.len() as u32);
        self.f.blocks.push(Block {
            phis: Vec::new(),
            instrs: Vec::new(),
            term: Terminator::Ret { value: ValueId(0) },
            handler: self.traps.last().map(|t| t.handler),
        });
        self.term.push(None);
        self.preds.push(Vec::new());
        self.sealed.push(false);
        self.defs.push(FxHashMap::default());
        self.incomplete.push(Vec::new());
        id
    }

    fn emit(&mut self, i: Instr) {
        let b = self.cur.expect("emitting into a finished block");
        self.f.blocks[b.idx()].instrs.push(i);
    }

    fn value(&mut self, ty: TypeIx) -> ValueId {
        let t = TypeRef(ty as u32);
        let reg = self.f.new_reg(t);
        self.f.new_value(t, reg)
    }

    fn val_ty(&self, v: ValueId) -> TypeIx {
        self.f.value_ty(v).0 as usize
    }

    fn ty_of(&mut self, t: HlType) -> TypeIx {
        self.m.types.table.add(t)
    }

    fn is_void(&self, t: TypeIx) -> bool {
        self.m.types.table.types[t] == HlType::Void
    }

    fn terminate(&mut self, t: Terminator) {
        let b = self.cur.take().expect("terminating a finished block");
        let mut seen = FxHashSet::default();
        for s in t.successors() {
            if seen.insert(s) {
                self.preds[s.idx()].push(b);
            }
        }
        self.term[b.idx()] = Some(t);
    }

    fn jump(&mut self, target: BlockId) {
        if self.cur.is_some() {
            self.terminate(Terminator::Jump { target });
        }
    }

    fn seal(&mut self, b: BlockId) {
        let todo = std::mem::take(&mut self.incomplete[b.idx()]);
        self.sealed[b.idx()] = true;
        for (var, phi) in todo {
            self.add_phi_operands(var, phi, b);
        }
    }

    // ---- SSA construction

    fn write_var(&mut self, var: Var, b: BlockId, v: ValueId) {
        if let Some(slot) = self.captures.as_ref().and_then(|c| c.slot(var)) {
            self.write_captured(slot, v);
            return;
        }
        if self.address_taken.contains(&var) {
            let cell = self.cell_for(var);
            self.emit(Instr::CellSet { cell, src: v });
            return;
        }
        self.defs[b.idx()].insert(var, v);
    }

    /// The memory cell of a variable whose address is taken, made on first use.
    fn cell_for(&mut self, var: Var) -> CellId {
        if let Some(c) = self.cell_of.get(&var) {
            return *c;
        }
        let ty = self.var_ty[&var];
        let c = self.new_cell(ty);
        self.cell_of.insert(var, c);
        c
    }

    fn resolve(&self, mut v: ValueId) -> ValueId {
        while let Some(r) = self.replace.get(&v) {
            v = *r;
        }
        v
    }

    fn read_var(&mut self, var: Var, b: BlockId) -> Result<ValueId> {
        if let Some(slot) = self.captures.as_ref().and_then(|c| c.slot(var)) {
            let ty = *self
                .var_ty
                .get(&var)
                .ok_or_else(|| format!("a variable read before its declaration (local {var})"))?;
            return self.read_captured(slot, ty);
        }
        if self.address_taken.contains(&var) {
            let ty = *self
                .var_ty
                .get(&var)
                .ok_or_else(|| format!("a variable read before its declaration (local {var})"))?;
            let cell = self.cell_for(var);
            let dst = self.value(ty);
            self.emit(Instr::CellGet { dst, cell });
            return Ok(dst);
        }
        if let Some(v) = self.defs[b.idx()].get(&var).copied() {
            return Ok(self.resolve(v));
        }
        let ty = *self
            .var_ty
            .get(&var)
            .ok_or_else(|| format!("a variable read before its declaration (local {var})"))?;
        let v = if !self.sealed[b.idx()] {
            let phi = self.new_phi(b, ty);
            self.incomplete[b.idx()].push((var, phi));
            phi
        } else if self.preds[b.idx()].len() == 1 {
            let p = self.preds[b.idx()][0];
            self.read_var(var, p)?
        } else if self.preds[b.idx()].is_empty() {
            return Err(format!("local {var} is read where nothing defines it"));
        } else {
            let phi = self.new_phi(b, ty);
            self.write_var(var, b, phi);
            self.add_phi_operands(var, phi, b)
        };
        self.write_var(var, b, v);
        Ok(v)
    }

    fn new_phi(&mut self, b: BlockId, ty: TypeIx) -> ValueId {
        let v = self.value(ty);
        self.f.blocks[b.idx()].phis.push(Phi {
            dst: v,
            incoming: Vec::new(),
        });
        self.phi_block.insert(v, b);
        v
    }

    fn add_phi_operands(&mut self, var: Var, phi: ValueId, b: BlockId) -> ValueId {
        let preds = self.preds[b.idx()].clone();
        self.building.insert(phi);
        for p in preds {
            let v = self.read_var(var, p).unwrap_or(phi);
            if let Some(slot) = self.f.blocks[b.idx()]
                .phis
                .iter_mut()
                .find(|x| x.dst == phi)
            {
                slot.incoming.push((p, v));
            }
        }
        self.building.remove(&phi);
        self.remove_trivial_phi(phi)
    }

    /// A phi whose operands are all one value (or itself) is that value.
    fn remove_trivial_phi(&mut self, phi: ValueId) -> ValueId {
        if self.building.contains(&phi) {
            return phi;
        }
        let Some(b) = self.phi_block.get(&phi).copied() else {
            return phi;
        };
        let Some(entry) = self.f.blocks[b.idx()].phis.iter().find(|x| x.dst == phi) else {
            return self.resolve(phi);
        };
        let mut same: Option<ValueId> = None;
        for (_, op) in entry.incoming.clone() {
            let op = self.resolve(op);
            if Some(op) == same || op == phi {
                continue;
            }
            if same.is_some() {
                return phi;
            }
            same = Some(op);
        }
        let Some(same) = same else { return phi };
        self.replace.insert(phi, same);
        self.f.blocks[b.idx()].phis.retain(|x| x.dst != phi);
        // phis that used it may have become trivial
        let users: Vec<ValueId> = self
            .f
            .blocks
            .iter()
            .flat_map(|blk| blk.phis.iter())
            .filter(|p| p.incoming.iter().any(|(_, v)| self.resolve(*v) == same))
            .map(|p| p.dst)
            .collect();
        for u in users {
            if u != phi {
                self.remove_trivial_phi(u);
            }
        }
        self.resolve(same)
    }

    fn temp(&mut self, ty: TypeIx) -> Var {
        self.temps += 1;
        let var = TEMP | self.temps;
        self.var_ty.insert(var, ty);
        var
    }

    // ---- constants and conversions

    fn int_const(&mut self, v: i32) -> ValueId {
        let ty = self.ty_of(HlType::I32);
        let idx = self.m.int_index(v);
        let dst = self.value(ty);
        self.emit(Instr::Int { dst, idx });
        dst
    }

    fn float_const(&mut self, v: f64) -> ValueId {
        let ty = self.ty_of(HlType::F64);
        let idx = self.m.float_index(v);
        let dst = self.value(ty);
        self.emit(Instr::Float { dst, idx });
        dst
    }

    fn bool_const(&mut self, value: bool) -> ValueId {
        let ty = self.ty_of(HlType::Bool);
        let dst = self.value(ty);
        self.emit(Instr::Bool { dst, value });
        dst
    }

    fn void_value(&mut self) -> ValueId {
        let ty = self.ty_of(HlType::Void);
        let dst = self.value(ty);
        self.emit(Instr::Null { dst });
        dst
    }

    /// What a variable holds before anything is assigned to it.
    fn default_value(&mut self, ty: TypeIx) -> Result<ValueId> {
        match self.m.types.table.types[ty].clone() {
            HlType::Void => Ok(self.void_value()),
            HlType::I32 => Ok(self.int_const(0)),
            HlType::F64 => Ok(self.float_const(0.0)),
            HlType::Bool => Ok(self.bool_const(false)),
            // a narrower integer, or a single float, is zero in a register of its own type
            HlType::UI8 | HlType::UI16 | HlType::I64 => {
                let idx = self.m.int_index(0);
                let dst = self.value(ty);
                self.emit(Instr::Int { dst, idx });
                Ok(dst)
            }
            HlType::F32 => {
                let idx = self.m.float_index(0.0);
                let dst = self.value(ty);
                self.emit(Instr::Float { dst, idx });
                Ok(dst)
            }
            _ if self.m.types.table.is_nullable(ty) => {
                let dst = self.value(ty);
                self.emit(Instr::Null { dst });
                Ok(dst)
            }
            other => Err(format!("no default value for {other:?} yet")),
        }
    }

    fn coerce(&mut self, v: ValueId, to: TypeIx) -> Result<ValueId> {
        self.coerce_with(v, to, false)
    }

    /// [`Self::coerce`] as genhl's `cast_to ~force:true` does it: a pair of types that no rule
    /// knows is checked at run time. A call's result is converted this way, since a generic
    /// function returns its type parameter as Dynamic.
    fn coerce_forced(&mut self, v: ValueId, to: TypeIx) -> Result<ValueId> {
        self.coerce_with(v, to, true)
    }

    fn coerce_with(&mut self, v: ValueId, to: TypeIx, force: bool) -> Result<ValueId> {
        let from = self.val_ty(v);
        if from == to {
            return Ok(v);
        }
        if self.m.types.is_subclass_type(from, to) {
            let dst = self.value(to);
            self.emit(Instr::Cast {
                kind: CastKind::UnsafeCast,
                dst,
                src: v,
            });
            return Ok(dst);
        }
        let (a, b) = (
            self.m.types.table.types[from].clone(),
            self.m.types.table.types[to].clone(),
        );
        // an object is its own Dynamic: the runtime boxes values, never objects
        if matches!(b, HlType::Dyn)
            && matches!(
                a,
                HlType::Obj(_)
                    | HlType::Struct(_)
                    | HlType::Virtual(_)
                    | HlType::Array
                    | HlType::DynObj
            )
        {
            let dst = self.value(to);
            self.emit(Instr::Cast {
                kind: CastKind::UnsafeCast,
                dst,
                src: v,
            });
            return Ok(dst);
        }
        if let HlType::Ref(inner) = b {
            return self.reference_to(v, from, inner, to, force);
        }
        if let (HlType::Ref(inner), HlType::Null(_)) = (&a, &b) {
            return self.unreference(v, *inner, to, force);
        }
        let kind = match (a, b) {
            // numbers convert between their widths as the compiler's `cast_to` has it
            (
                HlType::I32 | HlType::UI8 | HlType::UI16 | HlType::I64 | HlType::F32 | HlType::F64,
                HlType::F32 | HlType::F64,
            ) => CastKind::ToSFloat,
            (
                HlType::I32 | HlType::UI8 | HlType::UI16 | HlType::I64 | HlType::F32 | HlType::F64,
                HlType::I32 | HlType::UI8 | HlType::UI16 | HlType::I64,
            ) => CastKind::ToInt,
            (HlType::Void, HlType::Dyn) => {
                let dst = self.value(to);
                self.emit(Instr::Null { dst });
                return Ok(dst);
            }
            (_, HlType::Dyn) => CastKind::ToDyn,
            // a structure of other fields is made one of these by looking its fields up by name
            (HlType::Virtual(_), HlType::Virtual(_)) => {
                if self.m.types.structure_fits(from, to) {
                    CastKind::UnsafeCast
                } else {
                    CastKind::ToVirtual
                }
            }
            (HlType::Obj(_), HlType::Virtual(v)) => {
                self.request_structure_methods(from, v)?;
                CastKind::ToVirtual
            }
            (HlType::Dyn | HlType::DynObj, HlType::Virtual(_)) => CastKind::ToVirtual,
            // one array implementation is checked at run time to be another
            (HlType::Obj(_), HlType::Obj(_))
                if self.m.types.is_array_impl(from) && self.m.types.is_array_impl(to) =>
            {
                CastKind::SafeCast
            }
            // a closure at another function type of as many parameters is bound to a wrapper
            (HlType::Fun(a, _), HlType::Fun(b, _)) if a.len() == b.len() => {
                return self.convert_function(v, to);
            }
            // a Dynamic is checked, and unboxed when it holds a number, at run time
            (HlType::Dyn, _) => CastKind::SafeCast,
            // a nullable number is its Dynamic: boxed in, checked out
            (HlType::Null(inner), _) if inner == to => CastKind::SafeCast,
            (_, HlType::Null(inner)) if inner == from => CastKind::ToDyn,
            // a nullable number met by another number: unboxed to its own type, then converted
            (HlType::Null(inner), other) if !matches!(other, HlType::Null(_)) => {
                let unboxed = self.coerce_with(v, inner, force)?;
                return self.coerce_with(unboxed, to, force);
            }
            // what the program says a call returns, where no rule above knows the pair
            _ if force => CastKind::SafeCast,
            _ => {
                let table = &self.m.types.table;
                return Err(format!(
                    "no conversion from {} to {} yet",
                    table.describe(from),
                    table.describe(to)
                ));
            }
        };
        let dst = self.value(to);
        self.emit(Instr::Cast { kind, dst, src: v });
        self.note_proxy(kind, from, dst, v);
        Ok(dst)
    }

    fn node_ty(&mut self, n: &NodeRec) -> Result<TypeIx> {
        if n.ty.get() == NONE {
            return Err("a node without a type".into());
        }
        self.m.types.to_type(n.ty.get())
    }

    // ---- expressions

    fn kid(&self, n: &NodeRec, i: usize) -> u32 {
        self.tast.kid_ids(n).start + i as u32
    }

    fn kids(&self, n: &NodeRec) -> Vec<u32> {
        self.tast.kid_ids(n).collect()
    }

    /// Lowers a node. The value is `None` for a statement, and when control cannot reach it.
    fn expr(&mut self, id: u32) -> Result<Option<ValueId>> {
        if self.cur.is_none() {
            return Ok(None);
        }
        let n = *self.tast.node(id);
        match n.kind {
            node_kind::CONST if n.flags == const_kind::THIS => {
                if self.this_ty.is_none() {
                    return Err("`this` outside a method".into());
                }
                let b = self.cur.unwrap();
                self.read_var(THIS, b).map(Some)
            }
            node_kind::CONST => self.constant(&n).map(Some),
            node_kind::FIELD => self.field_get(&n),
            node_kind::ARRAY => self.array_get(&n),
            node_kind::ARRAY_DECL => self.array_literal(&n),
            node_kind::OBJECT_DECL => self.object_literal(&n),
            node_kind::NEW => self.new_object(&n),
            node_kind::FUNCTION => self.function_value(&n),
            node_kind::TYPE_EXPR => self.type_value(&n),
            node_kind::LOCAL => {
                let local = n.a.get();
                let b = self.cur.unwrap();
                self.ensure_var(local)?;
                self.read_var(local, b).map(Some)
            }
            node_kind::PARENTHESIS | node_kind::META => self.expr(self.kid(&n, 0)),
            node_kind::BLOCK => {
                let mut last = None;
                for k in self.kids(&n) {
                    last = self.expr(k)?;
                }
                Ok(last)
            }
            node_kind::VAR => self.var_decl(&n).map(|_| None),
            node_kind::BINOP => self.binop(id, &n),
            node_kind::UNOP => self.unop(&n),
            node_kind::IF => self.if_expr(&n),
            node_kind::WHILE => self.while_loop(&n).map(|_| None),
            node_kind::RETURN => {
                let value = if n.flags & node_flag::HAS_VALUE != 0 {
                    match self.expr(self.kid(&n, 0))? {
                        Some(v) => {
                            let ret = self.ret_ty;
                            self.coerce(v, ret)?
                        }
                        None => return Ok(None),
                    }
                } else {
                    self.void_value()
                };
                self.leave_regions(0);
                self.terminate(Terminator::Ret { value });
                Ok(None)
            }
            node_kind::BREAK => {
                let (_, target) = *self.loops.last().ok_or("break outside a loop")?;
                self.leave_regions(self.loop_traps.last().copied().unwrap_or(0));
                self.jump(target);
                Ok(None)
            }
            node_kind::CONTINUE => {
                let (target, _) = *self.loops.last().ok_or("continue outside a loop")?;
                self.leave_regions(self.loop_traps.last().copied().unwrap_or(0));
                self.jump(target);
                Ok(None)
            }
            node_kind::CALL => self.call(&n),
            node_kind::THROW => self.throw(&n),
            node_kind::TRY => self.try_expr(&n),
            node_kind::SWITCH => self.switch_expr(&n),
            node_kind::ENUM_INDEX => self.enum_index(&n),
            node_kind::ENUM_PARAMETER => self.enum_parameter(&n),
            node_kind::CAST if n.flags & node_flag::HAS_TYPE == 0 => {
                let v = self.expr(self.kid(&n, 0))?;
                let to = self.node_ty(&n)?;
                match v {
                    Some(v) => self.coerce(v, to).map(Some),
                    None => Ok(None),
                }
            }
            other => Err(format!(
                "node kind {} is not lowered yet",
                NODE_KINDS
                    .iter()
                    .find(|e| e.1 == other)
                    .map_or("?", |e| e.0)
            )),
        }
    }

    /// A local used before the walk has seen it declared is a parameter or a declaration.
    fn ensure_var(&mut self, local: Var) -> Result<()> {
        if self.var_ty.contains_key(&local) {
            return Ok(());
        }
        let ty = self.tast.locals()[local as usize].ty.get();
        let ty = self.m.types.to_type(ty)?;
        self.var_ty.insert(local, ty);
        Ok(())
    }

    fn constant(&mut self, n: &NodeRec) -> Result<ValueId> {
        match n.flags {
            const_kind::INT => Ok(self.int_const(n.a.get() as i32)),
            const_kind::FLOAT => {
                let text = self.tast.string(n.a.get());
                let v: f64 = text
                    .parse()
                    .map_err(|_| format!("the float constant {text:?}"))?;
                Ok(self.float_const(v))
            }
            const_kind::BOOL => Ok(self.bool_const(n.a.get() != 0)),
            const_kind::NULL => self.null_value(n),
            const_kind::STRING => self.string_constant(n),
            other => Err(format!("constant kind {other} is not lowered yet")),
        }
    }

    fn var_decl(&mut self, n: &NodeRec) -> Result<()> {
        let local = n.a.get();
        self.ensure_var(local)?;
        let ty = self.var_ty[&local];
        let v = if n.flags & node_flag::HAS_INIT != 0 {
            match self.expr(self.kid(n, 0))? {
                Some(v) => self.coerce(v, ty)?,
                None => return Ok(()),
            }
        } else {
            self.default_value(ty)?
        };
        let b = self.cur.ok_or("a declaration in unreachable code")?;
        self.note_local(local, v);
        self.write_var(local, b, v);
        Ok(())
    }

    /// A call, with its result converted to the type the program gives the call.
    fn call(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let Some(result) = self.call_unconverted(n)? else {
            return Ok(None);
        };
        if n.ty.get() == NONE {
            return Ok(Some(result));
        }
        let want = self.node_ty(n)?;
        if self.is_void(want) {
            return Ok(Some(result));
        }
        let callee = *self.tast.node(self.kid(n, 0));
        self.coerce_result(&callee, result, want).map(Some)
    }

    fn call_unconverted(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let ids = self.kids(n);
        let callee = *self.tast.node(ids[0]);
        if callee.kind == node_kind::CONST && callee.flags == const_kind::SUPER {
            return self.super_constructor(&ids[1..]);
        }
        if callee.kind == node_kind::FIELD && callee.a.get() == field_access::ENUM {
            return self.enum_construct(&ids, &callee);
        }
        if callee.kind == node_kind::FIELD && callee.a.get() == field_access::INSTANCE {
            if self.holds_function(&callee) {
                return self.closure_call(&ids);
            }
            return self.method_call(&ids, &callee);
        }
        if callee.kind == node_kind::IDENT {
            let name = self.tast.string(callee.a.get());
            if name.starts_with('$') {
                return self.intrinsic(name, &ids[1..], n.ty.get());
            }
        }
        if callee.kind == node_kind::FIELD
            && callee.a.get() == field_access::ANON
            && let Some(done) = self.virtual_method_call(&ids, &callee)?
        {
            return Ok(done);
        }
        let holds_value = callee.kind == node_kind::FIELD
            && callee.a.get() == field_access::STATIC
            && self.holds_function(&callee);
        let value_callee = holds_value
            || matches!(
                callee.kind,
                node_kind::LOCAL | node_kind::PARENTHESIS | node_kind::CALL | node_kind::CAST
            )
            || (callee.kind == node_kind::FIELD && callee.a.get() == field_access::ANON);
        if value_callee {
            return self.closure_call(&ids);
        }
        if callee.kind == node_kind::FIELD
            && callee.a.get() == field_access::DYNAMIC
            && let Some(done) = self.std_downcast(n, &ids, &callee)?
        {
            return Ok(done);
        }
        if callee.kind != node_kind::FIELD || callee.a.get() != field_access::STATIC {
            let kind = NODE_KINDS
                .iter()
                .find(|e| e.1 == callee.kind)
                .map_or("?", |e| e.0);
            let how = if callee.kind == node_kind::FIELD {
                FIELD_ACCESSES
                    .iter()
                    .find(|e| e.1 == callee.a.get())
                    .map_or("?", |e| e.0)
            } else if callee.kind == node_kind::IDENT {
                self.tast.string(callee.a.get())
            } else {
                ""
            };
            return Err(format!("a call of a {kind} {how} is not lowered yet"));
        }
        let field = callee.b.get();
        if field == NONE {
            return Err("a call of a field the file does not name".into());
        }
        let rec = self.tast.fields()[field as usize];
        let class = self.m.types.class_name(rec.owner.get()).to_owned();
        let name = self.m.types.field_name(field).to_owned();
        let fun = self.m.types.fun_id(&class, &name) as usize;
        self.m.called.insert(fun as u32);
        let sig = self.m.types.to_type(rec.ty.get())?;
        if let Some((lib, symbol)) = self.m.types.native_of(field) {
            if let HlType::Fun(args, ret) = self.m.types.table.types[sig].clone() {
                let args = args.iter().map(|a| TypeRef(*a as u32)).collect();
                let import = air::v2::module::NativeImport::new(
                    fun,
                    lib.clone(),
                    symbol.clone(),
                    args,
                    TypeRef(ret as u32),
                );
                let _ = self.f.natives.declare(import);
            }
            self.m.add_native(lib, symbol, sig, fun as u32);
        } else if rec.func.get() != NONE {
            self.m.request(field);
        } else {
            return Err(format!("{class}.{name} has no body to lower"));
        }
        let HlType::Fun(params, ret) = self.m.types.table.types[sig].clone() else {
            return Err(format!("{class}.{name} is not a function"));
        };
        if params.len() != ids.len() - 1 {
            return Err(format!(
                "{class}.{name}: {} arguments for {} parameters",
                ids.len() - 1,
                params.len()
            ));
        }
        let mut args = Vec::new();
        for (k, p) in ids[1..].iter().zip(&params) {
            let Some(v) = self.expr(*k)? else {
                return Ok(None);
            };
            args.push(self.coerce(v, *p)?);
        }
        let dst = self.value(ret);
        self.emit(Instr::Call { dst, fun, args });
        Ok((!self.is_void(ret)).then_some(dst))
    }

    // ---- operators

    fn binop(&mut self, id: u32, n: &NodeRec) -> Result<Option<ValueId>> {
        let op = BINOPS[n.a.get() as usize];
        let ids = self.kids(n);
        match op {
            "OpAssign" => self.assign(ids[0], ids[1], None),
            "OpAssignOp" => {
                let inner = BINOPS[n.b.get() as usize];
                self.assign(ids[0], ids[1], Some(inner))
            }
            "OpEq" | "OpNotEq" | "OpGt" | "OpGte" | "OpLt" | "OpLte" | "OpBoolAnd" | "OpBoolOr" => {
                self.bool_value(id)
            }
            _ => {
                let ty = self.node_ty(n)?;
                let (Some(a), Some(b)) = (self.expr(ids[0])?, self.expr(ids[1])?) else {
                    return Ok(None);
                };
                self.arith(op, a, b, ty).map(Some)
            }
        }
    }

    fn arith(&mut self, op: &str, a: ValueId, b: ValueId, ty: TypeIx) -> Result<ValueId> {
        if op == "OpAdd" && self.is_string(ty) {
            return self.concat(a, b);
        }
        let (a, b) = (self.coerce(a, ty)?, self.coerce(b, ty)?);
        let kind = match op {
            "OpAdd" => BinOp::Add,
            "OpSub" => BinOp::Sub,
            "OpMult" => BinOp::Mul,
            "OpDiv" => BinOp::SDiv,
            "OpMod" => BinOp::SMod,
            "OpShl" => BinOp::Shl,
            "OpShr" => BinOp::SShr,
            "OpUShr" => BinOp::UShr,
            "OpAnd" => BinOp::And,
            "OpOr" => BinOp::Or,
            "OpXor" => BinOp::Xor,
            other => return Err(format!("operator {other} is not lowered yet")),
        };
        let numeric = matches!(self.m.types.table.types[ty], HlType::I32 | HlType::F64);
        if !numeric {
            return Err(format!(
                "arithmetic on {:?} is not lowered yet",
                self.m.types.table.types[ty]
            ));
        }
        let dst = self.value(ty);
        self.emit(Instr::BinOp {
            op: kind,
            dst,
            a,
            b,
        });
        Ok(dst)
    }

    fn assign(&mut self, target: u32, value: u32, op: Option<&str>) -> Result<Option<ValueId>> {
        let t = *self.tast.node(target);
        if t.kind == node_kind::FIELD {
            return self.assign_field(&t, value, op);
        }
        if t.kind == node_kind::ARRAY {
            return self.assign_element(&t, value, op);
        }
        if t.kind != node_kind::LOCAL {
            return Err(
                "only assignment to a local, an instance variable or an array element is lowered yet"
                    .into(),
            );
        }
        let local = t.a.get();
        self.ensure_var(local)?;
        let ty = self.var_ty[&local];
        let Some(rhs) = self.expr(value)? else {
            return Ok(None);
        };
        let b = self.cur.ok_or("an assignment in unreachable code")?;
        let new = match op {
            None => self.coerce(rhs, ty)?,
            Some(op) => {
                let old = self.read_var(local, b)?;
                self.arith(op, old, rhs, ty)?
            }
        };
        self.write_var(local, b, new);
        Ok(Some(new))
    }

    fn unop(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let op = UNOPS[n.a.get() as usize];
        let operand = self.kid(n, 0);
        match op {
            "OpNot" => {
                let Some(v) = self.expr(operand)? else {
                    return Ok(None);
                };
                let ty = self.val_ty(v);
                let dst = self.value(ty);
                self.emit(Instr::UnOp {
                    op: UnOp::Not,
                    dst,
                    src: v,
                });
                Ok(Some(dst))
            }
            "OpNeg" => {
                let Some(v) = self.expr(operand)? else {
                    return Ok(None);
                };
                let ty = self.val_ty(v);
                let dst = self.value(ty);
                self.emit(Instr::UnOp {
                    op: UnOp::Neg,
                    dst,
                    src: v,
                });
                Ok(Some(dst))
            }
            "OpNegBits" => {
                let Some(v) = self.expr(operand)? else {
                    return Ok(None);
                };
                let ones = self.int_const(-1);
                self.arith("OpXor", v, ones, self.val_ty(v)).map(Some)
            }
            "OpIncrement" | "OpDecrement" => {
                let t = *self.tast.node(operand);
                let postfix = n.flags & node_flag::POSTFIX != 0;
                if t.kind == node_kind::FIELD {
                    return self.step_field(&t, op == "OpIncrement", postfix);
                }
                if t.kind == node_kind::ARRAY {
                    return self.step_element(&t, op == "OpIncrement", postfix);
                }
                if t.kind != node_kind::LOCAL {
                    return Err(
                        "++ and -- on anything but a local, a field or an element are not lowered yet"
                            .into(),
                    );
                }
                let local = t.a.get();
                self.ensure_var(local)?;
                let b = self.cur.ok_or("an increment in unreachable code")?;
                let old = self.read_var(local, b)?;
                let new = self.stepped(old, op == "OpIncrement")?;
                self.write_var(local, b, new);
                Ok(Some(if postfix { old } else { new }))
            }
            other => Err(format!("operator {other} is not lowered yet")),
        }
    }

    /// `old` plus one, or minus one.
    fn stepped(&mut self, old: ValueId, up: bool) -> Result<ValueId> {
        let ty = self.val_ty(old);
        if self.m.types.table.types[ty] == HlType::I32 {
            let dst = self.value(ty);
            self.emit(Instr::UnOp {
                op: if up { UnOp::Incr } else { UnOp::Decr },
                dst,
                src: old,
            });
            return Ok(dst);
        }
        let one = self.float_const(1.0);
        self.arith(if up { "OpAdd" } else { "OpSub" }, old, one, ty)
    }

    /// A comparison or `&&`/`||` used as a value: branch, then merge a constant.
    fn bool_value(&mut self, id: u32) -> Result<Option<ValueId>> {
        let bool_ty = self.ty_of(HlType::Bool);
        let tmp = self.temp(bool_ty);
        let (yes, no, join) = (self.new_block(), self.new_block(), self.new_block());
        self.cond(id, yes, no)?;
        self.seal(yes);
        self.seal(no);
        self.cur = Some(yes);
        let t = self.bool_const(true);
        self.write_var(tmp, yes, t);
        self.jump(join);
        self.cur = Some(no);
        let f = self.bool_const(false);
        self.write_var(tmp, no, f);
        self.jump(join);
        self.seal(join);
        self.cur = Some(join);
        self.read_var(tmp, join).map(Some)
    }

    /// Branches to `yes` or `no` on the truth of a condition.
    fn cond(&mut self, id: u32, yes: BlockId, no: BlockId) -> Result<()> {
        if self.cur.is_none() {
            return Ok(());
        }
        let n = *self.tast.node(id);
        match n.kind {
            node_kind::PARENTHESIS => return self.cond(self.kid(&n, 0), yes, no),
            node_kind::UNOP if UNOPS[n.a.get() as usize] == "OpNot" => {
                return self.cond(self.kid(&n, 0), no, yes);
            }
            node_kind::CONST if n.flags == const_kind::BOOL => {
                self.jump(if n.a.get() != 0 { yes } else { no });
                return Ok(());
            }
            node_kind::BINOP => {
                let op = BINOPS[n.a.get() as usize];
                let ids = self.kids(&n);
                if matches!(op, "OpEq" | "OpNotEq")
                    && let Some(operand) = self.null_operand(&n)
                {
                    return self.null_test(operand, op == "OpEq", yes, no);
                }
                match op {
                    "OpBoolAnd" | "OpBoolOr" => {
                        let mid = self.new_block();
                        if op == "OpBoolAnd" {
                            self.cond(ids[0], mid, no)?;
                        } else {
                            self.cond(ids[0], yes, mid)?;
                        }
                        self.seal(mid);
                        self.cur = Some(mid);
                        return self.cond(ids[1], yes, no);
                    }
                    "OpEq" | "OpNotEq" | "OpGt" | "OpGte" | "OpLt" | "OpLte" => {
                        let (Some(a), Some(b)) = (self.expr(ids[0])?, self.expr(ids[1])?) else {
                            return Ok(());
                        };
                        let eq = matches!(op, "OpEq" | "OpNotEq");
                        let (a, b) = self.compare_operands(eq, a, b)?;
                        // genhl compares unsigned when both sides are `UInt` or integer constants;
                        // the unsigned conditions are `<` and `>=`, so the others swap operands
                        let unsigned = self.is_unsigned(ids[0]) && self.is_unsigned(ids[1]);
                        let (cond, a, b) = match (op, unsigned) {
                            ("OpEq", _) => (CondKind::Eq, a, b),
                            ("OpNotEq", _) => (CondKind::NotEq, a, b),
                            ("OpGt", false) => (CondKind::SGt, a, b),
                            ("OpGte", false) => (CondKind::SGte, a, b),
                            ("OpLt", false) => (CondKind::SLt, a, b),
                            (_, false) => (CondKind::SLte, a, b),
                            ("OpGt", true) => (CondKind::ULt, b, a),
                            ("OpGte", true) => (CondKind::UGte, a, b),
                            ("OpLt", true) => (CondKind::ULt, a, b),
                            (_, true) => (CondKind::UGte, b, a),
                        };
                        self.terminate(Terminator::CondJump {
                            cond,
                            a,
                            b: Some(b),
                            if_true: yes,
                            if_false: no,
                        });
                        return Ok(());
                    }
                    _ => {}
                }
            }
            _ => {}
        }
        let Some(v) = self.expr(id)? else {
            return Ok(());
        };
        let v = self.unboxed(v)?;
        self.terminate(Terminator::CondJump {
            cond: CondKind::True,
            a: v,
            b: None,
            if_true: yes,
            if_false: no,
        });
        Ok(())
    }

    // ---- control flow

    fn if_expr(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let ids = self.kids(n);
        let has_else = n.flags & node_flag::HAS_ELSE != 0;
        let ty = self.node_ty(n)?;
        let value_wanted = has_else && !self.is_void(ty);
        let tmp = value_wanted.then(|| self.temp(ty));
        let (then_b, else_b, join) = (self.new_block(), self.new_block(), self.new_block());
        self.cond(ids[0], then_b, if has_else { else_b } else { join })?;
        self.seal(then_b);
        if has_else {
            self.seal(else_b);
        }
        for (block, arm) in [(then_b, Some(ids[1])), (else_b, has_else.then(|| ids[2]))] {
            let Some(arm) = arm else { continue };
            if self.preds[block.idx()].is_empty() {
                continue;
            }
            self.cur = Some(block);
            let v = self.expr(arm)?;
            if let (Some(tmp), Some(v), Some(cur)) = (tmp, v, self.cur) {
                let v = self.coerce(v, ty)?;
                self.write_var(tmp, cur, v);
            }
            self.jump(join);
        }
        self.seal(join);
        self.cur = (!self.preds[join.idx()].is_empty()).then_some(join);
        match (tmp, self.cur) {
            (Some(tmp), Some(join)) => self.read_var(tmp, join).map(Some),
            _ => Ok(None),
        }
    }

    fn while_loop(&mut self, n: &NodeRec) -> Result<()> {
        let ids = self.kids(n);
        let do_while = n.flags & node_flag::DO_WHILE != 0;
        let (header, body, exit) = (self.new_block(), self.new_block(), self.new_block());
        // a do-while runs the body first; `continue` goes to the test either way
        let test = if do_while { self.new_block() } else { header };
        self.jump(if do_while { body } else { header });
        if do_while {
            // the body is the loop's header: its back edge comes from the test
            self.loops.push((test, exit));
            self.loop_traps.push(self.traps.len());
            self.cur = Some(body);
            self.expr(ids[1])?;
            self.jump(test);
            self.seal(test);
            self.cur = (!self.preds[test.idx()].is_empty()).then_some(test);
            self.cond(ids[0], body, exit)?;
            self.seal(body);
        } else {
            self.cur = Some(header);
            self.loops.push((header, exit));
            self.loop_traps.push(self.traps.len());
            self.cond(ids[0], body, exit)?;
            self.seal(body);
            self.cur = Some(body);
            self.expr(ids[1])?;
            self.jump(header);
            self.seal(header);
        }
        self.loops.pop();
        self.loop_traps.pop();
        self.seal(exit);
        self.cur = (!self.preds[exit.idx()].is_empty()).then_some(exit);
        Ok(())
    }

    // ---- the finished function

    /// Values made for phis that were then removed have no definition; the table keeps only what
    /// the code defines, renumbered.
    fn drop_undefined_values(&mut self) {
        let n = self.f.values.len();
        let mut defined = vec![false; n];
        for blk in &self.f.blocks {
            for phi in &blk.phis {
                defined[phi.dst.idx()] = true;
            }
            for ins in &blk.instrs {
                if let Some(d) = ins.dst() {
                    defined[d.idx()] = true;
                }
            }
        }
        let mut map = vec![ValueId(u32::MAX); n];
        let mut values = Vec::new();
        for (i, d) in defined.iter().enumerate() {
            if *d {
                map[i] = ValueId(values.len() as u32);
                values.push(self.f.values[i].clone());
            }
        }
        for blk in &mut self.f.blocks {
            for phi in &mut blk.phis {
                phi.dst = map[phi.dst.idx()];
                for (_, v) in &mut phi.incoming {
                    *v = map[v.idx()];
                }
            }
            for ins in &mut blk.instrs {
                ins.map_uses(&mut |v| map[v.idx()]);
                ins.map_dst(&mut |v| map[v.idx()]);
            }
            blk.term.map_uses(&mut |v| map[v.idx()]);
        }
        self.f.values = values;
    }

    fn finish(mut self) -> Result<Function> {
        let n = self.f.blocks.len();
        // blocks nothing reaches are dropped
        let mut reach = vec![false; n];
        let mut stack = vec![0usize];
        while let Some(b) = stack.pop() {
            if std::mem::replace(&mut reach[b], true) {
                continue;
            }
            match &self.term[b] {
                Some(t) => stack.extend(t.successors().iter().map(|s| s.idx())),
                None => return Err(format!("block b{b} was never finished")),
            }
        }
        let mut renumber = vec![u32::MAX; n];
        let mut next = 0u32;
        for b in 0..n {
            if reach[b] {
                renumber[b] = next;
                next += 1;
            }
        }
        let replace = std::mem::take(&mut self.replace);
        let resolve = |mut v: ValueId| {
            while let Some(r) = replace.get(&v) {
                v = *r;
            }
            v
        };
        let old = std::mem::take(&mut self.f.blocks);
        let mut blocks = Vec::new();
        for (i, mut blk) in old.into_iter().enumerate() {
            if !reach[i] {
                continue;
            }
            let mut term = self.term[i].take().unwrap();
            term.map_targets(&mut |t| BlockId(renumber[t.idx()]));
            term.map_uses(&mut |v| resolve(v));
            for phi in &mut blk.phis {
                phi.incoming.retain(|(p, _)| reach[p.idx()]);
                for (p, v) in &mut phi.incoming {
                    *p = BlockId(renumber[p.idx()]);
                    *v = resolve(*v);
                }
            }
            for ins in &mut blk.instrs {
                ins.map_uses(&mut |v| resolve(v));
            }
            blk.term = term;
            // a region's handler is a successor of the block that opens it, so it is kept
            blk.handler = blk.handler.map(|h| BlockId(renumber[h.idx()]));
            blocks.push(blk);
        }
        self.f.blocks = blocks;
        self.drop_undefined_values();
        self.f.int_pool_base = self.m.ints.len();
        let mut floats: Vec<TypeRef> = Vec::new();
        for t in [HlType::F32, HlType::F64] {
            if let Some(ix) = self.m.types.table.lookup(&t) {
                floats.push(TypeRef(ix as u32));
            }
        }
        floats.sort_by_key(|t| t.0);
        self.f.float_types = floats;
        Ok(self.f)
    }
}
