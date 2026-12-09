//! Function expressions, and calls of values that hold a function.
//!
//! A function expression becomes a function of its own. The locals it uses from outside, which
//! the compiler marks as captured, reach it through its first argument, copied when the closure
//! is made: the compiler has already put a variable that is assigned after it is captured in a
//! box, so a copy is exact. With no captured local the closure is static; with one local of a
//! pointer type that local is the argument; otherwise the argument is an environment, an enum of
//! one construct that holds them all, shared with a closure made inside this one when that
//! closure takes nothing the environment lacks.

use std::collections::{BTreeSet, HashSet};

use air::v2::ir::*;
use ash_tast::Tast;
use ash_tast::format::*;

use super::{FnLower, Result, Var};
use crate::build::Resolution;
use crate::hl::{HlType, TypeIx};

/// The locals a closure takes from the function around it, and how they reach it.
#[derive(Clone)]
pub(super) struct Captures {
    /// The captured locals, in the order the environment holds them.
    pub vars: Vec<Var>,
    /// What the closure's first argument is: the one local's type, or the environment's.
    pub ty: TypeIx,
    /// Whether the argument is an environment holding `vars`.
    pub group: bool,
}

impl Captures {
    /// Nothing captured: the closure takes no argument for it.
    fn none(void: TypeIx) -> Captures {
        Captures {
            vars: Vec::new(),
            ty: void,
            group: false,
        }
    }

    /// Where `var` sits in the environment.
    pub fn slot(&self, var: Var) -> Option<usize> {
        if self.group {
            self.vars.iter().position(|v| *v == var)
        } else {
            None
        }
    }
}

/// The captured locals the function `func` uses and does not declare, which includes those its
/// own function expressions use, by local id.
fn free_captures(tast: Tast, func: u32) -> Vec<Var> {
    let mut declared = HashSet::new();
    let mut used = BTreeSet::new();
    walk_function(tast, func, &mut declared, &mut used);
    used.into_iter().filter(|v| !declared.contains(v)).collect()
}

fn walk_function(tast: Tast, func: u32, declared: &mut HashSet<Var>, used: &mut BTreeSet<Var>) {
    let rec = tast.funcs()[func as usize];
    for p in tast.func_params(&rec) {
        declared.insert(p.local.get());
        if p.default_value.get() != NONE {
            walk(tast, p.default_value.get(), declared, used);
        }
    }
    if rec.root.get() != NONE {
        walk(tast, rec.root.get(), declared, used);
    }
}

fn walk(tast: Tast, node: u32, declared: &mut HashSet<Var>, used: &mut BTreeSet<Var>) {
    let n = *tast.node(node);
    match n.kind {
        node_kind::LOCAL => {
            let local = n.a.get();
            if tast.locals()[local as usize].flags.get() & local_flag::CAPTURED != 0 {
                used.insert(local);
            }
        }
        node_kind::VAR | node_kind::CATCH | node_kind::FOR => {
            declared.insert(n.a.get());
        }
        node_kind::FUNCTION => {
            walk_function(tast, n.a.get(), declared, used);
            return;
        }
        _ => {}
    }
    for k in tast.kid_ids(&n) {
        walk(tast, k, declared, used);
    }
}

impl<'m, 'a> FnLower<'m, 'a> {
    /// The captures of a closure that uses `free` from here: this function's own environment,
    /// when it holds them all, else a new one.
    fn captures_for(&mut self, free: Vec<Var>) -> Result<(Captures, bool)> {
        if free.is_empty() {
            let void = self.ty_of(HlType::Void);
            return Ok((Captures::none(void), false));
        }
        if let Some(own) = &self.captures
            && own.group
            && free.iter().all(|v| own.vars.contains(v))
        {
            return Ok((own.clone(), true));
        }
        let mut tys = Vec::new();
        for v in &free {
            let ty = self.tast.locals()[*v as usize].ty.get();
            tys.push(self.m.types.to_type(ty)?);
        }
        if let [only] = tys[..]
            && self.m.types.table.is_nullable(only)
        {
            return Ok((
                Captures {
                    vars: free,
                    ty: only,
                    group: false,
                },
                false,
            ));
        }
        let ty = self.m.env_enum(tys);
        Ok((
            Captures {
                vars: free,
                ty,
                group: true,
            },
            false,
        ))
    }

    /// The value of a function expression: a closure over what it captures.
    pub(super) fn function_value(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let func = n.a.get();
        let rec = self.tast.funcs()[func as usize];
        if self
            .tast
            .func_params(&rec)
            .iter()
            .any(|p| p.default_value.get() != NONE)
        {
            return Err("a function expression with a default argument is not lowered yet".into());
        }
        let free = free_captures(self.tast, func);
        let (captures, shared) = self.captures_for(free)?;
        let fun = self.m.closure_function(func, captures.clone()) as usize;
        let want = self.node_ty(n)?;
        let dst = self.value(want);
        if shared {
            let obj = self.env.ok_or("a shared environment with no environment")?;
            self.emit(Instr::InstanceClosure { dst, fun, obj });
        } else if captures.vars.is_empty() {
            self.emit(Instr::StaticClosure { dst, fun });
        } else if !captures.group {
            let obj = self.read_local(captures.vars[0])?;
            self.emit(Instr::InstanceClosure { dst, fun, obj });
        } else {
            let env = self.value(captures.ty);
            self.emit(Instr::EnumAlloc {
                dst: env,
                construct: 0,
            });
            for (field, var) in captures.vars.iter().enumerate() {
                let src = self.read_local(*var)?;
                self.emit(Instr::SetEnumField {
                    value: env,
                    construct: 0,
                    field,
                    src,
                });
            }
            self.emit(Instr::InstanceClosure { dst, fun, obj: env });
        }
        Ok(Some(dst))
    }

    /// The current value of a local.
    fn read_local(&mut self, var: Var) -> Result<ValueId> {
        self.ensure_var(var)?;
        let b = self.cur.ok_or("a read in unreachable code")?;
        self.read_var(var, b)
    }

    /// A captured local that lives in the closure's environment, read.
    pub(super) fn read_captured(&mut self, slot: usize, ty: TypeIx) -> Result<ValueId> {
        let value = self.env.ok_or("a captured local with no environment")?;
        let dst = self.value(ty);
        self.emit(Instr::EnumField {
            dst,
            value,
            construct: 0,
            field: slot,
        });
        Ok(dst)
    }

    /// A captured local that lives in the closure's environment, written.
    pub(super) fn write_captured(&mut self, slot: usize, src: ValueId) {
        if let Some(value) = self.env {
            self.emit(Instr::SetEnumField {
                value,
                construct: 0,
                field: slot,
                src,
            });
        }
    }

    /// Whether the field a node names is a variable, which may hold a function value, and not a
    /// method. A `dynamic` method is still a method here: a call of one is lowered as of the
    /// function it is declared with.
    pub(super) fn holds_function(&self, callee: &NodeRec) -> bool {
        let field = callee.b.get();
        if field == NONE {
            return false;
        }
        self.tast.fields()[field as usize].flags.get() & field_flag::METHOD == 0
    }

    /// A call of the function `callee` evaluates to: a local, a parenthesis, another call, or a
    /// variable that holds a function. The arguments take the types of the callee's function
    /// type; a `Dynamic` callee takes them as `Dynamic`.
    pub(super) fn closure_call(&mut self, ids: &[u32]) -> Result<Option<ValueId>> {
        let callee = *self.tast.node(ids[0]);
        let Some(f) = self.expr(ids[0])? else {
            return Ok(None);
        };
        let tfun = self.node_ty(&callee)?;
        let f = self.coerce(f, tfun)?;
        let args_in = &ids[1..];
        let (params, ret) = match self.m.types.table.types[tfun].clone() {
            HlType::Fun(params, ret) => (params, ret),
            HlType::Dyn => {
                let dynamic = self.ty_of(HlType::Dyn);
                (vec![dynamic; args_in.len()], dynamic)
            }
            other => {
                return Err(format!(
                    "a call of a value of type {other:?} is not lowered yet"
                ));
            }
        };
        if params.len() != args_in.len() {
            return Err(format!(
                "a call of a function value with {} arguments for {} parameters",
                args_in.len(),
                params.len()
            ));
        }
        self.emit(Instr::NullCheck { value: f });
        let mut args = Vec::new();
        for (k, p) in args_in.iter().zip(&params) {
            let Some(v) = self.expr(*k)? else {
                return Ok(None);
            };
            args.push(self.coerce(v, *p)?);
        }
        let dst = self.value(ret);
        self.emit(Instr::CallClosure { dst, fun: f, args });
        Ok((!self.is_void(ret)).then_some(dst))
    }

    /// A method used as a value: a static one is a static closure, an instance one a closure
    /// bound to its object, which goes through the method table when a subclass overrides it.
    /// `None` when the node is not a method.
    pub(super) fn method_value(&mut self, n: &NodeRec) -> Result<Option<Option<ValueId>>> {
        let access = n.a.get();
        let field = n.b.get();
        if field == NONE
            || !matches!(
                access,
                field_access::STATIC | field_access::CLOSURE | field_access::INSTANCE
            )
        {
            return Ok(None);
        }
        let rec = self.tast.fields()[field as usize];
        let flags = rec.flags.get();
        if flags & field_flag::METHOD == 0
            || flags & (field_flag::DYNAMIC | field_flag::EXTERN) != 0
        {
            return Ok(None);
        }
        let want = self.node_ty(n)?;
        if access == field_access::STATIC {
            let class = self.m.types.class_name(rec.owner.get()).to_owned();
            let name = self.m.types.field_name(field).to_owned();
            if rec.func.get() == NONE {
                return Err(format!("{class}.{name} has no body to lower"));
            }
            let fun = self.m.types.fun_id(&class, &name) as usize;
            self.m.called.insert(fun as u32);
            self.m.request(field);
            let dst = self.value(want);
            self.emit(Instr::StaticClosure { dst, fun });
            return Ok(Some(Some(dst)));
        }
        let Some(obj) = self.expr(self.kid(n, 0))? else {
            return Ok(Some(None));
        };
        let held = self.val_ty(obj);
        let name = self.m.types.field_name(field).to_owned();
        let Some(class) = self.m.types.class_of_object(held) else {
            return Err(format!(
                "{name}: a method of {:?} used as a value is not lowered yet",
                self.m.types.table.types[held]
            ));
        };
        self.emit(Instr::NullCheck { value: obj });
        let dst = self.value(want);
        match self.m.types.resolve_method(class, field)? {
            Resolution::One(target) => {
                let t = self.tast.fields()[target as usize];
                if t.func.get() == NONE {
                    return Err(format!("{name} has no body to lower"));
                }
                let owner = self.m.types.class_name(t.owner.get()).to_owned();
                let fun = self.m.types.fun_id(&owner, &name) as usize;
                self.m.called.insert(fun as u32);
                self.m.request(target);
                self.emit(Instr::InstanceClosure { dst, fun, obj });
            }
            Resolution::Many { slot, targets } => {
                let mut funs = Vec::new();
                for target in targets {
                    let t = self.tast.fields()[target as usize];
                    if t.func.get() == NONE {
                        return Err(format!("{name}: an implementation has no body"));
                    }
                    let owner = self.m.types.class_name(t.owner.get()).to_owned();
                    let fun = self.m.types.fun_id(&owner, &name);
                    self.m.called.insert(fun);
                    self.m.request(target);
                    funs.push(fun as usize);
                }
                self.m
                    .table_calls
                    .insert((TypeRef(held as u32), slot as usize), funs);
                self.emit(Instr::VirtualClosure {
                    dst,
                    obj,
                    field: slot as usize,
                });
            }
        }
        Ok(Some(Some(dst)))
    }

    /// The constructor of the function a function expression becomes. Its first argument is the
    /// captured local or the environment, when it captures anything.
    pub(super) fn closure(
        m: &'m mut super::Module<'a>,
        func: u32,
        captures: &Captures,
    ) -> Result<Self> {
        FnLower::new_in(m, func, None, Some(captures))
    }
}
