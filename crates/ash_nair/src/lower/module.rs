//! The module being built: the functions asked for and lowered, the types, and the constant pools
//! the instructions index.

use air::v2::ir::*;
use air::v2::{FxHashMap, FxHashSet};
use ash_tast::Tast;
use ash_tast::format::*;

use super::closures::Captures;
use super::{FnLower, Result};
use crate::build::TypeBuilder;
use crate::hl::{EnumType, HlType, TypeIx};

/// A lowered function and where it belongs in the module.
#[derive(Clone)]
pub struct Lowered {
    pub name: String,
    pub findex: u32,
    /// The function's type.
    pub sig: TypeIx,
    pub function: Function,
    /// The class this function is the constructor of.
    pub ctor_of: Option<u32>,
}

/// The parts of a function a call of it, or a stub for it, needs: see [`Module::lower_field`].
pub(super) struct FieldHeader {
    class: String,
    name: String,
    findex: u32,
    sig: TypeIx,
    this_ty: Option<(TypeIx, u32)>,
}

/// A function expression the lowering met: where its function goes, and what it captures.
#[derive(Clone)]
pub(super) struct ClosureFn {
    pub findex: u32,
    pub captures: Captures,
}

/// A constant object the module holds in a global: a string literal.
#[derive(Clone, Copy, Debug)]
pub struct Constant {
    pub global: u32,
    /// The text, as an index into the module's string pool.
    pub text: usize,
}

/// A function the runtime provides, which the module calls.
#[derive(Clone, Debug)]
pub struct Native {
    pub lib: String,
    pub name: String,
    /// The function type.
    pub ty: TypeIx,
    pub findex: u32,
}

/// The module being built: its types, and the constant pools the instructions index.
pub struct Module<'a> {
    pub types: TypeBuilder<'a>,
    pub(super) tast: Tast<'a>,
    pub natives: Vec<Native>,
    pub(super) requested: FxHashSet<u32>,
    pub(super) pending: Vec<u32>,
    /// The functions some lowered body calls.
    pub(super) called: FxHashSet<u32>,
    /// The function expressions met so far, by the function's id in the file, and the ones not
    /// lowered yet.
    pub(super) closures: FxHashMap<u32, ClosureFn>,
    pending_closures: Vec<u32>,
    /// The function that converts a closure of the first type to the second, and the pairs not
    /// lowered yet.
    wrappers: FxHashMap<(TypeIx, TypeIx), u32>,
    pending_wrappers: Vec<(TypeIx, TypeIx)>,
    /// The type of the environment that holds these types, each one a captured variable.
    env_types: FxHashMap<Vec<TypeIx>, TypeIx>,
    /// The functions a call through a method table may run, by the receiver's type and the slot.
    pub table_calls: FxHashMap<(TypeRef, usize), Vec<usize>>,
    pub ints: Vec<i32>,
    pub(super) int_at: FxHashMap<i32, usize>,
    pub floats: Vec<f64>,
    pub(super) float_at: FxHashMap<u64, usize>,
    pub strings: Vec<String>,
    pub(super) string_at: FxHashMap<String, usize>,
    /// The global that holds each string literal's `String` object, and the constants to put in
    /// them when the module starts.
    pub(super) string_globals: FxHashMap<String, u32>,
    pub constants: Vec<Constant>,
}

impl<'a> Module<'a> {
    pub fn new(tast: Tast<'a>) -> Module<'a> {
        Module {
            types: TypeBuilder::new(tast),
            tast,
            natives: Vec::new(),
            requested: FxHashSet::default(),
            pending: Vec::new(),
            called: FxHashSet::default(),
            closures: FxHashMap::default(),
            pending_closures: Vec::new(),
            wrappers: FxHashMap::default(),
            pending_wrappers: Vec::new(),
            env_types: FxHashMap::default(),
            table_calls: FxHashMap::default(),
            ints: Vec::new(),
            int_at: FxHashMap::default(),
            floats: Vec::new(),
            float_at: FxHashMap::default(),
            strings: Vec::new(),
            string_at: FxHashMap::default(),
            string_globals: FxHashMap::default(),
            constants: Vec::new(),
        }
    }

    pub(super) fn int_index(&mut self, v: i32) -> usize {
        if let Some(i) = self.int_at.get(&v) {
            return *i;
        }
        self.ints.push(v);
        self.int_at.insert(v, self.ints.len() - 1);
        self.ints.len() - 1
    }

    pub(super) fn float_index(&mut self, v: f64) -> usize {
        if let Some(i) = self.float_at.get(&v.to_bits()) {
            return *i;
        }
        self.floats.push(v);
        self.float_at.insert(v.to_bits(), self.floats.len() - 1);
        self.floats.len() - 1
    }

    /// Asks for the function a field holds to be lowered, if it has not been asked for.
    pub(super) fn string_index(&mut self, text: &str) -> usize {
        if let Some(i) = self.string_at.get(text) {
            return *i;
        }
        self.strings.push(text.to_owned());
        self.string_at
            .insert(text.to_owned(), self.strings.len() - 1);
        self.strings.len() - 1
    }

    /// The global that holds the `String` constant `text`, made on first use.
    pub(super) fn string_global(&mut self, text: &str, ty: TypeIx) -> u32 {
        if let Some(g) = self.string_globals.get(text) {
            return *g;
        }
        let global = self.types.table.globals.len() as u32;
        self.types.table.globals.push((String::new(), ty));
        let text_ix = self.string_index(text);
        self.string_globals.insert(text.to_owned(), global);
        self.constants.push(Constant {
            global,
            text: text_ix,
        });
        global
    }

    pub(super) fn request(&mut self, field: u32) {
        if self.requested.insert(field) {
            self.pending.push(field);
        }
    }

    pub(super) fn add_native(&mut self, lib: String, name: String, ty: TypeIx, findex: u32) {
        if !self.natives.iter().any(|n| n.findex == findex) {
            self.natives.push(Native {
                lib,
                name,
                ty,
                findex,
            });
        }
    }

    /// Lowers `entry` and every function it calls that has a body, and notes the natives.
    pub fn lower_program(&mut self, entry: u32) -> Result<Vec<Lowered>> {
        self.lower_all(&[entry])
    }

    /// Lowers each of `entries` and the functions they call. Every function a body names must
    /// end up defined, by a body or a native; one that only a layout names (a method in an
    /// object's method table that no lowered call reaches) is left out.
    pub fn lower_all(&mut self, entries: &[u32]) -> Result<Vec<Lowered>> {
        for entry in entries {
            self.request(*entry);
        }
        let mut out = Vec::new();
        loop {
            let lowered = if let Some(f) = self.pending.pop() {
                self.lower_field(f).map_err(|why| {
                    let owner = self.tast.fields()[f as usize].owner.get();
                    format!(
                        "{}.{}: {why}",
                        self.types.class_name(owner),
                        self.types.field_name(f)
                    )
                })?
            } else if let Some(func) = self.pending_closures.pop() {
                self.lower_closure(func)
                    .map_err(|why| format!("function#{func}: {why}"))?
            } else if let Some((from, to)) = self.pending_wrappers.pop() {
                self.lower_wrapper(from, to)
                    .map_err(|why| format!("a function conversion: {why}"))?
            } else if self.request_runtime_hooks() {
                continue;
            } else {
                break;
            };
            out.push(lowered);
        }
        let defined: FxHashSet<u32> = out
            .iter()
            .map(|l| l.findex)
            .chain(self.natives.iter().map(|n| n.findex))
            .collect();
        for findex in &self.called {
            if !defined.contains(findex) {
                let (class, name) = &self.types.fun_names[*findex as usize];
                return Err(format!("{class}.{name} is called but not lowered"));
            }
        }
        // The pool kept growing after the first function was done. An index at or past a
        // function's base means a pass minted it, so every base is the final length, or a
        // function that finished early would read its callees' constants as minted ones once
        // they are inlined into it.
        for l in &mut out {
            l.function.int_pool_base = self.ints.len();
        }
        Ok(out)
    }

    /// Asks for the methods the runtime calls by name on an object, with no call in the program
    /// to name them. The runtime casts an object through its class's `__cast`, so every class the
    /// file lays out gets the one it declares. True when that asked for a function not asked for
    /// before.
    fn request_runtime_hooks(&mut self) -> bool {
        const HOOKS: [&str; 1] = ["__cast"];
        let classes: Vec<u32> = self
            .types
            .table
            .objs
            .iter()
            .filter_map(|o| self.types.class_id(&o.name))
            .collect();
        let mut asked = false;
        for class in classes {
            for hook in HOOKS {
                let Some(field) = self.types.declared_field(class, hook) else {
                    continue;
                };
                if self.tast.fields()[field as usize].func.get() != NONE
                    && self.requested.insert(field)
                {
                    self.pending.push(field);
                    asked = true;
                }
            }
        }
        asked
    }

    /// The type of an environment holding variables of these types: an enum of one construct.
    pub(super) fn env_enum(&mut self, tys: Vec<TypeIx>) -> TypeIx {
        if let Some(t) = self.env_types.get(&tys) {
            return *t;
        }
        let table = &mut self.types.table;
        table.enums.push(EnumType {
            name: String::new(),
            global: None,
            fields: vec![(String::new(), tys.clone())],
        });
        let ty = table.add(HlType::Enum(table.enums.len() - 1));
        self.env_types.insert(tys, ty);
        ty
    }

    /// The function index of the function expression `func`, to be lowered with `captures` the
    /// first time it is asked for.
    pub(super) fn closure_function(&mut self, func: u32, captures: Captures) -> u32 {
        if let Some(c) = self.closures.get(&func) {
            return c.findex;
        }
        let findex = self.types.fun_id("", &format!("function#{func}"));
        self.closures.insert(func, ClosureFn { findex, captures });
        self.pending_closures.push(func);
        self.called.insert(findex);
        findex
    }

    /// Lowers the function expression `func`, which a body asked for with
    /// [`Module::closure_function`].
    fn lower_closure(&mut self, func: u32) -> Result<Lowered> {
        let ClosureFn { findex, captures } = self.closures[&func].clone();
        let rec = self.tast.funcs()[func as usize];
        let mut params = Vec::new();
        if !captures.vars.is_empty() {
            params.push(captures.ty);
        }
        for p in self.tast.func_params(&rec) {
            let local = self.tast.locals()[p.local.get() as usize];
            params.push(super::param_types(self, p, local.ty.get())?.1);
        }
        let ret = self.types.to_type(rec.ret.get())?;
        let sig = self.types.table.add(HlType::Fun(params, ret));
        let function = FnLower::closure(self, func, &captures)?.run()?;
        Ok(Lowered {
            name: format!("function#{func}"),
            findex,
            sig,
            function,
            ctor_of: None,
        })
    }

    /// The function index of the wrapper that takes a closure of type `from` and gives one of
    /// type `to`, to be lowered the first time it is asked for.
    pub(super) fn wrapper_function(&mut self, from: TypeIx, to: TypeIx) -> u32 {
        if let Some(findex) = self.wrappers.get(&(from, to)) {
            return *findex;
        }
        let findex = self
            .types
            .fun_id("", &format!("function_wrapper#{}", self.wrappers.len()));
        self.wrappers.insert((from, to), findex);
        self.pending_wrappers.push((from, to));
        self.called.insert(findex);
        findex
    }

    /// Lowers the wrapper of [`Module::wrapper_function`]: it takes the closure it wraps, then
    /// the arguments of the type `to`.
    fn lower_wrapper(&mut self, from: TypeIx, to: TypeIx) -> Result<Lowered> {
        let findex = self.wrappers[&(from, to)];
        let (HlType::Fun(inner, inner_ret), HlType::Fun(outer, outer_ret)) = (
            self.types.table.types[from].clone(),
            self.types.table.types[to].clone(),
        ) else {
            return Err("a conversion between types that are not functions".into());
        };
        let mut params = vec![from];
        params.extend(outer.iter().copied());
        let sig = self.types.table.add(HlType::Fun(params, outer_ret));
        let function = FnLower::wrapper(self, from, &inner, inner_ret, &outer, outer_ret)?;
        Ok(Lowered {
            name: format!("function_wrapper#{findex}"),
            findex,
            sig,
            function,
            ctor_of: None,
        })
    }

    /// What a call of a function needs to know of it: its name, its function index, its type
    /// (a method's taking its object first), and the object's type and class for a method.
    pub(super) fn field_header(&mut self, field: u32) -> Result<FieldHeader> {
        let rec = self.tast.fields()[field as usize];
        let class = self.types.class_name(rec.owner.get()).to_owned();
        let name = self.types.field_name(field).to_owned();
        let findex = self.types.fun_id(&class, &name);
        let mut sig = self.types.to_type(rec.ty.get())?;
        let flags = rec.flags.get();
        // a method takes its object first, which its declared type does not say
        let this_ty = if flags & field_flag::METHOD != 0 && flags & field_flag::STATIC == 0 {
            let owner = rec.owner.get();
            let t = self.types.class_type(owner, &[], false, None)?;
            if let HlType::Fun(params, ret) = self.types.table.types[sig].clone() {
                let mut all = vec![t];
                all.extend(params);
                sig = self.types.table.add(HlType::Fun(all, ret));
            }
            Some((t, owner))
        } else {
            None
        };
        Ok(FieldHeader {
            class,
            name,
            findex,
            sig,
            this_ty,
        })
    }

    /// Lowers the function a field holds, naming it as calls to it do.
    pub fn lower_field(&mut self, field: u32) -> Result<Lowered> {
        let rec = self.tast.fields()[field as usize];
        let func = rec.func.get();
        if func == NONE {
            return Err("the field has no body".into());
        }
        let FieldHeader {
            class,
            name,
            findex,
            sig,
            this_ty,
        } = self.field_header(field)?;
        let function = FnLower::new(self, func, this_ty)?.run()?;
        let flags = rec.flags.get();
        let ctor_of = (name == "new" && flags & field_flag::STATIC == 0).then(|| rec.owner.get());
        Ok(Lowered {
            name: format!("{class}.{name}"),
            findex,
            sig,
            function,
            ctor_of,
        })
    }

    /// A function of the field's type whose body asserts, to stand where an object's method table
    /// names a method that nothing lowered defines: the table is part of the type, so the file
    /// needs something there, but no call the program makes reaches it.
    pub fn lower_stub(&mut self, field: u32) -> Result<Lowered> {
        let FieldHeader {
            class,
            name,
            findex,
            sig,
            ..
        } = self.field_header(field)?;
        let HlType::Fun(params, ret) = self.types.table.types[sig].clone() else {
            return Err(format!("{class}.{name} is not a function"));
        };
        let function = FnLower::stub(self, &params, ret)?;
        Ok(Lowered {
            name: format!("{class}.{name}"),
            findex,
            sig,
            function,
            ctor_of: None,
        })
    }

    /// A stub for each method that an object's method table or bindings name and that `lowered`
    /// and the natives do not define, ready to be written into the file with the rest.
    pub fn stubs_for_layouts(&mut self, lowered: &[Lowered]) -> Result<Vec<Lowered>> {
        let defined: FxHashSet<u32> = lowered
            .iter()
            .map(|l| l.findex)
            .chain(self.natives.iter().map(|n| n.findex))
            .collect();
        let mut named = std::collections::BTreeSet::new();
        for o in &self.types.table.objs {
            named.extend(o.proto.iter().map(|p| p.findex));
            named.extend(o.bindings.iter().map(|(_, f)| *f));
        }
        let mut out = Vec::new();
        for findex in named {
            if defined.contains(&findex) {
                continue;
            }
            let (class, name) = self.types.fun_names[findex as usize].clone();
            let id = self.types.class_id(&class);
            if name == "__string"
                && let Some(c) = id
            {
                // the method the compiler adds to a class with a `toString`, for the runtime's
                // printing of an object: it takes the object and gives the text's buffer
                let this = self.types.class_type(c, &[], false, None)?;
                let bytes = self.types.table.add(HlType::Bytes);
                let sig = self.types.table.add(HlType::Fun(vec![this], bytes));
                let function = FnLower::stub(self, &[this], bytes)?;
                out.push(Lowered {
                    name: format!("{class}.__string"),
                    findex,
                    sig,
                    function,
                    ctor_of: None,
                });
                continue;
            }
            let field = id
                .and_then(|c| self.types.declared_field(c, &name))
                .ok_or_else(|| format!("{class}.{name} is in a method table but is no field"))?;
            out.push(self.lower_stub(field)?);
        }
        Ok(out)
    }
}
