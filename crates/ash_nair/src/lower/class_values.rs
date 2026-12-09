//! The part of the start-up function that makes the runtime's values for classes and enums, as
//! genhl's does, so a program can ask a class for its name, test a value against a class, and
//! read an enum's constructors that take no arguments.
//!
//! The std's `Type` class does the work: `init` makes the table of types, `initClass` and
//! `initEnum` make a value and put it in the type's global, and `register` names it.

use air::v2::ir::*;
use ash_tast::format::*;

use super::{FnLower, Result};
use crate::hl::{HlType, TypeIx};

/// The classes genhl gives no class value: array implementations other than `ArrayDyn`, which
/// share the one of `Array`, and the two that stand for core types.
fn has_no_class_value(name: &str) -> bool {
    matches!(
        name,
        "hl.types.ArrayBytes_Int"
            | "hl.types.ArrayBytes_Float"
            | "hl.types.ArrayObj"
            | "hl.types.ArrayBytes_hl_F32"
            | "hl.types.ArrayBytes_hl_UI16"
            | "hl.CoreType"
            | "hl.CoreEnum"
    )
}

impl<'m, 'a> FnLower<'m, 'a> {
    /// A call of the static function `name` of the std class `class`, with `args` converted to its
    /// parameters.
    fn call_static(&mut self, class: &str, name: &str, args: &[ValueId]) -> Result<ValueId> {
        let id = self
            .m
            .types
            .class_id(class)
            .ok_or_else(|| format!("the program has no {class} class"))?;
        let field = self
            .m
            .types
            .declared_field(id, name)
            .ok_or_else(|| format!("{class}.{name} is not in the program"))?;
        let rec = self.tast.fields()[field as usize];
        let sig = self.m.types.to_type(rec.ty.get())?;
        let HlType::Fun(params, ret) = self.m.types.table.types[sig].clone() else {
            return Err(format!("{class}.{name} is not a function"));
        };
        let fun = self.class_function(class, name)?;
        let mut converted = Vec::new();
        for (a, p) in args.iter().zip(&params) {
            converted.push(self.coerce(*a, *p)?);
        }
        let dst = self.value(ret);
        self.emit(Instr::Call {
            dst,
            fun,
            args: converted,
        });
        Ok(dst)
    }

    /// The runtime type `ty` as a value.
    fn type_const(&mut self, ty: TypeIx) -> ValueId {
        let of = self.ty_of(HlType::Type);
        let dst = self.value(of);
        self.emit(Instr::TypeConst {
            dst,
            ty: TypeRef(ty as u32),
        });
        dst
    }

    /// `text` as a byte string.
    fn bytes_const(&mut self, text: &str) -> ValueId {
        let bytes = self.ty_of(HlType::Bytes);
        let idx = self.m.string_index(text);
        let dst = self.value(bytes);
        self.emit(Instr::String { dst, idx });
        dst
    }

    /// `object.name = value`, where `name` is a field of the object's type.
    fn set_named_field(
        &mut self,
        object: ValueId,
        ty: TypeIx,
        name: &str,
        value: ValueId,
    ) -> Result<()> {
        let slot = self
            .m
            .types
            .slot_in(ty, name)
            .ok_or_else(|| format!("{name} is not a field of the class value"))?;
        let value = self.coerce(value, slot.ty)?;
        self.emit(Instr::FieldSet {
            obj: object,
            obj_ty: TypeRef(slot.owner as u32),
            field: slot.index as usize,
            src: value,
        });
        Ok(())
    }

    /// `Type.init()`: makes the table of types, and says whether this was the first start-up.
    pub(super) fn init_type_table(&mut self) -> Result<ValueId> {
        self.call_static("Type", "init", &[])
    }

    /// The class value of `c` and its registration, as genhl's start-up function makes them.
    pub(super) fn init_class_value(&mut self, c: u32) -> Result<()> {
        let name = self.m.types.class_name(c).to_owned();
        if self.m.types.is_extern_class(c) || has_no_class_value(&name) {
            return Ok(());
        }
        let path = match name.as_str() {
            "hl.types.ArrayBase" => "Array",
            "hl.Class" => "Class",
            other => other,
        }
        .to_owned();
        let (global, ct) = self.m.types.class_global(c, false)?;
        let of = if name == "hl.types.ArrayBase" {
            self.m
                .types
                .class_id("hl.types.ArrayAccess")
                .ok_or("the program has no hl.types.ArrayAccess")?
        } else {
            c
        };
        let t = self.m.types.class_type(of, &[], false, None)?;
        // a class whose type is bound to another class's global is registered by hand
        let bound_elsewhere = match self.m.types.table.types[t] {
            HlType::Obj(o) | HlType::Struct(o) => self.m.types.table.objs[o]
                .global
                .is_some_and(|g| g != global),
            _ => false,
        };
        let value = if bound_elsewhere {
            let value = self.value(ct);
            self.emit(Instr::New { dst: value });
            self.emit(Instr::SetGlobal {
                global: global as usize,
                src: value,
            });
            let rt = self.type_const(t);
            self.set_named_field(value, ct, "__type__", rt)?;
            let text = self.string_object(&path)?;
            self.set_named_field(value, ct, "__name__", text)?;
            let bytes = self.bytes_const(&path);
            self.call_static("Type", "register", &[bytes, value])?;
            value
        } else {
            let rct = self.type_const(ct);
            let rt = self.type_const(t);
            let bytes = self.bytes_const(&path);
            self.call_static("Type", "initClass", &[rct, rt, bytes])?
        };
        if self.m.types.is_interface_class(c) {
            let implementors = self.m.types.implementors(c);
            let int = self.ty_of(HlType::I32);
            let type_ty = self.ty_of(HlType::Type);
            let array_ty = self.ty_of(HlType::Array);
            let count = self.int_const(implementors.len() as i32);
            let of = self.type_const(type_ty);
            let alloc = self.std_native("alloc_array", &[type_ty, int], array_ty);
            let list = self.value(array_ty);
            self.emit(Instr::Call {
                dst: list,
                fun: alloc,
                args: vec![of, count],
            });
            for (i, implementor) in implementors.iter().enumerate() {
                let it = self.m.types.class_type(*implementor, &[], false, None)?;
                let rt = self.type_const(it);
                let at = self.int_const(i as i32);
                self.emit(Instr::MemSet {
                    kind: MemAccess::Array,
                    base: list,
                    index: at,
                    src: rt,
                });
            }
            self.set_named_field(value, ct, "__implementedBy__", list)?;
            // an interface has no statics, so its global holds the value as its own type
            let held = self.value(ct);
            self.emit(Instr::Cast {
                kind: CastKind::SafeCast,
                dst: held,
                src: value,
            });
            self.emit(Instr::SetGlobal {
                global: global as usize,
                src: held,
            });
        }
        let meta = self.tast.classes()[c as usize].meta_root.get();
        if meta != NONE
            && let Some(object) = self.expr(meta)?
        {
            let dynamic = self.ty_of(HlType::Dyn);
            let object = self.coerce(object, dynamic)?;
            self.set_named_field(value, ct, "__meta__", object)?;
        }
        Ok(())
    }

    /// The enum value of `e` and its registration, and the global of each constructor that takes
    /// no arguments, which holds the one value of it.
    pub(super) fn init_enum_value(&mut self, e: u32) -> Result<()> {
        let t = self.m.types.enum_type(e, None)?;
        let class = self.m.types.enum_class(e)?;
        let rec = self.tast.enums()[e as usize];
        let name = self.tast.string(rec.name.get()).to_owned();
        let ret = self.type_const(class);
        let rt = self.type_const(t);
        let value = self.call_static("Type", "initEnum", &[ret, rt])?;
        let slot = self
            .m
            .types
            .slot_in(class, "__evalues__")
            .ok_or("the enum value has no __evalues__")?;
        let values = self.value(slot.ty);
        self.emit(Instr::FieldGet {
            dst: values,
            obj: value,
            obj_ty: TypeRef(slot.owner as u32),
            field: slot.index as usize,
        });
        let HlType::Enum(en) = self.m.types.table.types[t] else {
            return Err("an enum whose type is no enum".into());
        };
        let ctors = self.m.types.table.enums[en].fields.clone();
        let dynamic = self.ty_of(HlType::Dyn);
        for (index, (ctor, params)) in ctors.iter().enumerate() {
            if !params.is_empty() {
                continue;
            }
            let global = self.m.types.global_named(&format!("{name}:{ctor}"), t);
            let at = self.int_const(index as i32);
            let raw = self.value(dynamic);
            self.emit(Instr::MemGet {
                kind: MemAccess::Array,
                dst: raw,
                base: values,
                index: at,
            });
            let one = self.value(t);
            self.emit(Instr::Cast {
                kind: CastKind::SafeCast,
                dst: one,
                src: raw,
            });
            self.emit(Instr::SetGlobal {
                global: global as usize,
                src: one,
            });
        }
        let meta = rec.meta_root.get();
        if meta != NONE
            && let Some(object) = self.expr(meta)?
        {
            let object = self.coerce(object, dynamic)?;
            self.set_named_field(value, class, "__meta__", object)?;
        }
        Ok(())
    }

    /// The value of `Int`, `Float`, `Bool` or `Dynamic` used as a type.
    pub(super) fn init_core_value(&mut self, name: &str) -> Result<()> {
        let is_bool = name == "Bool";
        let holder = self
            .m
            .types
            .class_id(if is_bool {
                "hl.CoreEnum"
            } else {
                "hl.CoreType"
            })
            .ok_or("the program has no class for a core type")?;
        let ty = self.m.types.class_type(holder, &[], false, None)?;
        let global = self.m.types.global_named(&format!("${name}"), ty);
        let value = self.value(ty);
        self.emit(Instr::New { dst: value });
        let of = match name {
            "Int" => HlType::I32,
            "Float" => HlType::F64,
            "Bool" => HlType::Bool,
            _ => HlType::Dyn,
        };
        let of = self.ty_of(of);
        let rt = self.type_const(of);
        self.set_named_field(value, ty, "__type__", rt)?;
        let text = self.string_object(name)?;
        self.set_named_field(
            value,
            ty,
            if is_bool { "__ename__" } else { "__name__" },
            text,
        )?;
        self.emit(Instr::SetGlobal {
            global: global as usize,
            src: value,
        });
        let bytes = self.bytes_const(name);
        self.call_static("Type", "register", &[bytes, value])?;
        Ok(())
    }
}
