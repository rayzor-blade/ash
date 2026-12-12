//! The runtime's values for types: a class, an enum or a core type used as a value, and the
//! intrinsics that ask what type a value has.
//!
//! A class value is the object in the class's global, which the start-up function puts there.

use air::v2::ir::*;
use ash_tast::format::*;

use super::{FnLower, Result};
use crate::hl::HlType;

/// The global that holds the table of every registered type.
const TYPES_GLOBAL: &str = "__types__";

impl<'m, 'a> FnLower<'m, 'a> {
    /// A class, an enum, or `Int`, `Float`, `Bool`, `Dynamic`, `Class` or `Enum` used as a value:
    /// the object that sits in the type's global.
    pub(super) fn type_value(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        self.type_value_of(n.flags, n.a.get()).map(Some)
    }

    /// The value of the class, enum or abstract that has `index` in the table `kind` names.
    pub(super) fn type_value_of(&mut self, kind: u8, index: u32) -> Result<ValueId> {
        let (global, ty) = if kind == module_kind::CLASS {
            self.m.types.class_global(index, true)?
        } else if kind == module_kind::ENUM {
            let t = self.m.types.enum_type(index, None)?;
            let class = self.m.types.enum_class(index)?;
            let HlType::Enum(e) = self.m.types.table.types[t] else {
                return Err("an enum whose type is no enum".into());
            };
            let global = self.m.types.table.enums[e]
                .global
                .ok_or("an enum with no class global")?;
            (global, class)
        } else if kind == module_kind::ABSTRACT {
            let rec = self.tast.abstracts()[index as usize];
            let name = self.tast.string(rec.name.get());
            match name {
                "Class" | "Enum" => {
                    let base = self
                        .m
                        .types
                        .class_id(if name == "Class" {
                            "hl.Class"
                        } else {
                            "hl.Enum"
                        })
                        .ok_or_else(|| format!("the program has no class for {name}"))?;
                    self.m.types.class_global(base, true)?
                }
                "Int" | "Float" | "Bool" | "Dynamic" => {
                    let name = format!("${name}");
                    let base = self
                        .m
                        .types
                        .class_id("hl.BaseType")
                        .ok_or("the program has no hl.BaseType")?;
                    let ty = self.m.types.class_type(base, &[], false, None)?;
                    (self.m.types.global_named(&name, ty), ty)
                }
                other => return Err(format!("{other} used as a value is not lowered yet")),
            }
        } else {
            return Err(format!("a type of kind {kind} used as a value"));
        };
        let dst = self.value(ty);
        self.emit(Instr::GetGlobal {
            dst,
            global: global as usize,
        });
        Ok(dst)
    }

    /// `Std.downcast(value, Class)`, which the typed program has as a call of a field it does not
    /// name: genhl's `type_safe_cast` of the value against the class, then the value as an
    /// instance of that class when it is one, and null when it is not. `None` when the callee
    /// is anything else.
    pub(super) fn std_downcast(
        &mut self,
        n: &NodeRec,
        ids: &[u32],
        callee: &NodeRec,
    ) -> Result<Option<Option<ValueId>>> {
        if ids.len() != 3 || self.tast.string(callee.b.get()) != "downcast" {
            return Ok(None);
        }
        let owner = *self.tast.node(self.kid(callee, 0));
        let target = *self.tast.node(ids[2]);
        let is_class =
            |t: &NodeRec| t.kind == node_kind::TYPE_EXPR && t.flags == module_kind::CLASS;
        if !is_class(&owner)
            || !is_class(&target)
            || self.m.types.class_name(owner.a.get()) != "Std"
        {
            return Ok(None);
        }
        let want = self.node_ty(n)?;
        let Some(value) = self.expr(ids[1])? else {
            return Ok(Some(None));
        };
        let dynamic = self.ty_of(HlType::Dyn);
        let value = self.coerce(value, dynamic)?;
        let class = self.type_value_of(module_kind::CLASS, target.a.get())?;
        let base = self
            .m
            .types
            .class_id("hl.BaseType")
            .ok_or("the program has no hl.BaseType")?;
        let base = self.m.types.class_type(base, &[], false, None)?;
        let boolean = self.ty_of(HlType::Bool);
        let fun = self.std_native("type_safe_cast", &[base, dynamic], boolean);
        let holds = self.value(boolean);
        self.emit(Instr::Call {
            dst: holds,
            fun,
            args: vec![class, value],
        });
        let out = self.temp(want);
        let (yes, no, join) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CondJump {
            cond: CondKind::True,
            a: holds,
            b: None,
            if_true: yes,
            if_false: no,
        });
        self.seal(yes);
        self.seal(no);
        self.cur = Some(yes);
        let cast = self.value(want);
        self.emit(Instr::Cast {
            kind: CastKind::UnsafeCast,
            dst: cast,
            src: value,
        });
        self.write_var(out, yes, cast);
        self.jump(join);
        self.cur = Some(no);
        let none = self.value(want);
        self.emit(Instr::Null { dst: none });
        self.write_var(out, no, none);
        self.jump(join);
        self.seal(join);
        self.cur = Some(join);
        self.read_var(out, join).map(|v| Some(Some(v)))
    }

    /// The intrinsics that deal in types: `$allTypes`, `$ttype`, `$tdyntype`, `$tkind`,
    /// `$enumIndex` and `$rethrow`. `None` when `name` is not one of them.
    pub(super) fn type_intrinsic(
        &mut self,
        name: &str,
        args: &[u32],
        ty: u32,
    ) -> Result<Option<Option<ValueId>>> {
        Ok(Some(match (name, args) {
            ("$allTypes", []) => {
                let want = self.m.types.to_type(ty)?;
                let global = self.m.types.global_named(TYPES_GLOBAL, want);
                let dst = self.value(want);
                self.emit(Instr::GetGlobal {
                    dst,
                    global: global as usize,
                });
                Some(dst)
            }
            ("$allTypes", [v]) => {
                let Some(v) = self.expr(*v)? else {
                    return Ok(Some(None));
                };
                let held = self.val_ty(v);
                let global = self.m.types.global_named(TYPES_GLOBAL, held);
                self.emit(Instr::SetGlobal {
                    global: global as usize,
                    src: v,
                });
                Some(v)
            }
            ("$ttype", [v]) => {
                let of = *self.tast.node(*v);
                let held = self.node_ty(&of)?;
                let ty = self.ty_of(HlType::Type);
                let dst = self.value(ty);
                self.emit(Instr::TypeConst {
                    dst,
                    ty: TypeRef(held as u32),
                });
                Some(dst)
            }
            ("$tdyntype", [v]) => {
                let Some(v) = self.expr(*v)? else {
                    return Ok(Some(None));
                };
                let dynamic = self.ty_of(HlType::Dyn);
                let v = self.coerce(v, dynamic)?;
                let ty = self.ty_of(HlType::Type);
                let dst = self.value(ty);
                self.emit(Instr::GetType { dst, src: v });
                Some(dst)
            }
            ("$tkind", [v]) => {
                let Some(v) = self.expr(*v)? else {
                    return Ok(Some(None));
                };
                let ty = self.ty_of(HlType::Type);
                let v = self.coerce(v, ty)?;
                let int = self.ty_of(HlType::I32);
                let dst = self.value(int);
                self.emit(Instr::GetTID { dst, src: v });
                Some(dst)
            }
            ("$enumIndex", [v]) => {
                let Some(v) = self.expr(*v)? else {
                    return Ok(Some(None));
                };
                self.emit(Instr::NullCheck { value: v });
                let int = self.ty_of(HlType::I32);
                let dst = self.value(int);
                self.emit(Instr::EnumIndex { dst, value: v });
                Some(dst)
            }
            ("$rethrow", [v]) => {
                let Some(v) = self.expr(*v)? else {
                    return Ok(Some(None));
                };
                let dynamic = self.ty_of(HlType::Dyn);
                let exc = self.coerce(v, dynamic)?;
                self.terminate(Terminator::Rethrow { exc });
                None
            }
            _ => return Ok(None),
        }))
    }
}
