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
        let index = n.a.get();
        let (global, ty) = if n.flags == module_kind::CLASS {
            self.m.types.class_global(index, true)?
        } else if n.flags == module_kind::ENUM {
            let t = self.m.types.enum_type(index, None)?;
            let class = self.m.types.enum_class(index)?;
            let HlType::Enum(e) = self.m.types.table.types[t] else {
                return Err("an enum whose type is no enum".into());
            };
            let global = self.m.types.table.enums[e]
                .global
                .ok_or("an enum with no class global")?;
            (global, class)
        } else if n.flags == module_kind::ABSTRACT {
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
            return Err(format!("a type of kind {} used as a value", n.flags));
        };
        let dst = self.value(ty);
        self.emit(Instr::GetGlobal {
            dst,
            global: global as usize,
        });
        Ok(Some(dst))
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
