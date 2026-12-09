//! The compiler's own operations, which the std writes as `$name(arguments)`: reading and writing
//! a byte buffer, and how wide its elements are. genhl turns each into one or two opcodes; the
//! element type is the type argument of the `hl.BytesAccess<T>` the buffer is typed as.

use air::v2::ir::*;
use ash_tast::format::*;

use super::{FnLower, Result};
use crate::hl::{HlType, TypeIx};

/// What `$bget<name>` and `$bset<name>` read and write: the access, and the type the value has in
/// a register. The position is a byte offset, not an element index.
fn raw_access(name: &str) -> Option<(MemAccess, HlType)> {
    Some(match name {
        "ui8" => (MemAccess::I8, HlType::I32),
        "ui16" => (MemAccess::I16, HlType::I32),
        "i32" => (MemAccess::Mem, HlType::I32),
        "i64" => (MemAccess::Mem, HlType::I64),
        "f32" => (MemAccess::Mem, HlType::F32),
        "f64" => (MemAccess::Mem, HlType::F64),
        _ => return None,
    })
}

impl<'m, 'a> FnLower<'m, 'a> {
    /// `ty` is the type of the call.
    pub(super) fn intrinsic(
        &mut self,
        name: &str,
        args: &[u32],
        ty: u32,
    ) -> Result<Option<ValueId>> {
        match (name, args) {
            ("$ref", [local]) => {
                let n = *self.tast.node(*local);
                if n.kind != node_kind::LOCAL {
                    return Err("$ref of something that is not a local variable".into());
                }
                let var = n.a.get();
                self.ensure_var(var)?;
                let cell = self.cell_for(var);
                let want = self.m.types.to_type(ty)?;
                let dst = self.value(want);
                self.emit(Instr::CellRef { dst, cell });
                Ok(Some(dst))
            }
            ("$unref", [r]) => {
                let Some(src) = self.expr(*r)? else {
                    return Ok(None);
                };
                let want = self.m.types.to_type(ty)?;
                let dst = self.value(want);
                self.emit(Instr::Unref { dst, src });
                Ok(Some(dst))
            }
            ("$setref", [r, value]) => {
                let Some(held) = self.expr(*r)? else {
                    return Ok(None);
                };
                let HlType::Ref(inner) = self.m.types.table.types[self.val_ty(held)] else {
                    return Err("$setref of something that is not a reference".into());
                };
                let Some(value) = self.expr(*value)? else {
                    return Ok(None);
                };
                let value = self.coerce(value, inner)?;
                self.emit(Instr::SetRef { r: held, value });
                Ok(Some(value))
            }
            ("$new", [_]) => {
                let want = self.m.types.to_type(ty)?;
                if !matches!(self.m.types.table.types[want], HlType::Obj(_)) {
                    return Err("$new of something that is not an object".into());
                }
                let dst = self.value(want);
                self.emit(Instr::New { dst });
                Ok(Some(dst))
            }
            (n, [b, pos]) if n.starts_with("$bget") && raw_access(&n[5..]).is_some() => {
                let (kind, held) = raw_access(&n[5..]).unwrap();
                let Some(buffer) = self.expr(*b)? else {
                    return Ok(None);
                };
                let Some(pos) = self.expr(*pos)? else {
                    return Ok(None);
                };
                let int = self.ty_of(HlType::I32);
                let pos = self.coerce(pos, int)?;
                let held = self.ty_of(held);
                let dst = self.value(held);
                self.emit(Instr::MemGet {
                    kind,
                    dst,
                    base: buffer,
                    index: pos,
                });
                Ok(Some(dst))
            }
            (n, [b, pos, value]) if n.starts_with("$bset") && raw_access(&n[5..]).is_some() => {
                let (kind, held) = raw_access(&n[5..]).unwrap();
                let Some(buffer) = self.expr(*b)? else {
                    return Ok(None);
                };
                let Some(pos) = self.expr(*pos)? else {
                    return Ok(None);
                };
                let Some(value) = self.expr(*value)? else {
                    return Ok(None);
                };
                let int = self.ty_of(HlType::I32);
                let pos = self.coerce(pos, int)?;
                let held = self.ty_of(held);
                let value = self.coerce(value, held)?;
                self.emit(Instr::MemSet {
                    kind,
                    base: buffer,
                    index: pos,
                    src: value,
                });
                Ok(Some(value))
            }
            ("$asize", [a]) => {
                let Some(array) = self.expr(*a)? else {
                    return Ok(None);
                };
                let int = self.ty_of(HlType::I32);
                let dst = self.value(int);
                self.emit(Instr::ArraySize { dst, array });
                Ok(Some(dst))
            }
            ("$aget", [a, pos]) => {
                let elem = self.native_element(self.tast.node(*a).ty.get())?;
                let Some(array) = self.expr(*a)? else {
                    return Ok(None);
                };
                let Some(pos) = self.expr(*pos)? else {
                    return Ok(None);
                };
                let int = self.ty_of(HlType::I32);
                let pos = self.coerce(pos, int)?;
                let dst = self.value(elem);
                self.emit(Instr::MemGet {
                    kind: MemAccess::Array,
                    dst,
                    base: array,
                    index: pos,
                });
                let want = self.m.types.to_type(ty)?;
                self.coerce(dst, want).map(Some)
            }
            ("$aset", [a, pos, value]) => {
                let elem = self.native_element(self.tast.node(*a).ty.get())?;
                let Some(array) = self.expr(*a)? else {
                    return Ok(None);
                };
                let Some(pos) = self.expr(*pos)? else {
                    return Ok(None);
                };
                let Some(value) = self.expr(*value)? else {
                    return Ok(None);
                };
                let int = self.ty_of(HlType::I32);
                let pos = self.coerce(pos, int)?;
                let value = self.coerce(value, elem)?;
                self.emit(Instr::MemSet {
                    kind: MemAccess::Array,
                    base: array,
                    index: pos,
                    src: value,
                });
                Ok(Some(value))
            }
            ("$aalloc", [size]) => {
                let elem = self.native_element(ty)?;
                let Some(size) = self.expr(*size)? else {
                    return Ok(None);
                };
                let int = self.ty_of(HlType::I32);
                let size = self.coerce(size, int)?;
                // the runtime's `alloc_array(type, size)` makes the array of that element type
                let type_ty = self.ty_of(HlType::Type);
                let array_ty = self.ty_of(HlType::Array);
                let of = self.value(type_ty);
                self.emit(Instr::TypeConst {
                    dst: of,
                    ty: TypeRef(elem as u32),
                });
                let fun = self.std_native("alloc_array", &[type_ty, int], array_ty);
                let dst = self.value(array_ty);
                self.emit(Instr::Call {
                    dst,
                    fun,
                    args: vec![of, size],
                });
                Ok(Some(dst))
            }
            ("$bytes_nullvalue", [b]) => {
                let (elem, _) = self.byte_element(*b)?;
                // zero, in a register of the element's own type
                let dst = self.value(elem);
                match self.m.types.table.types[elem] {
                    HlType::F32 | HlType::F64 => {
                        let idx = self.m.float_index(0.0);
                        self.emit(Instr::Float { dst, idx });
                    }
                    _ => {
                        let idx = self.m.int_index(0);
                        self.emit(Instr::Int { dst, idx });
                    }
                }
                Ok(Some(dst))
            }
            ("$bytes_sizebits", [b]) => {
                let (_, bits) = self.byte_element(*b)?;
                Ok(Some(self.int_const(bits)))
            }
            ("$bget", [b, pos]) => {
                let (elem, bits) = self.byte_element(*b)?;
                let (kind, held) = self.byte_access(elem, bits);
                let Some(buffer) = self.expr(*b)? else {
                    return Ok(None);
                };
                let Some(pos) = self.expr(*pos)? else {
                    return Ok(None);
                };
                let at = self.byte_offset(pos, bits)?;
                let dst = self.value(held);
                self.emit(Instr::MemGet {
                    kind,
                    dst,
                    base: buffer,
                    index: at,
                });
                Ok(Some(dst))
            }
            ("$bset", [b, pos, value]) => {
                let (elem, bits) = self.byte_element(*b)?;
                let (kind, held) = self.byte_access(elem, bits);
                let Some(buffer) = self.expr(*b)? else {
                    return Ok(None);
                };
                let Some(pos) = self.expr(*pos)? else {
                    return Ok(None);
                };
                let Some(value) = self.expr(*value)? else {
                    return Ok(None);
                };
                let value = self.coerce(value, held)?;
                let at = self.byte_offset(pos, bits)?;
                self.emit(Instr::MemSet {
                    kind,
                    base: buffer,
                    index: at,
                    src: value,
                });
                Ok(Some(value))
            }
            ("$int", [e]) => self.truncate_to_int(*e),
            _ => match self.type_intrinsic(name, args, ty)? {
                Some(done) => Ok(done),
                None => Err(format!(
                    "the intrinsic {name} with {} arguments is not lowered yet",
                    args.len()
                )),
            },
        }
    }

    /// `$int(e)`, which is `Std.int`: a float cut to an integer. When `e` is a division of two
    /// integers it is an integer division, as in genhl, and unsigned when both operands are.
    fn truncate_to_int(&mut self, e: u32) -> Result<Option<ValueId>> {
        let int = self.ty_of(HlType::I32);
        let n = *self.tast.node(e);
        if n.kind == node_kind::BINOP && BINOPS[n.a.get() as usize] == "OpDiv" {
            let ids = self.kids(&n);
            if self.is_integer(ids[0])? && self.is_integer(ids[1])? {
                let op = if self.is_unsigned(ids[0]) && self.is_unsigned(ids[1]) {
                    BinOp::UDiv
                } else {
                    BinOp::SDiv
                };
                let Some(a) = self.expr(ids[0])? else {
                    return Ok(None);
                };
                let Some(b) = self.expr(ids[1])? else {
                    return Ok(None);
                };
                let (a, b) = (self.coerce(a, int)?, self.coerce(b, int)?);
                let dst = self.value(int);
                self.emit(Instr::BinOp { op, dst, a, b });
                return Ok(Some(dst));
            }
        }
        let Some(v) = self.expr(e)? else {
            return Ok(None);
        };
        match self.m.types.table.types[self.val_ty(v)] {
            HlType::I32 => Ok(Some(v)),
            HlType::F64 => self.coerce(v, int).map(Some),
            ref other => Err(format!("$int of {other:?} is not lowered yet")),
        }
    }

    /// Whether the node is of an integer type, as genhl's `is_int` takes it.
    fn is_integer(&mut self, id: u32) -> Result<bool> {
        let n = *self.tast.node(id);
        let ty = self.node_ty(&n)?;
        Ok(matches!(
            self.m.types.table.types[ty],
            HlType::UI8 | HlType::UI16 | HlType::I32 | HlType::I64
        ))
    }

    /// genhl's `unsigned_op` for one operand: an integer constant, or a `UInt`.
    pub(super) fn is_unsigned(&self, id: u32) -> bool {
        let n = *self.tast.node(id);
        if n.kind == node_kind::CONST && n.flags == const_kind::INT {
            return true;
        }
        if n.ty.get() == NONE {
            return false;
        }
        let t = self.tast.types()[n.ty.get() as usize];
        t.kind == type_kind::ABSTRACT
            && self
                .tast
                .opt_string(self.tast.abstracts()[t.def.get() as usize].name)
                == Some("UInt")
    }

    /// The element type of the `hl.NativeArray<T>` that type `ty` is.
    fn native_element(&mut self, ty: u32) -> Result<TypeIx> {
        let t = self.tast.types()[ty as usize];
        let is_native = t.kind == type_kind::ABSTRACT
            && self
                .tast
                .opt_string(self.tast.abstracts()[t.def.get() as usize].name)
                == Some("hl.NativeArray");
        let arg = self.tast.type_args(t.args_first, t.args_count).first().copied();
        let (true, Some(arg)) = (is_native, arg) else {
            return Err("a native array intrinsic on something that is not an hl.NativeArray".into());
        };
        self.m.types.to_type(arg.get())
    }

    /// A function of the runtime's `std` library, which the interpreter and the engines provide:
    /// declared once, and called by its function index.
    pub(super) fn std_native(&mut self, name: &str, params: &[TypeIx], ret: TypeIx) -> usize {
        let fun = self.m.types.fun_id("std", name) as usize;
        self.m.called.insert(fun as u32);
        let sig = self.m.types.table.add(HlType::Fun(params.to_vec(), ret));
        let import = air::v2::module::NativeImport::new(
            fun,
            "std".to_owned(),
            name.to_owned(),
            params.iter().map(|p| TypeRef(*p as u32)).collect(),
            TypeRef(ret as u32),
        );
        let _ = self.f.natives.declare(import);
        self.m.add_native("std".to_owned(), name.to_owned(), sig, fun as u32);
        fun
    }

    /// How an element of `elem`, `1 << bits` bytes wide, is read and written, and the type of the
    /// register that holds it: a byte or a 16-bit element is held as an integer.
    fn byte_access(&mut self, elem: TypeIx, bits: i32) -> (MemAccess, TypeIx) {
        match bits {
            0 => (MemAccess::I8, self.ty_of(HlType::I32)),
            1 => (MemAccess::I16, self.ty_of(HlType::I32)),
            _ => (MemAccess::Mem, elem),
        }
    }

    /// The element type of the `hl.BytesAccess<T>` that `buffer` is typed as, and log2 of its
    /// size in bytes.
    fn byte_element(&mut self, buffer: u32) -> Result<(TypeIx, i32)> {
        let n = *self.tast.node(buffer);
        let t = self.tast.types()[n.ty.get() as usize];
        let is_access = t.kind == type_kind::ABSTRACT
            && self
                .tast
                .opt_string(self.tast.abstracts()[t.def.get() as usize].name)
                == Some("hl.BytesAccess");
        let arg = self.tast.type_args(t.args_first, t.args_count).first().copied();
        let (true, Some(arg)) = (is_access, arg) else {
            let what = match t.kind {
                type_kind::ABSTRACT => format!(
                    "abstract {:?}",
                    self.tast
                        .opt_string(self.tast.abstracts()[t.def.get() as usize].name)
                ),
                type_kind::CLASS => format!(
                    "class {:?}",
                    self.tast.opt_string(self.tast.classes()[t.def.get() as usize].name)
                ),
                other => format!("type kind {other}"),
            };
            return Err(format!(
                "a byte intrinsic on {what}, which is not an hl.BytesAccess"
            ));
        };
        let elem = self.m.types.to_type(arg.get())?;
        match self.m.types.table.types[elem] {
            HlType::UI8 => Ok((elem, 0)),
            HlType::UI16 => Ok((elem, 1)),
            HlType::I32 | HlType::F32 => Ok((elem, 2)),
            HlType::F64 | HlType::I64 => Ok((elem, 3)),
            ref other => Err(format!("a byte buffer of {other:?} is not lowered yet")),
        }
    }

    /// `pos << bits`: the byte offset of element `pos`.
    fn byte_offset(&mut self, pos: ValueId, bits: i32) -> Result<ValueId> {
        let i32_ty = self.ty_of(HlType::I32);
        let pos = self.coerce(pos, i32_ty)?;
        let by = self.int_const(bits);
        let at = self.value(i32_ty);
        self.emit(Instr::BinOp {
            op: BinOp::Shl,
            dst: at,
            a: pos,
            b: by,
        });
        Ok(at)
    }

    /// `throw value`: the value as a Dynamic, then the end of the block.
    pub(super) fn throw(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let Some(v) = self.expr(self.kid(n, 0))? else {
            return Ok(None);
        };
        let dynamic = self.ty_of(HlType::Dyn);
        let exc = self.coerce(v, dynamic)?;
        // throwing a variable that a catch bound raises that exception again
        let thrown = *self.tast.node(self.kid(n, 0));
        if thrown.kind == node_kind::LOCAL && self.caught.contains(&thrown.a.get()) {
            self.terminate(Terminator::Rethrow { exc });
        } else {
            self.terminate(Terminator::Throw { exc });
        }
        Ok(None)
    }
}
