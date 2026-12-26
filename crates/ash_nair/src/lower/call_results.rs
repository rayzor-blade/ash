//! The conversion of a call's result to the type the program gives the call.
//!
//! genhl trusts the typing of one kind of call: a method of an object, not `dynamic`, that the
//! program declares to return a type parameter. The compiler has already checked the value
//! against the type argument, so the result is moved to its type as it is, and a pair of types
//! that are both pointers needs no run-time check. Any other call result is checked.

use air::v2::ir::*;
use ash_tast::format::*;

use super::{FnLower, Result};
use crate::hl::{HlType, TypeIx};

impl<'m, 'a> FnLower<'m, 'a> {
    /// Whether `callee` names a method of an object whose declared type returns a type
    /// parameter, with `Null<T>` taken as `T`. A parameter constrained to a structure does not
    /// count: its values are converted to the structure at run time.
    fn returns_type_parameter(&mut self, callee: &NodeRec) -> Result<bool> {
        if callee.kind != node_kind::FIELD || callee.a.get() != field_access::INSTANCE {
            return Ok(false);
        }
        let field = callee.b.get();
        if field == NONE {
            return Ok(false);
        }
        let flags = self.tast.fields()[field as usize].flags.get();
        if flags & field_flag::METHOD == 0 || flags & field_flag::DYNAMIC != 0 {
            return Ok(false);
        }
        let declared = self.tast.fields()[field as usize].ty.get();
        let fun = self.tast.types()[declared as usize];
        if fun.kind != type_kind::FUN {
            return Ok(false);
        }
        let mut ret = fun.def.get();
        loop {
            let t = self.tast.types()[ret as usize];
            let null = t.kind == type_kind::ABSTRACT
                && t.args_count.get() == 1
                && self
                    .tast
                    .opt_string(self.tast.abstracts()[t.def.get() as usize].name)
                    == Some("Null");
            if !null {
                break;
            }
            ret = self.tast.type_args(t.args_first, t.args_count)[0].get();
        }
        let t = self.tast.types()[ret as usize];
        if t.kind != type_kind::CLASS {
            return Ok(false);
        }
        let class = self.tast.classes()[t.def.get() as usize];
        if class.flags.get() & class_flag::TYPE_PARAM == 0 {
            return Ok(false);
        }
        let constraints: Vec<u32> = self
            .tast
            .type_args(class.interfaces_first, class.interfaces_count)
            .iter()
            .map(|c| c.get())
            .collect();
        for c in constraints {
            let ty = self.m.types.to_type(c)?;
            if matches!(self.m.types.table.types[ty], HlType::Virtual(_)) {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// The result of a call of `callee`, as the type the program gives the call.
    pub(super) fn coerce_result(
        &mut self,
        callee: &NodeRec,
        v: ValueId,
        to: TypeIx,
    ) -> Result<ValueId> {
        if self.returns_type_parameter(callee)? {
            self.coerce_trusted(v, to)
        } else {
            self.coerce_forced(v, to)
        }
    }

    /// `v` as `to`, as genhl's `unsafe_cast_to` has it: the pairs that need a conversion get
    /// one, and any other pair of pointer types is moved with no check.
    fn coerce_trusted(&mut self, v: ValueId, to: TypeIx) -> Result<ValueId> {
        let from = self.val_ty(v);
        let table = &self.m.types.table;
        let (a, b) = (table.types[from].clone(), table.types[to].clone());
        let arrays = self.m.types.is_array_impl(from) && self.m.types.is_array_impl(to);
        let converted = matches!(a, HlType::Fun(..))
            || (matches!(a, HlType::Dyn) && self.m.types.is_array_impl(to))
            || (matches!(b, HlType::Virtual(_)) && matches!(a, HlType::Dyn | HlType::Obj(_)))
            || (matches!(a, HlType::Virtual(_)) && matches!(b, HlType::Obj(_) | HlType::Virtual(_)))
            || arrays;
        if from == to || converted || !is_pointer(&a) || !is_pointer(&b) {
            return self.coerce_forced(v, to);
        }
        let dst = self.value(to);
        self.emit(Instr::Cast {
            kind: CastKind::UnsafeCast,
            dst,
            src: v,
        });
        Ok(dst)
    }
}

/// genhl's `is_dynamic`: the types whose values are pointers to a run-time type.
fn is_pointer(t: &HlType) -> bool {
    matches!(
        t,
        HlType::Dyn
            | HlType::Fun(..)
            | HlType::Obj(_)
            | HlType::Array
            | HlType::Virtual(_)
            | HlType::DynObj
            | HlType::Null(_)
            | HlType::Enum(_)
    )
}
