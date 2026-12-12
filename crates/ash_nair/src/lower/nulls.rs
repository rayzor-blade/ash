//! `null`: the constant, `==` and `!=` against it, and the nullable numbers and booleans that
//! a comparison or a condition meets.

use air::v2::ir::*;
use ash_tast::format::*;

use super::{FnLower, Result};
use crate::hl::HlType;

impl<'m, 'a> FnLower<'m, 'a> {
    /// The constant `null`, of the type the typed program gives it.
    pub(super) fn null_value(&mut self, n: &NodeRec) -> Result<ValueId> {
        let ty = self.node_ty(n)?;
        if !self.m.types.table.is_nullable(ty) {
            return Err(format!("null as {:?}", self.m.types.table.types[ty]));
        }
        let dst = self.value(ty);
        self.emit(Instr::Null { dst });
        Ok(dst)
    }

    /// For `x == null`, `null == x` and the `!=` forms, the node of `x`.
    pub(super) fn null_operand(&self, n: &NodeRec) -> Option<u32> {
        let [a, b] = self.kids(n)[..] else {
            return None;
        };
        if self.is_null_literal(b) {
            Some(a)
        } else if self.is_null_literal(a) {
            Some(b)
        } else {
            None
        }
    }

    fn is_null_literal(&self, mut id: u32) -> bool {
        loop {
            let n = *self.tast.node(id);
            match n.kind {
                node_kind::PARENTHESIS => id = self.kid(&n, 0),
                node_kind::CONST => return n.flags == const_kind::NULL,
                _ => return false,
            }
        }
    }

    /// Branches to `yes` when `operand` is null (`is_null`) or when it is not, otherwise to `no`.
    pub(super) fn null_test(
        &mut self,
        operand: u32,
        is_null: bool,
        yes: BlockId,
        no: BlockId,
    ) -> Result<()> {
        let Some(v) = self.expr(operand)? else {
            return Ok(());
        };
        let ty = self.val_ty(v);
        if !self.m.types.table.is_nullable(ty) {
            return Err(format!(
                "{:?} is compared with null",
                self.m.types.table.types[ty]
            ));
        }
        self.terminate(Terminator::CondJump {
            cond: if is_null {
                CondKind::Null
            } else {
                CondKind::NotNull
            },
            a: v,
            b: None,
            if_true: yes,
            if_false: no,
        });
        Ok(())
    }

    /// `v` as the plain type a `Null<T>` wraps: a safe cast, as genhl reads a nullable that a
    /// condition or an arithmetic operand meets. Any other value is as it was.
    pub(super) fn unboxed(&mut self, v: ValueId) -> Result<ValueId> {
        match self.m.types.table.types[self.val_ty(v)] {
            HlType::Null(inner) => self.coerce(v, inner),
            _ => Ok(v),
        }
    }

    /// Both operands of a comparison at one type, as genhl's `common_type` has it. `==` between
    /// a nullable and the type it wraps boxes the plain side into the nullable, so a null differs
    /// from every value. Any other pair is unboxed and compared as a float if either side is.
    pub(super) fn compare_operands(
        &mut self,
        eq: bool,
        a: ValueId,
        b: ValueId,
    ) -> Result<(ValueId, ValueId)> {
        let (ta, tb) = (self.val_ty(a), self.val_ty(b));
        if ta == tb {
            return Ok((a, b));
        }
        if eq {
            match (&self.m.types.table.types[ta], &self.m.types.table.types[tb]) {
                (HlType::Null(inner), _) if *inner == tb => {
                    return Ok((a, self.coerce(b, ta)?));
                }
                (_, HlType::Null(inner)) if *inner == ta => {
                    return Ok((self.coerce(a, tb)?, b));
                }
                _ => {}
            }
        }
        let (a, b) = (self.unboxed(a)?, self.unboxed(b)?);
        let (ta, tb) = (self.val_ty(a), self.val_ty(b));
        if ta == tb {
            return Ok((a, b));
        }
        let float = self.ty_of(HlType::F64);
        Ok((self.coerce(a, float)?, self.coerce(b, float)?))
    }
}
