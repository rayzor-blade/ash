//! Parameters with a default, and values passed as references.
//!
//! A parameter with a default that cannot be null is a reference: the caller passes the value's
//! address, or null to leave it out. The body starts by taking the value, or the default.

use air::v2::ir::*;

use super::{FnLower, Result};
use crate::hl::{HlType, TypeIx};

impl<'m, 'a> FnLower<'m, 'a> {
    /// Gives each parameter with a default its value in the body: what the caller passed, or
    /// the default when the caller passed null.
    pub(super) fn settle_defaults(&mut self) -> Result<()> {
        let defaults = std::mem::take(&mut self.defaults);
        for d in defaults {
            let (set, keep, join) = (self.new_block(), self.new_block(), self.new_block());
            self.terminate(Terminator::CondJump {
                cond: CondKind::Null,
                a: d.passed,
                b: None,
                if_true: set,
                if_false: keep,
            });
            self.seal(set);
            self.seal(keep);
            self.cur = Some(set);
            let Some(value) = self.expr(d.default)? else {
                return Err("a default value that does not finish".into());
            };
            let value = self.coerce(value, d.ty)?;
            let at = self.cur.ok_or("a default value that does not finish")?;
            self.write_var(d.var, at, value);
            self.jump(join);
            self.cur = Some(keep);
            // a parameter that cannot be null is the reference to its value
            let passed = if self.val_ty(d.passed) == d.ty {
                d.passed
            } else {
                let dst = self.value(d.ty);
                self.emit(Instr::Unref { dst, src: d.passed });
                dst
            };
            self.write_var(d.var, keep, passed);
            self.jump(join);
            self.seal(join);
            self.cur = Some(join);
        }
        Ok(())
    }

    /// `v` where a reference to a value of type `inner` is wanted: the value is put in memory and
    /// its address passed. A nullable `v` that is null stays null.
    pub(super) fn reference_to(
        &mut self,
        v: ValueId,
        from: TypeIx,
        inner: TypeIx,
        to: TypeIx,
        force: bool,
    ) -> Result<ValueId> {
        if !matches!(self.m.types.table.types[from], HlType::Null(_)) {
            let value = self.coerce_with(v, inner, force)?;
            return Ok(self.address_of(value, to));
        }
        let out = self.temp(to);
        let (none, some, join) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CondJump {
            cond: CondKind::Null,
            a: v,
            b: None,
            if_true: none,
            if_false: some,
        });
        self.seal(none);
        self.seal(some);
        self.cur = Some(none);
        let null = self.value(to);
        self.emit(Instr::Null { dst: null });
        self.write_var(out, none, null);
        self.jump(join);
        self.cur = Some(some);
        let value = self.coerce_with(v, inner, force)?;
        let r = self.address_of(value, to);
        let at = self.cur.ok_or("a reference made in unreachable code")?;
        self.write_var(out, at, r);
        self.jump(join);
        self.seal(join);
        self.cur = Some(join);
        self.read_var(out, join)
    }

    /// `v`, a reference, where a nullable value is wanted: null when the reference is, else what
    /// it points to.
    pub(super) fn unreference(
        &mut self,
        v: ValueId,
        inner: TypeIx,
        to: TypeIx,
        force: bool,
    ) -> Result<ValueId> {
        let out = self.temp(to);
        let (none, some, join) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CondJump {
            cond: CondKind::Null,
            a: v,
            b: None,
            if_true: none,
            if_false: some,
        });
        self.seal(none);
        self.seal(some);
        self.cur = Some(none);
        let null = self.value(to);
        self.emit(Instr::Null { dst: null });
        self.write_var(out, none, null);
        self.jump(join);
        self.cur = Some(some);
        let held = self.value(inner);
        self.emit(Instr::Unref { dst: held, src: v });
        let value = self.coerce_with(held, to, force)?;
        let at = self.cur.ok_or("a reference read in unreachable code")?;
        self.write_var(out, at, value);
        self.jump(join);
        self.seal(join);
        self.cur = Some(join);
        self.read_var(out, join)
    }

    /// The address of a fresh copy of `value`, as a reference of type `to`.
    pub(super) fn address_of(&mut self, value: ValueId, to: TypeIx) -> ValueId {
        let held = self.val_ty(value);
        let cell = self.new_cell(held);
        self.emit(Instr::CellSet { cell, src: value });
        let dst = self.value(to);
        self.emit(Instr::CellRef { dst, cell });
        dst
    }
}
