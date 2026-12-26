//! A closure used at another function type.
//!
//! A generic function takes its function arguments with the type parameters erased, so a closure
//! over `String` meets a parameter over `Dynamic`. As genhl does, the closure is bound to a
//! wrapper that takes the arguments of the type wanted, converts each to the type the closure
//! takes, calls it, and converts the result.

use air::v2::ir::*;

use super::{FnLower, Result};
use crate::hl::TypeIx;

impl<'m, 'a> FnLower<'m, 'a> {
    /// `v`, a closure, as a closure of the function type `to`: null stays null, and anything else
    /// is bound to the wrapper for the pair of types.
    pub(super) fn convert_function(&mut self, v: ValueId, to: TypeIx) -> Result<ValueId> {
        let from = self.val_ty(v);
        let fun = self.m.wrapper_function(from, to) as usize;
        let held = self.temp(to);
        let (bound, none, join) = (self.new_block(), self.new_block(), self.new_block());
        self.terminate(Terminator::CondJump {
            cond: CondKind::NotNull,
            a: v,
            b: None,
            if_true: bound,
            if_false: none,
        });
        self.seal(bound);
        self.seal(none);
        self.cur = Some(none);
        let null = self.value(to);
        self.emit(Instr::Null { dst: null });
        self.write_var(held, none, null);
        self.jump(join);
        self.cur = Some(bound);
        let dst = self.value(to);
        self.emit(Instr::InstanceClosure { dst, fun, obj: v });
        self.write_var(held, bound, dst);
        self.jump(join);
        self.seal(join);
        self.cur = Some(join);
        self.read_var(held, join)
    }

    /// The wrapper's body. Its first parameter is the closure of type `from`, which takes `inner`
    /// and gives `inner_ret`; the others are `outer`, and it gives `outer_ret`.
    pub(super) fn wrapper(
        m: &'m mut super::Module<'a>,
        from: TypeIx,
        inner: &[TypeIx],
        inner_ret: TypeIx,
        outer: &[TypeIx],
        outer_ret: TypeIx,
    ) -> Result<Function> {
        let mut params = vec![from];
        params.extend(outer.iter().copied());
        let mut s = FnLower::bare_with(m, &params, outer_ret);
        let mut values = Vec::new();
        for (at, ty) in params.iter().enumerate() {
            let v = s.f.new_value(TypeRef(*ty as u32), at as u32);
            s.emit(Instr::Param {
                dst: v,
                reg: at as u32,
            });
            values.push(v);
        }
        let fun = values[0];
        let mut args = Vec::new();
        for (v, ty) in values[1..].iter().zip(inner) {
            args.push(s.coerce_forced(*v, *ty)?);
        }
        let result = s.value(inner_ret);
        s.emit(Instr::CallClosure {
            dst: result,
            fun,
            args,
        });
        let value = if s.is_void(outer_ret) {
            s.void_value()
        } else {
            s.coerce(result, outer_ret)?
        };
        s.terminate(Terminator::Ret { value });
        s.finish()
    }
}
