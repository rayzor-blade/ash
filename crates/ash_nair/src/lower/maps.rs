//! `get` of a string map whose values are `Int`.
//!
//! The call answers `Null<Int>`. The runtime reads the integer out of the map's own box, and the
//! answer is built again from a branch: a box in the arm that found a value, null in the other.
//! That is the shape the AIR pass that carries a nullable integer unboxed reads, so a caller that
//! only tests the answer for null or reads it as an integer never makes the box.

use air::v2::ir::*;
use ash_tast::format::*;

use super::{FnLower, Result};
use crate::hl::HlType;

impl<'m, 'a> FnLower<'m, 'a> {
    /// `map.get(key)` where `target` is `haxe.ds.StringMap.get` and the program gives the call
    /// the type `Null<Int>`. `None` for any other call.
    pub(super) fn string_map_get_int(
        &mut self,
        callee: &NodeRec,
        target: u32,
        obj: ValueId,
        ids: &[u32],
    ) -> Result<Option<Option<ValueId>>> {
        let owner = self.tast.fields()[target as usize].owner.get();
        if self.m.types.class_name(owner) != "haxe.ds.StringMap"
            || self.m.types.field_name(target) != "get"
        {
            return Ok(None);
        }
        let called = self.node_ty(callee)?;
        let HlType::Fun(_, ret) = self.m.types.table.types[called].clone() else {
            return Ok(None);
        };
        let HlType::Null(inner) = self.m.types.table.types[ret].clone() else {
            return Ok(None);
        };
        if self.m.types.table.types[inner] != HlType::I32 {
            return Ok(None);
        }
        let Some((args, _)) = self.call_args(target, Some(obj), ids)? else {
            return Ok(Some(None));
        };
        let key = args[1];
        let map = self.val_ty(obj);
        let text = self.val_ty(key);
        let (Some(table), Some(bytes)) = (
            self.m.types.slot_in(map, "h"),
            self.m.types.slot_in(text, "bytes"),
        ) else {
            return Ok(None);
        };

        let result = self.temp(ret);
        let (probe, hit, miss, join) = (
            self.new_block(),
            self.new_block(),
            self.new_block(),
            self.new_block(),
        );
        // an absent key is a null answer; a null map fails as the call would
        self.emit(Instr::NullCheck { value: obj });
        self.terminate(Terminator::CondJump {
            cond: CondKind::Null,
            a: key,
            b: None,
            if_true: miss,
            if_false: probe,
        });
        self.seal(probe);
        self.cur = Some(probe);
        let h = self.load_field(obj, table);
        let buffer = self.load_field(key, bytes);
        let int = self.ty_of(HlType::I32);
        let boolean = self.ty_of(HlType::Bool);
        let ref_ty = self.ty_of(HlType::Ref(int));
        let cell = self.new_cell(int);
        let at = self.value(ref_ty);
        self.emit(Instr::CellRef { dst: at, cell });
        let fun = self.std_native("hbget_i32", &[table.ty, bytes.ty, ref_ty], boolean);
        let found = self.value(boolean);
        self.emit(Instr::Call {
            dst: found,
            fun,
            args: vec![h, buffer, at],
        });
        self.terminate(Terminator::CondJump {
            cond: CondKind::True,
            a: found,
            b: None,
            if_true: hit,
            if_false: miss,
        });
        self.seal(hit);
        self.seal(miss);

        self.cur = Some(hit);
        let n = self.value(int);
        self.emit(Instr::CellGet { dst: n, cell });
        let boxed = self.value(ret);
        self.emit(Instr::Cast {
            kind: CastKind::ToDyn,
            dst: boxed,
            src: n,
        });
        self.write_var(result, hit, boxed);
        self.jump(join);

        self.cur = Some(miss);
        let none = self.value(ret);
        self.emit(Instr::Null { dst: none });
        self.write_var(result, miss, none);
        self.jump(join);

        self.seal(join);
        self.cur = Some(join);
        self.read_var(result, join).map(|v| Some(Some(v)))
    }
}
