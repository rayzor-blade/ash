//! `get` and `set` of a string map or an int map whose values are `Int`.
//!
//! `get` answers `Null<Int>`. The runtime reads the integer out of the map, and the answer is
//! built again from a branch: a box in the arm that found a value, null in the other. That is
//! the shape the AIR pass that carries a nullable integer unboxed reads, so a caller that only
//! tests the answer for null or reads it as an integer never makes the box.
//!
//! `set` passes the integer itself, which the runtime keeps unboxed, so no box is made on the
//! way in.

use air::v2::ir::*;
use ash_tast::format::*;

use super::{FnLower, Result};
use crate::hl::HlType;

/// `ASH_NAIR_UNTYPED_MAPS=1` lowers every map call as a call of the class, with boxes. Safe to run
/// with.
pub(super) fn typed_maps() -> bool {
    static OFF: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    !*OFF.get_or_init(|| std::env::var_os("ASH_NAIR_UNTYPED_MAPS").is_some())
}

/// How a map class hands its key to the runtime.
#[derive(Clone, Copy, PartialEq)]
enum Keys {
    /// The `bytes` of a `String`, which must not be null.
    Text,
    /// The `Int` itself.
    Int,
}

impl Keys {
    fn of(class: &str) -> Option<Keys> {
        match class {
            "haxe.ds.StringMap" => Some(Keys::Text),
            "haxe.ds.IntMap" => Some(Keys::Int),
            _ => None,
        }
    }

    /// The runtime's typed `get` and `set`.
    fn natives(self) -> (&'static str, &'static str) {
        match self {
            Keys::Text => ("hbget_i32", "hbset_i32"),
            Keys::Int => ("higet_i32", "hiset_i32"),
        }
    }
}

impl<'m, 'a> FnLower<'m, 'a> {
    /// `map.get(key)` where `target` is `get` of a string or int map and the program gives the
    /// call the type `Null<Int>`. `None` for any other call.
    pub(super) fn map_get_int(
        &mut self,
        callee: &NodeRec,
        target: u32,
        obj: ValueId,
        ids: &[u32],
    ) -> Result<Option<Option<ValueId>>> {
        let owner = self.tast.fields()[target as usize].owner.get();
        let class = self.m.types.class_name(owner).to_string();
        let Some(keys) = Keys::of(&class) else {
            return Ok(None);
        };
        if self.m.types.field_name(target) != "get" {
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
        let Some(table) = self.m.types.slot_in(map, "h") else {
            return Ok(None);
        };
        let bytes = match keys {
            Keys::Text => match self.m.types.slot_in(text, "bytes") {
                Some(bytes) => Some(bytes),
                None => return Ok(None),
            },
            Keys::Int => None,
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
        match keys {
            Keys::Text => self.terminate(Terminator::CondJump {
                cond: CondKind::Null,
                a: key,
                b: None,
                if_true: miss,
                if_false: probe,
            }),
            Keys::Int => self.jump(probe),
        }
        self.seal(probe);
        self.cur = Some(probe);
        let h = self.load_field(obj, table);
        let int = self.ty_of(HlType::I32);
        let (buffer, buffer_ty) = match bytes {
            Some(bytes) => (self.load_field(key, bytes), bytes.ty),
            None => (key, int),
        };
        let boolean = self.ty_of(HlType::Bool);
        let ref_ty = self.ty_of(HlType::Ref(int));
        let cell = self.new_cell(int);
        let at = self.value(ref_ty);
        self.emit(Instr::CellRef { dst: at, cell });
        let fun = self.std_native(keys.natives().0, &[table.ty, buffer_ty, ref_ty], boolean);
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

    /// `map.set(key, value)` where `target` is `set` of a string or int map, the map holds `Int`
    /// and the value is an `Int` that is never null. `None` for any other call.
    pub(super) fn map_set_int(
        &mut self,
        callee: &NodeRec,
        target: u32,
        obj: ValueId,
        ids: &[u32],
    ) -> Result<Option<Option<ValueId>>> {
        let owner = self.tast.fields()[target as usize].owner.get();
        let class = self.m.types.class_name(owner).to_string();
        let Some(keys) = Keys::of(&class) else {
            return Ok(None);
        };
        if self.m.types.field_name(target) != "set" || ids.len() != 2 {
            return Ok(None);
        }
        let called = self.node_ty(callee)?;
        let HlType::Fun(params, _) = self.m.types.table.types[called].clone() else {
            return Ok(None);
        };
        // A value that may be null keeps the call, which stores the null.
        let held = *self.tast.node(ids[1]);
        let held = self.node_ty(&held)?;
        if params.len() != 2
            || self.m.types.table.types[params[1]] != HlType::I32
            || self.m.types.table.types[held] != HlType::I32
        {
            return Ok(None);
        }
        let map = self.val_ty(obj);
        let Some(table) = self.m.types.slot_in(map, "h") else {
            return Ok(None);
        };
        let bytes = match keys {
            Keys::Text => match self.m.types.slot_in(params[0], "bytes") {
                Some(bytes) => Some(bytes),
                None => return Ok(None),
            },
            Keys::Int => {
                if self.m.types.table.types[params[0]] != HlType::I32 {
                    return Ok(None);
                }
                None
            }
        };

        let Some(key) = self.expr(ids[0])? else {
            return Ok(Some(None));
        };
        let key = self.coerce(key, params[0])?;
        let Some(value) = self.expr(ids[1])? else {
            return Ok(Some(None));
        };
        let value = self.coerce(value, params[1])?;
        // a null map or key fails as the call would
        self.emit(Instr::NullCheck { value: obj });
        let h = self.load_field(obj, table);
        let (buffer, buffer_ty) = match bytes {
            Some(bytes) => {
                self.emit(Instr::NullCheck { value: key });
                (self.load_field(key, bytes), bytes.ty)
            }
            None => (key, params[0]),
        };
        let void = self.ty_of(HlType::Void);
        let fun = self.std_native(keys.natives().1, &[table.ty, buffer_ty, params[1]], void);
        let dst = self.value(void);
        self.emit(Instr::Call {
            dst,
            fun,
            args: vec![h, buffer, value],
        });
        Ok(Some(None))
    }
}
