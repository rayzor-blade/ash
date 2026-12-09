//! Enums and `switch`.
//!
//! A constructor with arguments makes a new value. One without is the one value in its global,
//! which the start-up function fills (see `class_values`), so comparing two is comparing
//! references. The compiler turns a `switch` on an enum into one on its index, and a `switch` on
//! small integers is a jump table, as in genhl; any other is a chain of comparisons, with
//! strings compared by the runtime.

use air::v2::ir::*;
use ash_tast::format::*;

use super::{FnLower, Result, Var};
use crate::hl::{HlType, TypeIx};

/// What a `switch` arm's values are, when every one is a small integer constant.
fn dense_values(tast: ash_tast::Tast, cases: &[(Vec<u32>, u32)]) -> Option<Vec<Vec<usize>>> {
    let mut out = Vec::new();
    for (values, _) in cases {
        let mut ints = Vec::new();
        for v in values {
            let n = tast.node(*v);
            if n.kind != node_kind::CONST || n.flags != const_kind::INT {
                return None;
            }
            let at = n.a.get() as i32;
            if !(0..=255).contains(&at) {
                return None;
            }
            ints.push(at as usize);
        }
        out.push(ints);
    }
    (!cases.is_empty()).then_some(out)
}

impl<'m, 'a> FnLower<'m, 'a> {
    /// The enum type of a constructor, the constructor's index in it, and its parameter types.
    fn enum_ctor(&mut self, ctor: u32) -> Result<(TypeIx, usize, Vec<TypeIx>)> {
        let rec = self.tast.enum_ctors()[ctor as usize];
        let ty = self.m.types.enum_type(rec.enum_id.get(), None)?;
        let HlType::Enum(e) = self.m.types.table.types[ty] else {
            return Err("an enum whose type is no enum".into());
        };
        let index = rec.index.get() as usize;
        let params = self.m.types.table.enums[e].fields[index].1.clone();
        Ok((ty, index, params))
    }

    /// `Enum.Ctor(arguments)`: a new enum value.
    pub(super) fn enum_construct(
        &mut self,
        ids: &[u32],
        callee: &NodeRec,
    ) -> Result<Option<ValueId>> {
        let (ty, index, params) = self.enum_ctor(callee.b.get())?;
        if params.len() != ids.len() - 1 {
            return Err(format!(
                "an enum constructor with {} arguments for {} parameters",
                ids.len() - 1,
                params.len()
            ));
        }
        let mut args = Vec::new();
        for (k, p) in ids[1..].iter().zip(&params) {
            let Some(v) = self.expr(*k)? else {
                return Ok(None);
            };
            args.push(self.coerce(v, *p)?);
        }
        let dst = self.value(ty);
        self.emit(Instr::MakeEnum {
            dst,
            construct: index,
            args,
        });
        Ok(Some(dst))
    }

    /// `Enum.Ctor` used as a value: the one value of a constructor with no arguments.
    pub(super) fn enum_value(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let ctor = n.b.get();
        if ctor == NONE {
            return Err("an enum constructor the file does not name".into());
        }
        let (ty, _, params) = self.enum_ctor(ctor)?;
        if !params.is_empty() {
            return Err(
                "an enum constructor with arguments used as a function is not lowered yet".into(),
            );
        }
        let rec = self.tast.enum_ctors()[ctor as usize];
        let owner = self.tast.enums()[rec.enum_id.get() as usize];
        let name = format!(
            "{}:{}",
            self.tast.string(owner.name.get()),
            self.tast.string(rec.name.get())
        );
        let global = self.m.types.global_named(&name, ty);
        let dst = self.value(ty);
        self.emit(Instr::GetGlobal {
            dst,
            global: global as usize,
        });
        Ok(Some(dst))
    }

    /// The index of an enum value's constructor.
    pub(super) fn enum_index(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let Some(v) = self.expr(self.kid(n, 0))? else {
            return Ok(None);
        };
        self.emit(Instr::NullCheck { value: v });
        let int = self.ty_of(HlType::I32);
        let dst = self.value(int);
        self.emit(Instr::EnumIndex { dst, value: v });
        Ok(Some(dst))
    }

    /// A parameter of an enum value, of the constructor the node names.
    pub(super) fn enum_parameter(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let (ty, index, params) = self.enum_ctor(n.a.get())?;
        let at = n.b.get() as usize;
        let held = *params
            .get(at)
            .ok_or("an enum parameter the constructor does not have")?;
        let Some(v) = self.expr(self.kid(n, 0))? else {
            return Ok(None);
        };
        let HlType::Enum(e) = self.m.types.table.types[ty] else {
            return Err("an enum whose type is no enum".into());
        };
        if self.m.types.table.enums[e].fields.len() == 1 {
            self.emit(Instr::NullCheck { value: v });
        }
        let raw = self.value(held);
        self.emit(Instr::EnumField {
            dst: raw,
            value: v,
            construct: index,
            field: at,
        });
        let want = self.node_ty(n)?;
        self.coerce(raw, want).map(Some)
    }

    /// `switch (subject) { case values: body ... default: body }`.
    pub(super) fn switch_expr(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let ids = self.kids(n);
        let has_default = n.flags & node_flag::HAS_DEFAULT != 0;
        let (arms, default) = if has_default {
            (&ids[1..ids.len() - 1], ids.last().copied())
        } else {
            (&ids[1..], None)
        };
        // the body of `default` is the one child of its node
        let default = default.map(|d| {
            let node = *self.tast.node(d);
            self.kid(&node, 0)
        });
        let ty = self.node_ty(n)?;
        let result = (!self.is_void(ty)).then(|| self.temp(ty));
        // each case: the nodes of its values, and its body
        let mut cases: Vec<(Vec<u32>, u32)> = Vec::new();
        for arm in arms {
            let c = *self.tast.node(*arm);
            let kids = self.kids(&c);
            let count = c.a.get() as usize;
            cases.push((kids[..count].to_vec(), kids[count]));
        }
        let join = self.new_block();
        let default_block = self.new_block();
        let case_blocks: Vec<BlockId> = cases.iter().map(|_| self.new_block()).collect();
        let Some(subject) = self.expr(ids[0])? else {
            return Ok(None);
        };
        match dense_values(self.tast, &cases) {
            Some(values) => {
                let int = self.ty_of(HlType::I32);
                let value = self.coerce(subject, int)?;
                let max = values.iter().flatten().copied().max().unwrap_or(0);
                let mut targets = vec![default_block; max + 1];
                for (ints, block) in values.iter().zip(&case_blocks) {
                    for i in ints {
                        targets[*i] = *block;
                    }
                }
                self.terminate(Terminator::Switch {
                    value,
                    targets,
                    default: default_block,
                });
            }
            None => {
                for ((values, _), block) in cases.iter().zip(&case_blocks) {
                    for v in values {
                        if self.cur.is_none() {
                            break;
                        }
                        let next = self.new_block();
                        self.branch_if_equal(subject, *v, *block, next)?;
                        self.seal(next);
                        self.cur = Some(next);
                    }
                }
                self.jump(default_block);
            }
        }
        for block in case_blocks.iter().chain([&default_block]) {
            self.seal(*block);
        }
        for ((_, body), block) in cases.iter().zip(&case_blocks) {
            self.arm(*block, Some(*body), result, ty, join)?;
        }
        self.arm(default_block, default, result, ty, join)?;
        self.seal(join);
        self.cur = (!self.preds[join.idx()].is_empty()).then_some(join);
        match (result, self.cur) {
            (Some(r), Some(join)) => self.read_var(r, join).map(Some),
            _ => Ok(None),
        }
    }

    /// One arm of a `switch`: its body in `block`, the value kept, and a jump to `join`. A
    /// missing default gives the default value of the result type.
    fn arm(
        &mut self,
        block: BlockId,
        body: Option<u32>,
        result: Option<Var>,
        ty: TypeIx,
        join: BlockId,
    ) -> Result<()> {
        if self.preds[block.idx()].is_empty() {
            return Ok(());
        }
        self.cur = Some(block);
        let value = match body {
            Some(body) => self.expr(body)?,
            None if result.is_some() => Some(self.default_value(ty)?),
            None => None,
        };
        if let (Some(r), Some(v), Some(cur)) = (result, value, self.cur) {
            let v = self.coerce(v, ty)?;
            self.write_var(r, cur, v);
        }
        self.jump(join);
        Ok(())
    }

    /// Goes to `yes` when the subject equals the value the node `case` gives, else to `no`.
    fn branch_if_equal(
        &mut self,
        subject: ValueId,
        case: u32,
        yes: BlockId,
        no: BlockId,
    ) -> Result<()> {
        let node = *self.tast.node(case);
        let held = self.val_ty(subject);
        if node.kind == node_kind::CONST && node.flags == const_kind::STRING && self.is_string(held)
        {
            let text = self.tast.string(node.a.get()).to_owned();
            return self.branch_if_string(subject, &text, yes, no);
        }
        let Some(v) = self.expr(case)? else {
            return Ok(());
        };
        let v = self.coerce(v, held)?;
        self.terminate(Terminator::CondJump {
            cond: CondKind::Eq,
            a: subject,
            b: Some(v),
            if_true: yes,
            if_false: no,
        });
        Ok(())
    }

    /// Goes to `yes` when the `String` `subject` is `text`: not null, of the same length, and
    /// with the same characters, as genhl compares them.
    fn branch_if_string(
        &mut self,
        subject: ValueId,
        text: &str,
        yes: BlockId,
        no: BlockId,
    ) -> Result<()> {
        let held = self.val_ty(subject);
        let (Some(bytes_at), Some(length_at)) = (
            self.m.types.slot_in(held, "bytes"),
            self.m.types.slot_in(held, "length"),
        ) else {
            return Err("a String with no bytes and length".into());
        };
        let (same_length, compare) = (self.new_block(), self.new_block());
        self.terminate(Terminator::CondJump {
            cond: CondKind::Null,
            a: subject,
            b: None,
            if_true: no,
            if_false: same_length,
        });
        self.seal(same_length);
        self.cur = Some(same_length);
        let length = self.load_field(subject, length_at);
        let units = self.int_const(text.encode_utf16().count() as i32);
        self.terminate(Terminator::CondJump {
            cond: CondKind::Eq,
            a: length,
            b: Some(units),
            if_true: compare,
            if_false: no,
        });
        self.seal(compare);
        self.cur = Some(compare);
        let bytes = self.load_field(subject, bytes_at);
        let int = self.ty_of(HlType::I32);
        let bytes_ty = self.ty_of(HlType::Bytes);
        let idx = self.m.string_index(text);
        let other = self.value(bytes_ty);
        self.emit(Instr::String { dst: other, idx });
        let fun = self.std_native("string_compare", &[bytes_ty, bytes_ty, int], int);
        let order = self.value(int);
        self.emit(Instr::Call {
            dst: order,
            fun,
            args: vec![bytes, other, length],
        });
        let zero = self.int_const(0);
        self.terminate(Terminator::CondJump {
            cond: CondKind::Eq,
            a: order,
            b: Some(zero),
            if_true: yes,
            if_false: no,
        });
        Ok(())
    }
}
