//! `try` and `catch`.
//!
//! The body of a `try` runs in a trap region: the block before it ends in a `Trap` that names
//! the handler block and the cell the exception goes in, and the body ends with an `EndTrap`.
//! Every block of the region says so in its `handler`. A local that the body assigns lives in
//! memory, since the handler can run from any point of the body, and `return`, `break` and
//! `continue` close the regions they leave.
//!
//! The handler reads the exception and tries each `catch` in turn. A catch of `Dynamic` takes
//! it; any other asks the type's class value, `hl.BaseType.check`. With no catch left, the
//! exception is raised again.

use air::v2::FxHashSet;
use air::v2::ir::*;
use ash_tast::Tast;
use ash_tast::format::*;

use super::{FnLower, Result, Var};
use crate::hl::HlType;

/// An open trap region: where its exceptions go, and the cell they are written to.
#[derive(Clone, Copy)]
pub(super) struct TrapRegion {
    pub handler: BlockId,
    pub cell: CellId,
}

/// The local `node` names, through parentheses.
pub(super) fn local_of(tast: Tast, mut node: u32) -> Option<Var> {
    loop {
        let n = *tast.node(node);
        match n.kind {
            node_kind::PARENTHESIS | node_kind::META => node = tast.kid_ids(&n).next()?,
            node_kind::LOCAL => return Some(n.a.get()),
            _ => return None,
        }
    }
}

/// The locals that `node` assigns, or steps with `++` and `--`.
pub(super) fn assigned_in(tast: Tast, node: u32, out: &mut FxHashSet<Var>) {
    let n = *tast.node(node);
    let kids: Vec<u32> = tast.kid_ids(&n).collect();
    let target = match n.kind {
        node_kind::BINOP if matches!(BINOPS[n.a.get() as usize], "OpAssign" | "OpAssignOp") => {
            kids.first().copied()
        }
        node_kind::UNOP if matches!(UNOPS[n.a.get() as usize], "OpIncrement" | "OpDecrement") => {
            kids.first().copied()
        }
        _ => None,
    };
    if let Some(v) = target.and_then(|t| local_of(tast, t)) {
        out.insert(v);
    }
    for k in kids {
        assigned_in(tast, k, out);
    }
}

/// The locals that the body of some `try` under `node` assigns: they live in memory.
pub(super) fn trap_written(tast: Tast, node: u32, out: &mut FxHashSet<Var>) {
    let n = *tast.node(node);
    let kids: Vec<u32> = tast.kid_ids(&n).collect();
    if n.kind == node_kind::TRY
        && let Some(body) = kids.first()
    {
        assigned_in(tast, *body, out);
    }
    for k in kids {
        trap_written(tast, k, out);
    }
}

impl<'m, 'a> FnLower<'m, 'a> {
    /// The cell an exception is written to.
    fn exception_cell(&mut self) -> CellId {
        let dynamic = self.ty_of(HlType::Dyn);
        let id = self.new_cell(dynamic);
        self.f.cells[id.idx()].reason = PinReason::TrapExc;
        id
    }

    /// Closes the trap regions above the first `keep`, from the innermost, for a jump that leaves
    /// them. Each `EndTrap` ends its block, so there is a block for each region after the first.
    pub(super) fn leave_regions(&mut self, keep: usize) {
        let open: Vec<TrapRegion> = self.traps[keep..].to_vec();
        for (i, region) in open.iter().rev().enumerate() {
            self.emit(Instr::EndTrap {
                cell: region.cell,
                flag: false,
            });
            if i + 1 < open.len() {
                let enclosing = open[open.len() - 2 - i];
                let next = self.new_block();
                self.f.blocks[next.idx()].handler = Some(enclosing.handler);
                self.jump(next);
                self.seal(next);
                self.cur = Some(next);
            }
        }
    }

    /// `try body catch (v:T) handler ...`.
    pub(super) fn try_expr(&mut self, n: &NodeRec) -> Result<Option<ValueId>> {
        let ids = self.kids(n);
        let ty = self.node_ty(n)?;
        let result = (!self.is_void(ty)).then(|| self.temp(ty));
        let dynamic = self.ty_of(HlType::Dyn);
        // made outside the region; the body is put in it below
        let (handler, body, join) = (self.new_block(), self.new_block(), self.new_block());
        let cell = self.exception_cell();
        self.terminate(Terminator::Trap {
            exc_cell: cell,
            handler,
            normal: body,
        });
        self.traps.push(TrapRegion { handler, cell });
        self.f.blocks[body.idx()].handler = Some(handler);
        self.seal(body);
        self.cur = Some(body);
        let value = self.expr(ids[0])?;
        if let (Some(r), Some(v), Some(cur)) = (result, value, self.cur) {
            let v = self.coerce(v, ty)?;
            self.write_var(r, cur, v);
        }
        if self.cur.is_some() {
            self.emit(Instr::EndTrap { cell, flag: true });
            self.jump(join);
        }
        self.traps.pop();

        self.seal(handler);
        self.cur = Some(handler);
        let exc = self.value(dynamic);
        self.emit(Instr::CellGet { dst: exc, cell });
        for catch in &ids[1..] {
            let Some(here) = self.cur else { break };
            let catch = *self.tast.node(*catch);
            let local = catch.a.get();
            let body = self.kid(&catch, 0);
            let local_ty = self.tast.locals()[local as usize].ty.get();
            let var_ty = self.m.types.to_type(local_ty)?;
            self.var_ty.insert(local, var_ty);
            self.caught.insert(local);
            let any = self.m.types.table.types[var_ty] == HlType::Dyn;
            // where the next catch starts: the block of a value that this one did not match
            let mut unmatched = None;
            if any {
                self.write_var(local, here, exc);
            } else {
                let (kind, index) = self
                    .m
                    .types
                    .type_decl(local_ty)
                    .ok_or("a catch of a type that is not a class, an enum or an abstract")?;
                let class = self.type_value_of(kind, index)?;
                let test = self.call_known_method(class, "hl.BaseType", "check", &[exc])?;
                let (yes, no) = (self.new_block(), self.new_block());
                self.terminate(Terminator::CondJump {
                    cond: CondKind::True,
                    a: test,
                    b: None,
                    if_true: yes,
                    if_false: no,
                });
                self.seal(yes);
                self.seal(no);
                unmatched = Some(no);
                self.cur = Some(yes);
                let held = self.value(var_ty);
                self.emit(Instr::Cast {
                    kind: CastKind::UnsafeCast,
                    dst: held,
                    src: exc,
                });
                self.write_var(local, yes, held);
            }
            let value = self.expr(body)?;
            if let (Some(r), Some(v), Some(cur)) = (result, value, self.cur) {
                let v = self.coerce(v, ty)?;
                self.write_var(r, cur, v);
            }
            self.jump(join);
            self.cur = unmatched;
        }
        if self.cur.is_some() {
            self.terminate(Terminator::Rethrow { exc });
        }
        self.seal(join);
        self.cur = (!self.preds[join.idx()].is_empty()).then_some(join);
        match (result, self.cur) {
            (Some(r), Some(join)) => self.read_var(r, join).map(Some),
            _ => Ok(None),
        }
    }
}
