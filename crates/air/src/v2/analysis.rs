//! Analyses the optimization passes run on: natural loops with a nesting
//! forest, and the HL alias-class model derived from the typed values.

use super::facts::CallSummary;
use super::ir::*;
use crate::dominance::{DominatorTree, Edges};
use crate::v2::FxHashSet;
use std::cell::RefCell;
use std::rc::Rc;
use std::sync::OnceLock;

// ---------------------------------------------------------------------------
// CFG snapshot
// ---------------------------------------------------------------------------

/// Successors, predecessors and dominance of a function, computed once.
///
/// Successor lists are [`Function::succ_blocks`], so exceptional edges into
/// trap handlers are part of the graph: an analysis built here sees the same
/// CFG the verifier does.
pub struct CfgInfo {
    pub succs: Vec<Vec<BlockId>>,
    pub preds: Vec<Vec<BlockId>>,
    /// The dominator tree. Its `dom_frontier` is empty; see [`CfgInfo::frontiers`].
    pub dom: DominatorTree,
    frontiers: OnceLock<Vec<Vec<usize>>>,
}

thread_local! {
    static SHARED: RefCell<Option<Rc<CfgInfo>>> = const { RefCell::new(None) };
}

/// The successor and predecessor lists as the dominator tree reads them.
struct Graph<'a> {
    succs: &'a [Vec<BlockId>],
    preds: &'a [Vec<BlockId>],
}

impl Edges for Graph<'_> {
    fn block_count(&self) -> usize {
        self.succs.len()
    }
    fn successor_count(&self, b: usize) -> usize {
        self.succs[b].len()
    }
    fn successor(&self, b: usize, i: usize) -> usize {
        self.succs[b][i].idx()
    }
    fn predecessor_count(&self, b: usize) -> usize {
        self.preds[b].len()
    }
    fn predecessor(&self, b: usize, i: usize) -> usize {
        self.preds[b][i].idx()
    }
}

impl CfgInfo {
    pub fn build(f: &Function) -> Self {
        let succs = f.all_succ_blocks();
        let preds = preds_of(&succs);
        let dom = DominatorTree::build_over(
            &Graph {
                succs: &succs,
                preds: &preds,
            },
            false,
        );
        CfgInfo {
            succs,
            preds,
            dom,
            frontiers: OnceLock::new(),
        }
    }

    /// The CFG of `f`, the one this thread asked for last when `f`'s successor lists are the same.
    ///
    /// A pass that finds nothing to change leaves the graph as it found it, and the next pass
    /// needs the same one. The lists are compared in full on every call, so a pass that did change
    /// the graph gets a new one.
    pub fn shared(f: &Function) -> Rc<CfgInfo> {
        SHARED.with(|slot| {
            let mut slot = slot.borrow_mut();
            if let Some(cfg) = slot.as_ref()
                && cfg.describes(f)
            {
                return Rc::clone(cfg);
            }
            let cfg = Rc::new(CfgInfo::build(f));
            *slot = Some(Rc::clone(&cfg));
            cfg
        })
    }

    /// Lets go of the graph [`CfgInfo::shared`] holds for this thread.
    pub fn forget_shared() {
        SHARED.with(|slot| slot.borrow_mut().take());
    }

    fn describes(&self, f: &Function) -> bool {
        f.blocks.len() == self.succs.len()
            && self
                .succs
                .iter()
                .enumerate()
                .all(|(b, expected)| f.succ_blocks_are(BlockId(b as u32), expected))
    }

    /// The dominance frontier of every block, worked out on first use: only SSA construction asks
    /// for it, and most analyses read dominance alone.
    pub fn frontiers(&self) -> &[Vec<usize>] {
        self.frontiers.get_or_init(|| {
            self.dom.frontiers(&Graph {
                succs: &self.succs,
                preds: &self.preds,
            })
        })
    }

    #[inline]
    pub fn dominates(&self, a: BlockId, b: BlockId) -> bool {
        self.dom.dominates(a.idx(), b.idx())
    }

    /// Blocks in reverse postorder. Unreachable blocks do not appear.
    pub fn rpo(&self) -> Vec<BlockId> {
        self.dom.rpo.iter().map(|&b| BlockId(b as u32)).collect()
    }
}

// ---------------------------------------------------------------------------
// natural loops
// ---------------------------------------------------------------------------

/// Index into [`LoopForest::loops`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct LoopId(pub u32);

impl LoopId {
    #[inline]
    pub fn idx(self) -> usize {
        self.0 as usize
    }
}

/// A natural loop: the set of blocks that can reach a latch without leaving
/// through the header, plus the header itself.
#[derive(Debug, Clone)]
pub struct NaturalLoop {
    pub header: BlockId,
    /// Blocks with a back edge to the header, ascending.
    pub latches: Vec<BlockId>,
    /// Every block of the loop including the header, ascending.
    pub blocks: Vec<BlockId>,
    pub parent: Option<LoopId>,
    pub children: Vec<LoopId>,
    /// 0 for an outermost loop.
    pub depth: usize,
}

impl NaturalLoop {
    #[inline]
    pub fn contains(&self, b: BlockId) -> bool {
        self.blocks.binary_search(&b).is_ok()
    }
}

/// Natural loops of a function and how they nest.
///
/// A back edge is an edge `b -> h` where `h` dominates `b`; loops sharing a
/// header are merged into one. Loop `A` is a child of the smallest loop `B`
/// whose block set strictly contains `A`'s, which makes the relation a forest
/// for reducible CFGs and leaves irreducible fragments as separate roots.
pub struct LoopForest {
    pub loops: Vec<NaturalLoop>,
    pub roots: Vec<LoopId>,
    innermost: Vec<Option<LoopId>>,
}

impl LoopForest {
    pub fn analyze(f: &Function, cfg: &CfgInfo) -> Self {
        let nb = f.blocks.len();

        // Back edges grouped by header.
        let mut headers: Vec<(BlockId, Vec<BlockId>)> = Vec::new();
        for b in 0..nb {
            if cfg.dom.rpo_number[b] == usize::MAX {
                continue;
            }
            let bid = BlockId(b as u32);
            for &s in &cfg.succs[b] {
                if cfg.dominates(s, bid) {
                    match headers.iter_mut().find(|(h, _)| *h == s) {
                        Some((_, latches)) => latches.push(bid),
                        None => headers.push((s, vec![bid])),
                    }
                }
            }
        }

        let mut loops: Vec<NaturalLoop> = headers
            .into_iter()
            .map(|(header, mut latches)| {
                latches.sort_unstable();
                latches.dedup();
                // Body: backward reachability from the latches, stopping at
                // the header.
                let mut in_loop = vec![false; nb];
                in_loop[header.idx()] = true;
                let mut stack: Vec<BlockId> = latches.clone();
                while let Some(x) = stack.pop() {
                    if in_loop[x.idx()] {
                        continue;
                    }
                    in_loop[x.idx()] = true;
                    for &p in &cfg.preds[x.idx()] {
                        if !in_loop[p.idx()] {
                            stack.push(p);
                        }
                    }
                }
                let blocks: Vec<BlockId> = (0..nb)
                    .filter(|&b| in_loop[b])
                    .map(|b| BlockId(b as u32))
                    .collect();
                NaturalLoop {
                    header,
                    latches,
                    blocks,
                    parent: None,
                    children: vec![],
                    depth: 0,
                }
            })
            .collect();

        // Nesting: parent = smallest strictly-containing loop.
        let n = loops.len();
        for i in 0..n {
            let mut best: Option<usize> = None;
            for j in 0..n {
                if i == j || loops[j].blocks.len() <= loops[i].blocks.len() {
                    continue;
                }
                if !loops[i].blocks.iter().all(|&b| loops[j].contains(b)) {
                    continue;
                }
                if best.is_none_or(|k| loops[j].blocks.len() < loops[k].blocks.len()) {
                    best = Some(j);
                }
            }
            loops[i].parent = best.map(|j| LoopId(j as u32));
        }
        let mut roots: Vec<LoopId> = Vec::new();
        for i in 0..n {
            match loops[i].parent {
                Some(p) => loops[p.idx()].children.push(LoopId(i as u32)),
                None => roots.push(LoopId(i as u32)),
            }
        }
        // Depths, walking the forest from the roots.
        let mut stack: Vec<(LoopId, usize)> = roots.iter().map(|&r| (r, 0)).collect();
        while let Some((l, d)) = stack.pop() {
            loops[l.idx()].depth = d;
            for &c in &loops[l.idx()].children.clone() {
                stack.push((c, d + 1));
            }
        }

        // Innermost loop per block: the containing loop with the fewest blocks.
        let mut innermost: Vec<Option<LoopId>> = vec![None; nb];
        for (i, lp) in loops.iter().enumerate() {
            for &b in &lp.blocks {
                let cur = innermost[b.idx()];
                let better = match cur {
                    None => true,
                    Some(c) => lp.blocks.len() < loops[c.idx()].blocks.len(),
                };
                if better {
                    innermost[b.idx()] = Some(LoopId(i as u32));
                }
            }
        }

        LoopForest {
            loops,
            roots,
            innermost,
        }
    }

    #[inline]
    pub fn get(&self, l: LoopId) -> &NaturalLoop {
        &self.loops[l.idx()]
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.loops.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.loops.is_empty()
    }

    /// The innermost loop containing `b`, if any.
    #[inline]
    pub fn innermost_of(&self, b: BlockId) -> Option<LoopId> {
        self.innermost[b.idx()]
    }

    /// Nesting depth of `b`: 0 outside every loop, 1 in an outermost loop.
    pub fn depth_of(&self, b: BlockId) -> usize {
        match self.innermost_of(b) {
            Some(l) => self.get(l).depth + 1,
            None => 0,
        }
    }

    /// Loop ids ordered innermost-first (deepest, then smallest).
    pub fn innermost_first(&self) -> Vec<LoopId> {
        let mut ids: Vec<LoopId> = (0..self.loops.len() as u32).map(LoopId).collect();
        ids.sort_by_key(|&l| {
            let lp = self.get(l);
            (std::cmp::Reverse(lp.depth), lp.blocks.len())
        });
        ids
    }

    /// Blocks of the loop with at least one successor outside it.
    pub fn exiting_blocks(&self, cfg: &CfgInfo, l: LoopId) -> Vec<BlockId> {
        let lp = self.get(l);
        lp.blocks
            .iter()
            .copied()
            .filter(|b| cfg.succs[b.idx()].iter().any(|s| !lp.contains(*s)))
            .collect()
    }

    /// Predecessors of the header that lie outside the loop — the edges a
    /// preheader would absorb.
    pub fn entry_preds(&self, cfg: &CfgInfo, l: LoopId) -> Vec<BlockId> {
        let lp = self.get(l);
        cfg.preds[lp.header.idx()]
            .iter()
            .copied()
            .filter(|p| !lp.contains(*p))
            .collect()
    }
}

// ---------------------------------------------------------------------------
// alias classes
// ---------------------------------------------------------------------------

/// Disjoint classes of HL memory. Two accesses in different classes provably
/// touch different storage, so a load may be reused across a write to another
/// class.
///
/// The classes are derived from the typed IR:
///
/// * `ObjField` — one class per `(object type, field slot)` pair, which is
///   what makes field loads of different fields (or of the same slot on
///   unrelated types) independent.
/// * `ArrayData` / `ArrayLen` — a `varray`'s elements and its length are
///   separate: `ArraySize` is not invalidated by `SetArray`.
/// * `EnumParam` — one class per `(construct, field)`.
/// * `Global` — one class per global slot.
/// * `RawBytes` — everything reached through byte pointers (`GetI8`,
///   `GetI16`, `GetMem` and their setters).
/// * `DynBox` — reflective access by field name. This is the one pair that is
///   *not* disjoint: a `DynGet`/`DynSet` can resolve to an object field, so
///   `DynBox` and `ObjField` may alias each other.
/// * `Cell` — one class per pinned-register cell.
/// * `Any` — unknown storage: calls, `Setref` through a taken reference,
///   `Unref`, inline asm, region markers. Aliases everything.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AliasClass {
    ObjField { ty: TypeRef, field: usize },
    ArrayData,
    ArrayLen,
    EnumParam { construct: usize, field: usize },
    Global(usize),
    RawBytes,
    DynBox,
    Cell(CellId),
    Any,
}

impl AliasClass {
    /// True when the two classes may denote the same storage.
    pub fn may_alias(self, other: AliasClass) -> bool {
        use AliasClass::*;
        match (self, other) {
            (Any, _) | (_, Any) => true,
            (DynBox, ObjField { .. }) | (ObjField { .. }, DynBox) => true,
            (a, b) => a == b,
        }
    }
}

/// The storage an instruction reads, or `None` when it reads no memory.
pub fn read_class(ins: &Instr) -> Option<AliasClass> {
    match ins {
        Instr::FieldGet { obj_ty, field, .. } => Some(AliasClass::ObjField {
            ty: *obj_ty,
            field: *field,
        }),
        Instr::MemGet { kind, .. } => Some(match kind {
            MemAccess::Array => AliasClass::ArrayData,
            _ => AliasClass::RawBytes,
        }),
        Instr::ArraySize { .. } => Some(AliasClass::ArrayLen),
        Instr::GetGlobal { global, .. } => Some(AliasClass::Global(*global)),
        Instr::EnumField {
            construct, field, ..
        } => Some(AliasClass::EnumParam {
            construct: *construct,
            field: *field,
        }),
        Instr::EnumIndex { .. } => Some(AliasClass::Any),
        Instr::CellGet { cell, .. } => Some(AliasClass::Cell(*cell)),
        Instr::DynGet { .. } => Some(AliasClass::DynBox),
        Instr::GetType { .. }
        | Instr::GetTID { .. }
        | Instr::Unref { .. }
        | Instr::RefData { .. } => Some(AliasClass::Any),
        // A vector primitive reads its slot operands, or the array run it
        // loads from; values read nothing.
        Instr::VecOp { args, .. } => {
            if args.iter().any(|a| matches!(a, VecArg::Slot { .. })) {
                Some(AliasClass::RawBytes)
            } else if args.iter().any(|a| matches!(a, VecArg::Array { .. })) {
                Some(AliasClass::ArrayData)
            } else {
                None
            }
        }
        _ => None,
    }
}

/// The storage an instruction writes, or `None` when it writes no memory
/// observable by another instruction.
///
/// Allocations (`New`, `MakeEnum`, `EnumAlloc`, the closure builders,
/// `ToDyn`/`ToVirtual`) write only storage they just created, which nothing
/// else can hold a reference to yet, so they write `None`.
pub fn write_class(ins: &Instr) -> Option<AliasClass> {
    match ins {
        Instr::FieldSet { obj_ty, field, .. } => Some(AliasClass::ObjField {
            ty: *obj_ty,
            field: *field,
        }),
        Instr::MemSet { kind, .. } => Some(match kind {
            MemAccess::Array => AliasClass::ArrayData,
            _ => AliasClass::RawBytes,
        }),
        Instr::SetGlobal { global, .. } => Some(AliasClass::Global(*global)),
        Instr::SetEnumField {
            construct, field, ..
        } => Some(AliasClass::EnumParam {
            construct: *construct,
            field: *field,
        }),
        Instr::CellSet { cell, .. } | Instr::CellIncr { cell } | Instr::CellDecr { cell } => {
            Some(AliasClass::Cell(*cell))
        }
        Instr::DynSet { .. } => Some(AliasClass::DynBox),
        // The destination slot or array run; a value or scalar result writes
        // nothing.
        Instr::VecOp { out, .. } => match out {
            VecOut::Slot { .. } => Some(AliasClass::RawBytes),
            VecOut::Array { .. } => Some(AliasClass::ArrayData),
            VecOut::Value | VecOut::Scalar => None,
        },
        Instr::SetRef { .. }
        | Instr::Call { .. }
        | Instr::CallMethod { .. }
        | Instr::CallClosure { .. }
        | Instr::Asm { .. }
        | Instr::EndTrap { .. } => Some(AliasClass::Any),
        _ => None,
    }
}

/// What a call may write, when the function carries a summary for it: a direct call by its
/// callee, a method-table call by its receiver's type and slot.
fn summarized_call<'a>(ins: &Instr, f: &'a Function) -> Option<&'a CallSummary> {
    match ins {
        Instr::Call { fun, .. } => f.facts.call(*fun),
        Instr::CallMethod { field, args, .. } => {
            let receiver = args.first()?;
            f.facts.method(f.values[receiver.idx()].ty, *field)
        }
        _ => None,
    }
}

/// True when the instruction is a barrier for every load: it may write any
/// storage at all.
pub fn clobbers_all(ins: &Instr, f: &Function) -> bool {
    match summarized_call(ins, f) {
        Some(s) => s.writes.is_any(),
        None => ins.effect() == Effect::ClobberAll || write_class(ins) == Some(AliasClass::Any),
    }
}

/// True when `ins` may write storage that a load of `class` reads.
///
/// A summarized call is taken to leave cells alone only in the summary, never here: a cell's
/// address can be passed to the callee, and a store through it is not named by any class.
pub fn writes_may_alias(ins: &Instr, class: AliasClass, f: &Function) -> bool {
    if let Some(s) = summarized_call(ins, f) {
        return matches!(class, AliasClass::Cell(_)) || s.writes.may_alias(class);
    }
    match write_class(ins) {
        Some(w) => w.may_alias(class),
        None => false,
    }
}

/// True when `ins` may change what a load of `class` reads: it writes that storage, or writes
/// anything at all. A field the function's facts call immutable is changed by nothing.
pub fn may_clobber(ins: &Instr, class: AliasClass, f: &Function) -> bool {
    if let AliasClass::ObjField { ty, field } = class
        && f.facts.immutable_field(ty, field)
    {
        return false;
    }
    clobbers_all(ins, f) || writes_may_alias(ins, class, f)
}

/// True when the instruction produces a value that is provably not null: a
/// fresh allocation, a constant with an address, or the address of a cell.
pub fn is_non_null_result(ins: &Instr) -> bool {
    matches!(
        ins,
        Instr::New { .. }
            | Instr::MakeEnum { .. }
            | Instr::EnumAlloc { .. }
            | Instr::StaticClosure { .. }
            | Instr::InstanceClosure { .. }
            | Instr::VirtualClosure { .. }
            | Instr::String { .. }
            | Instr::Bytes { .. }
            | Instr::TypeConst { .. }
            | Instr::CellRef { .. }
    )
}

/// The heap stores of `f` that need no write barrier, as `(block,
/// instruction)` positions: a store of a `Null` constant, and a store into an
/// object allocated earlier in the same block with nothing between that
/// could collect. Such an object is still young, and the barrier only
/// records old objects' pointers to young ones.
///
/// "Could collect" is anything that may allocate or call: an `Alloc`,
/// `MayThrow` or `ClobberAll` effect, except `NullCheck`, which only leaves
/// the block; and a field store into an object not known to be fresh, since
/// a virtual's fallback is a runtime call.
pub fn barrier_free_stores(f: &Function) -> FxHashSet<(usize, usize)> {
    let nulls: FxHashSet<ValueId> = f
        .blocks
        .iter()
        .flat_map(|b| b.instrs.iter())
        .filter_map(|i| match i {
            Instr::Null { dst } => Some(*dst),
            _ => None,
        })
        .collect();
    let mut out = FxHashSet::default();
    for (b, blk) in f.blocks.iter().enumerate() {
        let mut fresh: FxHashSet<ValueId> = FxHashSet::default();
        for (k, ins) in blk.instrs.iter().enumerate() {
            let target = match ins {
                Instr::FieldSet { obj, src, .. } => Some((*obj, *src)),
                Instr::MemSet { base, src, .. } => Some((*base, *src)),
                Instr::SetEnumField { value, src, .. } => Some((*value, *src)),
                Instr::SetRef { r, value } => Some((*r, *value)),
                _ => None,
            };
            if let Some((into, src)) = target
                && (fresh.contains(&into) || nulls.contains(&src))
            {
                out.insert((b, k));
            }
            match ins {
                Instr::New { dst } | Instr::EnumAlloc { dst, .. } | Instr::MakeEnum { dst, .. } => {
                    fresh.clear();
                    fresh.insert(*dst);
                }
                Instr::Copy { dst, src } if fresh.contains(src) => {
                    fresh.insert(*dst);
                }
                Instr::FieldSet { obj, .. } if !fresh.contains(obj) => fresh.clear(),
                Instr::NullCheck { .. } => {}
                _ if matches!(
                    ins.effect(),
                    Effect::Alloc | Effect::MayThrow | Effect::ClobberAll
                ) =>
                {
                    fresh.clear()
                }
                _ => {}
            }
        }
    }
    out
}
