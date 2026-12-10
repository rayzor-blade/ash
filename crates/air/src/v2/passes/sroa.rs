//! Escape analysis and scalar replacement of aggregates.

use super::{
    Pass, PassOptions, PassStats, RegClaims, compact_values, feeds_handler_phi, handler_blocks,
    param_values, privatize, replace_all_uses,
};
use crate::v2::ModuleInfo;
use crate::v2::analysis::CfgInfo;
use crate::v2::ir::*;
use crate::v2::{FxHashMap, FxHashSet};
use anyhow::Result;
use std::collections::{BTreeMap, BTreeSet};

/// Replaces allocations that never escape with SSA values for their fields.
///
/// An allocation qualifies when its pointer is only ever used to read or write
/// its own fields. Field reads then become uses of the field's current value
/// and field writes become new definitions of it, exactly as `mem2reg` treats
/// a stack slot: each field variable gets phis at the iterated dominance
/// frontier of its definitions and a renaming walk resolves every read. The
/// allocation, its field accesses and its null checks all disappear.
///
/// **Phi webs.** A pointer phi does not escape by itself: when *every* value a
/// phi can carry is itself a qualifying allocation of the same shape, the whole
/// web — allocations, copies and phis — scalarizes together. This is the loop
/// shape `z = phi(initial, per-iteration)` that an escape-style benchmark lives
/// in. Each *root* (an allocation or an object phi) keeps private per-field
/// variables, so two objects live at once with interleaved writes stay
/// distinct; the object phi itself becomes one *stitch* phi per demanded field,
/// whose incoming on each edge is the field value of whichever root flowed in
/// on that edge. A pre-merge alias touched again after the merge would read a
/// stale variable, so it refuses the web (`alias touched after its merge`)
/// unless the alias's own definition sits strictly below the merge — the
/// fresh-per-iteration case, where the stitch has already re-read it.
///
/// **Ordering.** In HL `new C(...)` hands the fresh object straight to the
/// constructor, so *every* allocation escapes into a call until that
/// constructor has been inlined. This pass is only worth running after
/// [`inline`](super::inline).
///
/// Guarantees:
/// * **All or nothing.** A web is either removed outright or left completely
///   alone. Partial scalarization — promoting some fields while the object
///   still exists — would have to keep memory and the promoted values
///   coherent, so it is refused rather than attempted. Removing an allocation
///   is always safe for the conservative GC: it strictly reduces what has to
///   be traced.
/// * **Escape is anything but a field access.** Being stored into memory,
///   passed to any call, returned, thrown, written into a cell, address-taken,
///   cast (which boxes or re-types the pointer), branched on (pointer identity
///   is observable) or asked for its runtime type all count as escaping. A phi
///   merging the web with any value that is *not* one of its allocations — a
///   parameter, a call result, `Null` (a field read through null must trap) —
///   escapes too. `Copy` is transparent: the copies of an allocation are
///   tracked as aliases of it and classified the same way, which is what lets
///   the pass see through the copies inlining leaves behind.
/// * **SROA does not fire inside `try`/`catch`.** This is a property of the
///   pass, not a defect: lowering pins every register written inside a trap
///   region to a cell, so an allocation made there is `CellSet` into one —
///   an escape. The pass additionally refuses when any allocation, object phi
///   or use sits in a block with a [`Block::handler`], which is also what
///   keeps the removal of a `NullCheck` from ever deleting a block's
///   exceptional edge.
/// * **`EnumAlloc`/`MakeEnum` payloads scalarize through the same
///   machinery**: `MakeEnum` arguments are the payload's initial definitions,
///   `SetEnumField` defines and `EnumField` reads. `EnumIndex` escapes,
///   because folding a construct tag would need an integer constant-pool index
///   the IR has no way to mint.
/// * **A field read before any write refuses the web.** HL zero-fills a fresh
///   object; the IR has no way to name that initial value.
/// * **Register-correct.** A read replaced by the field's current value
///   lengthens that value's live range, so it is privatized first
///   ([`privatize`]); when that is impossible the web is left alone.
/// * **A 16-byte `hl.Bytes` is one field.** `alloc_bytes(16)` whose pointer
///   is only ever a whole-slot operand of a [`Instr::VecOp`] (offset zero)
///   scalarizes into vector values: the operand becomes
///   [`VecArg::Value`], a store into the slot becomes the value the
///   primitive defines. Lane reads and writes through `MemGet`/`MemSet`, a
///   non-zero offset, or any other use escape. Recognizing the allocation
///   needs [`ModuleInfo`] for the native's name and the size constant, so
///   the pass is inert on slots without one.
pub struct ScalarReplacement<'m> {
    info: Option<&'m dyn ModuleInfo>,
}

impl<'m> ScalarReplacement<'m> {
    pub fn new(info: &'m dyn ModuleInfo) -> Self {
        Self { info: Some(info) }
    }

    /// Objects and enums only.
    pub fn without_module() -> Self {
        Self { info: None }
    }
}

/// The allocation flavour, which decides what counts as a field access.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Shape {
    /// `New`: fields addressed by `(object type, slot)`, initially undefined.
    Object(TypeRef),
    /// `EnumAlloc`/`MakeEnum`: payload addressed by `(construct, slot)`.
    Enum(usize),
    /// `alloc_bytes(16)`: one field, the whole slot, as a vector value of
    /// the given `Int` type. Carries what `serialize` needs to spill it.
    Slot(SimdScratch),
}

impl Pass for ScalarReplacement<'_> {
    fn name(&self) -> &'static str {
        "sroa"
    }

    fn run(&self, f: &mut Function, _opts: &PassOptions) -> Result<PassStats> {
        let mut stats = PassStats::default();
        // Each successful plan removes at least one allocation, so the total
        // instruction count bounds the loop.
        let bound: usize = f.blocks.iter().map(|b| b.instrs.len()).sum();
        for _ in 0..bound {
            // `apply` compacts value IDs after each replacement. The slot
            // lookup holds IDs for the size and offset constants, so it must
            // describe the current function on every round.
            let slots = self.info.and_then(|info| slot_allocs(f, info));
            let Some(plan) = first_candidate(f, slots.as_ref()) else {
                break;
            };
            let fields = plan.fields;
            let allocs = plan.alloc_count;
            apply(f, plan)?;
            stats.allocs_removed += allocs;
            stats.fields_scalarized += fields;
        }
        Ok(stats)
    }
}

/// The `alloc_bytes(16)` calls of the function, as
/// `(alloc findex, size value ids that are the constant 16, scratch record)`,
/// or `None` when the function makes no such call.
struct SlotAllocs<'m> {
    info: &'m dyn ModuleInfo,
    alloc_fun: usize,
    sixteen: FxHashSet<ValueId>,
    zero: FxHashSet<ValueId>,
    /// Every `Int` constant the function defines.
    consts: FxHashMap<ValueId, i32>,
    scratch: SimdScratch,
}

impl SlotAllocs<'_> {
    /// The lane type a scalar of `ty` is when read from or written to a
    /// slot through `MemGet`/`MemSet`: only the widths the flat form can
    /// address again.
    fn lane_elem(&self, ty: TypeRef) -> Option<VecElem> {
        match (self.info.type_size(ty)?, self.info.is_float(ty)) {
            (4, true) => Some(VecElem::F32),
            (8, true) => Some(VecElem::F64),
            (4, false) => Some(VecElem::I32),
            _ => None,
        }
    }

    /// The lane a constant byte offset names for `elem`.
    fn lane_at(&self, index: ValueId, elem: VecElem) -> Option<u8> {
        let off = *self.consts.get(&index)?;
        let size = elem.bytes() as i32;
        if off < 0 || off % size != 0 || off / size >= elem.lanes() as i32 {
            return None;
        }
        Some((off / size) as u8)
    }
}

fn slot_allocs<'m>(f: &Function, info: &'m dyn ModuleInfo) -> Option<SlotAllocs<'m>> {
    let pool = |i: usize| info.int_value(i);
    let mut sixteen = FxHashSet::default();
    let mut zero = FxHashSet::default();
    let mut consts = FxHashMap::default();
    for blk in &f.blocks {
        for ins in &blk.instrs {
            if let Instr::Int { dst, idx } = ins
                && let Some(v) = f.int_at(*idx, pool)
            {
                consts.insert(*dst, v);
                match v {
                    16 => {
                        sixteen.insert(*dst);
                    }
                    0 => {
                        zero.insert(*dst);
                    }
                    _ => {}
                }
            }
        }
    }
    let mut found: Option<(usize, TypeRef, TypeRef)> = None;
    for blk in &f.blocks {
        for ins in &blk.instrs {
            let Instr::Call { dst, fun, args } = ins else {
                continue;
            };
            if args.len() != 1 || !sixteen.contains(&args[0]) {
                continue;
            }
            let Some(n) = info.native(*fun) else {
                continue;
            };
            if n.lib.strip_prefix('?').unwrap_or(&n.lib) != "std" || n.name != "alloc_bytes" {
                continue;
            }
            found = Some((*fun, f.value_ty(*dst), f.value_ty(args[0])));
            break;
        }
        if found.is_some() {
            break;
        }
    }
    let (alloc_fun, bytes_ty, int_ty) = found?;
    Some(SlotAllocs {
        info,
        alloc_fun,
        sixteen,
        zero,
        consts,
        scratch: SimdScratch {
            alloc_fun,
            bytes_ty,
            int_ty,
        },
    })
}

/// A `MemSet` into a promoted slot: where, which lane of which type, the
/// slot's value before it and the value it defines.
#[derive(Clone, Copy)]
struct LaneWrite {
    at: (usize, usize),
    elem: VecElem,
    lane: u8,
    src: ValueId,
    dst: ValueId,
}

/// What the rewrite has to do, decided before anything is mutated.
struct Plan {
    /// `(block, instruction)` positions to delete: every use *and* every
    /// allocation of the web.
    remove: Vec<(usize, usize)>,
    /// Object-carrying phis to delete, as `(block, phi dst)`.
    remove_phis: Vec<(usize, ValueId)>,
    /// `(field read, the value it becomes)`, in dominance order.
    rewrites: Vec<(ValueId, ValueId)>,
    /// Phis to create, in the order their value ids were reserved, each with
    /// the type of the field it carries.
    ///
    /// The type is recorded here rather than read back from the phi's first
    /// incoming value: a field phi's incoming can name *another* field phi, and
    /// in a nested loop that one may not have been minted yet, so looking it up
    /// during `apply` indexes past the end of the value table.
    phis: Vec<(BlockId, Phi, TypeRef)>,
    /// Distinct field slots promoted.
    fields: usize,
    /// Allocation instructions removed.
    alloc_count: usize,
    /// Lanes of every value this plan mints: 1, or 4 for a slot web.
    lanes: u16,
    /// `((block, instruction), operand index, value)`: a slot operand of a
    /// `VecOp` that becomes that value.
    vec_reads: Vec<((usize, usize), usize, ValueId)>,
    /// `((block, instruction), value)`: a `VecOp` writing a slot that now
    /// defines this value instead. Ids follow the phis' in the reserved
    /// range.
    vec_writes: Vec<((usize, usize), ValueId)>,
    /// What `serialize` needs once a slot web is gone.
    scratch: Option<SimdScratch>,
    /// `((block, instruction), lane type, lane, current value)`: a `MemGet`
    /// of the slot that becomes `VecExtract`.
    lane_reads: Vec<((usize, usize), VecElem, u8, ValueId)>,
    /// A `MemSet` into the slot that becomes `VecInsert`.
    lane_writes: Vec<LaneWrite>,
    /// The `Int 0` a slot's initial zeros are splat from: a value the plan
    /// mints and defines at the head of the entry block, so it dominates
    /// every allocation site. The splats replace the sites, as
    /// `(block, instruction, value)`.
    zero: Option<ValueId>,
    zero_splats: Vec<(usize, usize, ValueId)>,
}

fn first_candidate(f: &Function, slots: Option<&SlotAllocs>) -> Option<Plan> {
    let mut visited: FxHashSet<ValueId> = FxHashSet::default();
    let index = Index::build(f);
    for (b, blk) in f.blocks.iter().enumerate() {
        for (k, ins) in blk.instrs.iter().enumerate() {
            let shape = match ins {
                Instr::New { dst } => Shape::Object(f.value_ty(*dst)),
                Instr::EnumAlloc { construct, .. } | Instr::MakeEnum { construct, .. } => {
                    Shape::Enum(*construct)
                }
                Instr::Call { fun, args, .. } => match slots {
                    Some(s)
                        if *fun == s.alloc_fun
                            && args.len() == 1
                            && s.sixteen.contains(&args[0]) =>
                    {
                        Shape::Slot(s.scratch)
                    }
                    _ => continue,
                },
                _ => continue,
            };
            let dst = ins.dst().expect("an allocation defines a value");
            // A refused web refuses identically from each of its members.
            if !visited.insert(dst) {
                continue;
            }
            if let Some(plan) = plan_for(
                f,
                &index,
                BlockId(b as u32),
                k,
                dst,
                shape,
                slots,
                &mut visited,
            ) {
                return Some(plan);
            }
        }
    }
    None
}

/// `ASH_SROA_WHY=1` reports why each allocation was refused. A pass that fires
/// zero times is indistinguishable from one that is not running, and the
/// difference matters.
fn why(alloc: ValueId, reason: &str) {
    if std::env::var("ASH_SROA_WHY").is_ok() {
        eprintln!("[sroa] refused v{}: {}", alloc.idx(), reason);
    }
}

/// Where a value is defined.
#[derive(Clone, Copy)]
enum DefSite {
    Ins(usize, usize),
    Phi(usize, usize),
}

/// Where a value is used: a phi, an instruction, or a block's terminator.
/// Ordered as `classify` visits a function -- block by block, and in each
/// block the phis, the terminator, then the instructions.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum UseSite {
    Phi(usize, usize),
    Term(usize),
    Ins(usize, usize),
}

impl UseSite {
    fn key(self) -> (usize, u8, usize) {
        match self {
            UseSite::Phi(b, i) => (b, 0, i),
            UseSite::Term(b) => (b, 1, 0),
            UseSite::Ins(b, k) => (b, 2, k),
        }
    }
}

/// Every value's definition and uses, built once per round so that
/// classifying an allocation costs its web rather than the whole function:
/// a function with thousands of escaping allocations classified each one
/// against every instruction.
struct Index {
    defs: Vec<Option<DefSite>>,
    users: Vec<Vec<UseSite>>,
}

impl Index {
    fn build(f: &Function) -> Self {
        let n = f.values.len();
        let mut defs = vec![None; n];
        let mut users: Vec<Vec<UseSite>> = vec![Vec::new(); n];
        for (b, blk) in f.blocks.iter().enumerate() {
            for (pi, phi) in blk.phis.iter().enumerate() {
                defs[phi.dst.idx()] = Some(DefSite::Phi(b, pi));
                for &(_, v) in &phi.incoming {
                    users[v.idx()].push(UseSite::Phi(b, pi));
                }
            }
            for (k, ins) in blk.instrs.iter().enumerate() {
                if let Some(d) = ins.dst() {
                    defs[d.idx()] = Some(DefSite::Ins(b, k));
                }
                for u in ins.uses() {
                    users[u.idx()].push(UseSite::Ins(b, k));
                }
            }
            for u in blk.term.uses() {
                users[u.idx()].push(UseSite::Term(b));
            }
        }
        Index { defs, users }
    }
}

/// The web grown from one allocation: its roots, aliases and uses.
struct Web {
    /// Allocation sites as `(block, index, root, MakeEnum initial args)`.
    sites: Vec<(usize, usize, usize, Vec<ValueId>)>,
    /// Object phis as `(block, phi index, root)`.
    obj_phis: Vec<(usize, usize, usize)>,
    /// Root index for every alias.
    root_of: FxHashMap<ValueId, usize>,
    /// Defining block of each root.
    root_block: Vec<usize>,
    /// Accessor and alias-copy instructions, as `(block, index)`; removed
    /// by the rewrite.
    touch: FxHashSet<(usize, usize)>,
    /// `VecOp`s reading or writing the slot; rewritten in place.
    vec_touch: FxHashSet<(usize, usize)>,
    /// `MemGet`/`MemSet` lane accesses of the slot, as
    /// `((block, instruction), lane type, lane)`; replaced by lane
    /// instructions.
    lane_touch: FxHashMap<(usize, usize), (VecElem, u8)>,
    /// `(root, block)` of every touch, for the merge-shadow check.
    touch_at: Vec<(usize, usize)>,
    /// Blocks holding a definition of each `(root, field)` variable.
    def_blocks: BTreeMap<(usize, usize), BTreeSet<usize>>,
    /// The type each field slot carries.
    field_ty: BTreeMap<usize, TypeRef>,
}

/// Grow the alias web from `alloc`, classify every use, or `None` when any
/// part of it escapes.
fn classify(
    f: &Function,
    index: &Index,
    alloc: ValueId,
    shape: Shape,
    slots: Option<&SlotAllocs>,
) -> Option<Web> {
    let defs = |v: ValueId| index.defs[v.idx()];

    // ---- growth -------------------------------------------------------------
    // Copies connect in both directions; a phi touching the web absorbs its
    // destination and every incoming. Each value joins once, and joining
    // follows its definition and its uses.
    let mut aliases: BTreeSet<ValueId> = BTreeSet::from([alloc]);
    let mut work = vec![alloc];
    while let Some(v) = work.pop() {
        let mut joined: Vec<ValueId> = Vec::new();
        let absorb_phi = |b: usize, pi: usize, joined: &mut Vec<ValueId>| {
            let phi = &f.blocks[b].phis[pi];
            joined.push(phi.dst);
            joined.extend(phi.incoming.iter().map(|&(_, u)| u));
        };
        match defs(v) {
            Some(DefSite::Phi(b, pi)) => absorb_phi(b, pi, &mut joined),
            Some(DefSite::Ins(b, k)) => {
                if let Instr::Copy { src, .. } = f.blocks[b].instrs[k] {
                    joined.push(src);
                }
            }
            None => {}
        }
        for &site in &index.users[v.idx()] {
            match site {
                UseSite::Phi(b, pi) => absorb_phi(b, pi, &mut joined),
                UseSite::Ins(b, k) => {
                    if let Instr::Copy { dst, src } = f.blocks[b].instrs[k]
                        && src == v
                    {
                        joined.push(dst);
                    }
                }
                UseSite::Term(_) => {}
            }
        }
        for u in joined {
            if aliases.insert(u) {
                work.push(u);
            }
        }
    }

    // ---- validate definitions, collect roots ------------------------------
    let mut web = Web {
        sites: Vec::new(),
        obj_phis: Vec::new(),
        root_of: FxHashMap::default(),
        root_block: Vec::new(),
        touch: FxHashSet::default(),
        vec_touch: FxHashSet::default(),
        lane_touch: FxHashMap::default(),
        touch_at: Vec::new(),
        def_blocks: BTreeMap::new(),
        field_ty: BTreeMap::new(),
    };
    let mut root_ids: Vec<ValueId> = Vec::new();
    for &v in &aliases {
        match defs(v) {
            Some(DefSite::Ins(b, k)) => match &f.blocks[b].instrs[k] {
                Instr::New { dst } if shape == Shape::Object(f.value_ty(*dst)) => {
                    root_ids.push(v);
                    web.root_block.push(b);
                    web.sites.push((b, k, root_ids.len() - 1, Vec::new()));
                }
                Instr::EnumAlloc { construct, .. } if shape == Shape::Enum(*construct) => {
                    root_ids.push(v);
                    web.root_block.push(b);
                    web.sites.push((b, k, root_ids.len() - 1, Vec::new()));
                }
                Instr::MakeEnum {
                    construct, args, ..
                } if shape == Shape::Enum(*construct) => {
                    root_ids.push(v);
                    web.root_block.push(b);
                    web.sites.push((b, k, root_ids.len() - 1, args.clone()));
                }
                Instr::Call { fun, args, .. }
                    if matches!(shape, Shape::Slot(_))
                        && slots.is_some_and(|s| {
                            *fun == s.alloc_fun && args.len() == 1 && s.sixteen.contains(&args[0])
                        }) =>
                {
                    root_ids.push(v);
                    web.root_block.push(b);
                    web.sites.push((b, k, root_ids.len() - 1, Vec::new()));
                }
                Instr::Copy { .. } => {} // resolved to a root below
                other => {
                    let mut d = format!("{:?}", other);
                    d.truncate(100);
                    why(alloc, &format!("phi merges a non-allocation value: {d}"));
                    return None;
                }
            },
            Some(DefSite::Phi(b, pi)) => {
                root_ids.push(v);
                web.root_block.push(b);
                web.obj_phis.push((b, pi, root_ids.len() - 1));
            }
            None => {
                why(alloc, "phi merges a value with no definition (a parameter)");
                return None;
            }
        }
    }
    let root_idx: FxHashMap<ValueId, usize> =
        root_ids.iter().enumerate().map(|(i, &v)| (v, i)).collect();
    for &v in &aliases {
        // Chase copy chains to a root; SSA has no copy cycles that avoid phis.
        let mut cur = v;
        for _ in 0..aliases.len() + 1 {
            if let Some(&r) = root_idx.get(&cur) {
                web.root_of.insert(v, r);
                break;
            }
            match defs(cur) {
                Some(DefSite::Ins(b, k)) => match &f.blocks[b].instrs[k] {
                    Instr::Copy { src, .. } => cur = *src,
                    _ => unreachable!("validated above"),
                },
                _ => unreachable!("validated above"),
            }
        }
        if !web.root_of.contains_key(&v) {
            why(alloc, "copy chain does not reach a root");
            return None;
        }
    }

    // ---- classify every use -----------------------------------------------
    let note = |web: &mut Web, field: usize, ty: TypeRef| -> bool {
        *web.field_ty.entry(field).or_insert(ty) == ty
    };
    // The web's phis and every site that uses it, in function order.
    let mut sites: Vec<UseSite> = aliases
        .iter()
        .flat_map(|&v| {
            let def = match defs(v) {
                Some(DefSite::Phi(b, pi)) => Some(UseSite::Phi(b, pi)),
                _ => None,
            };
            def.into_iter().chain(index.users[v.idx()].iter().copied())
        })
        .collect();
    sites.sort_unstable_by_key(|s| s.key());
    sites.dedup();
    for site in sites {
        let (b, k) = match site {
            UseSite::Phi(b, pi) => {
                let blk = &f.blocks[b];
                let phi = &blk.phis[pi];
                // Growth absorbed every phi that names an alias; one that
                // carries an alias but is not itself in the web cannot exist
                // any more.
                if !aliases.contains(&phi.dst)
                    && phi.incoming.iter().any(|&(_, v)| aliases.contains(&v))
                {
                    why(alloc, "phi merge outside the web");
                    return None;
                }
                if aliases.contains(&phi.dst) && blk.handler.is_some() {
                    why(alloc, "inside a trap region");
                    return None;
                }
                continue;
            }
            UseSite::Term(_) => {
                why(alloc, "terminator operand");
                return None;
            }
            UseSite::Ins(b, k) => (b, k),
        };
        let blk = &f.blocks[b];
        let ins = &blk.instrs[k];
        if blk.handler.is_some() {
            why(alloc, "inside a trap region");
            return None;
        }
        let root = |web: &Web, v: &ValueId| web.root_of[v];
        match (ins, shape) {
            (Instr::Copy { src, .. }, _) if aliases.contains(src) => {
                web.touch_at.push((root(&web, src), b));
            }
            (Instr::NullCheck { value, .. }, _) if aliases.contains(value) => {
                web.touch_at.push((root(&web, value), b));
            }
            (
                Instr::FieldGet {
                    dst,
                    obj,
                    obj_ty,
                    field,
                },
                Shape::Object(ty),
            ) if aliases.contains(obj) && *obj_ty == ty => {
                if !note(&mut web, *field, f.value_ty(*dst)) {
                    return None;
                }
                web.touch_at.push((root(&web, obj), b));
            }
            (
                Instr::FieldSet {
                    obj,
                    obj_ty,
                    field,
                    src,
                },
                Shape::Object(ty),
            ) if aliases.contains(obj) && *obj_ty == ty => {
                if aliases.contains(src) || !note(&mut web, *field, f.value_ty(*src)) {
                    why(alloc, "stored into a field");
                    return None;
                }
                let r = root(&web, obj);
                web.def_blocks.entry((r, *field)).or_default().insert(b);
                web.touch_at.push((r, b));
            }
            (
                Instr::EnumField {
                    dst,
                    value,
                    construct,
                    field,
                },
                Shape::Enum(c),
            ) if aliases.contains(value) && *construct == c => {
                if !note(&mut web, *field, f.value_ty(*dst)) {
                    return None;
                }
                web.touch_at.push((root(&web, value), b));
            }
            (
                Instr::SetEnumField {
                    value,
                    construct,
                    field,
                    src,
                },
                Shape::Enum(c),
            ) if aliases.contains(value) && *construct == c => {
                if aliases.contains(src) || !note(&mut web, *field, f.value_ty(*src)) {
                    why(alloc, "stored into a field");
                    return None;
                }
                let r = root(&web, value);
                web.def_blocks.entry((r, *field)).or_default().insert(b);
                web.touch_at.push((r, b));
            }
            (
                Instr::MemGet {
                    kind: MemAccess::Mem,
                    dst,
                    base,
                    index,
                },
                Shape::Slot(scratch),
            ) if aliases.contains(base) => {
                let s = slots.expect("a slot web has its allocations");
                let Some(elem) = s.lane_elem(f.value_ty(*dst)) else {
                    why(alloc, "lane read of a width the slot form cannot address");
                    return None;
                };
                let Some(lane) = s.lane_at(*index, elem) else {
                    why(alloc, "lane read at a non-constant or unaligned offset");
                    return None;
                };
                if !note(&mut web, 0, scratch.int_ty) {
                    return None;
                }
                web.touch_at.push((root(&web, base), b));
                web.lane_touch.insert((b, k), (elem, lane));
                continue;
            }
            (
                Instr::MemSet {
                    kind: MemAccess::Mem,
                    base,
                    index,
                    src,
                },
                Shape::Slot(scratch),
            ) if aliases.contains(base) => {
                let s = slots.expect("a slot web has its allocations");
                if aliases.contains(src) {
                    why(alloc, "stored into a slot");
                    return None;
                }
                let Some(elem) = s.lane_elem(f.value_ty(*src)) else {
                    why(alloc, "lane write of a width the slot form cannot address");
                    return None;
                };
                let Some(lane) = s.lane_at(*index, elem) else {
                    why(alloc, "lane write at a non-constant or unaligned offset");
                    return None;
                };
                if !note(&mut web, 0, scratch.int_ty) {
                    return None;
                }
                let r = root(&web, base);
                web.def_blocks.entry((r, 0)).or_default().insert(b);
                web.touch_at.push((r, b));
                web.lane_touch.insert((b, k), (elem, lane));
                continue;
            }
            (Instr::VecOp { dst, out, args, .. }, Shape::Slot(scratch)) => {
                // Whole-slot operands only: the pointer with a zero
                // offset, never as an array, a scalar or the base of
                // an offset access.
                let whole = |base: &ValueId, off: &ValueId| {
                    aliases.contains(base) && slots.is_some_and(|s| s.zero.contains(off))
                };
                for a in args {
                    match a {
                        VecArg::Slot { base, off } if aliases.contains(base) => {
                            if !whole(base, off) {
                                why(alloc, "slot read at a non-zero offset");
                                return None;
                            }
                            if !note(&mut web, 0, scratch.int_ty) {
                                return None;
                            }
                            web.touch_at.push((root(&web, base), b));
                        }
                        other if other.ids().iter().any(|u| aliases.contains(u)) => {
                            why(alloc, "slot used as a scalar or array operand");
                            return None;
                        }
                        _ => {}
                    }
                }
                match out {
                    VecOut::Slot { base, off } if aliases.contains(base) => {
                        if !whole(base, off) {
                            why(alloc, "slot written at a non-zero offset");
                            return None;
                        }
                        // The write's void result becomes the vector
                        // value; a use of the void result would then
                        // read a vector.
                        if !index.users[dst.idx()].is_empty() {
                            why(alloc, "void result of a slot write is used");
                            return None;
                        }
                        if !note(&mut web, 0, scratch.int_ty) {
                            return None;
                        }
                        let r = root(&web, base);
                        web.def_blocks.entry((r, 0)).or_default().insert(b);
                        web.touch_at.push((r, b));
                    }
                    other if other.ids().iter().any(|u| aliases.contains(u)) => {
                        why(alloc, "slot used as an array destination");
                        return None;
                    }
                    _ => {}
                }
                web.vec_touch.insert((b, k));
                continue;
            }
            _ => {
                let mut d = format!("{:?}", ins);
                d.truncate(100);
                why(alloc, &format!("escapes into an instruction: {d}"));
                return None;
            }
        }
        web.touch.insert((b, k));
    }
    Some(web)
}

#[allow(clippy::too_many_arguments)]
fn plan_for(
    f: &Function,
    index: &Index,
    ablock: BlockId,
    _aidx: usize,
    alloc: ValueId,
    shape: Shape,
    slots: Option<&SlotAllocs>,
    visited: &mut FxHashSet<ValueId>,
) -> Option<Plan> {
    if f.blocks[ablock.idx()].handler.is_some() {
        return None;
    }
    let is_slot = matches!(shape, Shape::Slot(_));
    let mut web = classify(f, index, alloc, shape, slots)?;
    // The web refuses or fires as a unit; never re-plan it from another member.
    for (b, k, _, _) in &web.sites {
        if let Some(d) = f.blocks[*b].instrs[*k].dst() {
            visited.insert(d);
        }
    }
    for (b, _, _) in &web.obj_phis {
        if f.blocks[*b].handler.is_some() {
            why(alloc, "inside a trap region");
            return None;
        }
    }

    // `MakeEnum` initializes its payload at the allocation itself.
    for (b, _, r, init) in &web.sites {
        for (j, &a) in init.iter().enumerate() {
            if *web.field_ty.entry(j).or_insert(f.value_ty(a)) != f.value_ty(a) {
                return None;
            }
            web.def_blocks.entry((*r, j)).or_default().insert(*b);
        }
    }
    if web.field_ty.is_empty() {
        return None; // nothing touches it; DCE reclaims a dead web
    }
    if is_slot {
        for (b, _, r, _) in &web.sites {
            web.def_blocks.entry((*r, 0)).or_default().insert(*b);
        }
    }

    let cfg = CfgInfo::build(f);
    let handlers = handler_blocks(f);
    let nb = f.blocks.len();

    // ---- merge-shadow check -----------------------------------------------
    // After an object phi, its incomings are other names for the object the
    // phi now carries; a write through one name is invisible to the other's
    // variables. An incoming defined strictly *below* the merge is fresh on
    // every arrival — the stitch re-reads it on each edge — so only touches of
    // a pre-merge name inside the merge's dominance are unsound.
    for &(pb, pi, pr) in &web.obj_phis {
        for &(_, v) in &f.blocks[pb].phis[pi].incoming {
            let r = web.root_of[&v];
            if r == pr {
                continue;
            }
            let rb = web.root_block[r];
            if pb != rb && cfg.dominates(BlockId(pb as u32), BlockId(rb as u32)) {
                continue;
            }
            for &(tr, tb) in &web.touch_at {
                if tr == r && cfg.dominates(BlockId(pb as u32), BlockId(tb as u32)) {
                    why(alloc, "alias touched after its merge");
                    return None;
                }
            }
        }
    }

    // ---- which (phi root, field) variables the stitch must carry ----------
    // A field is demanded through a phi when something reads it via the phi's
    // own root, or a demanded phi downstream merges this one.
    let fields: Vec<usize> = web.field_ty.keys().copied().collect();
    let mut demanded: FxHashSet<(usize, usize)> = FxHashSet::default();
    for (b, blk) in f.blocks.iter().enumerate() {
        for (k, ins) in blk.instrs.iter().enumerate() {
            if !web.touch.contains(&(b, k)) {
                continue;
            }
            match ins {
                Instr::FieldGet { obj, field, .. } => {
                    demanded.insert((web.root_of[obj], *field));
                }
                Instr::EnumField { value, field, .. } => {
                    demanded.insert((web.root_of[value], *field));
                }
                _ => {}
            }
        }
        for (k, ins) in blk.instrs.iter().enumerate() {
            if web.lane_touch.contains_key(&(b, k)) {
                match ins {
                    Instr::MemGet { base, .. } | Instr::MemSet { base, .. } => {
                        demanded.insert((web.root_of[base], 0));
                    }
                    _ => {}
                }
                continue;
            }
            if !web.vec_touch.contains(&(b, k)) {
                continue;
            }
            if let Instr::VecOp { args, .. } = ins {
                for a in args {
                    if let VecArg::Slot { base, .. } = a
                        && let Some(&r) = web.root_of.get(base)
                    {
                        demanded.insert((r, 0));
                    }
                }
            }
        }
    }
    loop {
        let before = demanded.len();
        for &(pb, pi, pr) in &web.obj_phis {
            for &fd in &fields {
                if demanded.contains(&(pr, fd)) {
                    for &(_, v) in &f.blocks[pb].phis[pi].incoming {
                        demanded.insert((web.root_of[&v], fd));
                    }
                }
            }
        }
        if demanded.len() == before {
            break;
        }
    }
    for &(pb, _, pr) in &web.obj_phis {
        for &fd in &fields {
            if demanded.contains(&(pr, fd)) {
                web.def_blocks.entry((pr, fd)).or_default().insert(pb);
            }
        }
    }

    // ---- phi placement per (root, field) variable -------------------------
    // A variable exists exactly where its root's definition dominates.
    let in_scope: Vec<Vec<bool>> = web
        .root_block
        .iter()
        .map(|&rb| {
            (0..nb)
                .map(|b| cfg.dominates(BlockId(rb as u32), BlockId(b as u32)))
                .collect()
        })
        .collect();

    /// A minted field phi: the object phi's per-edge stitch, or an ordinary
    /// `mem2reg` phi at the iterated dominance frontier of the writes.
    #[derive(Clone, Copy)]
    enum Var {
        Stitch(usize), // index into web.obj_phis
        Idf,
    }
    let mut phi_fields: BTreeMap<usize, Vec<(usize, usize, Var)>> = BTreeMap::new();
    let stitch_at: FxHashMap<(usize, usize, usize), usize> = web
        .obj_phis
        .iter()
        .enumerate()
        .flat_map(|(i, &(pb, _, pr))| fields.iter().map(move |&fd| ((pb, pr, fd), i)))
        .collect();
    for (&(r, fd), defs) in &web.def_blocks {
        let mut work: Vec<usize> = defs.iter().copied().collect();
        let mut placed: FxHashSet<usize> = FxHashSet::default();
        let mut ever: FxHashSet<usize> = defs.iter().copied().collect();
        // The stitch is a definition *at* the object phi's own block.
        if let Some(&i) = stitch_at.get(&(web.root_block[r], r, fd))
            && demanded.contains(&(r, fd))
        {
            placed.insert(web.root_block[r]);
            phi_fields
                .entry(web.root_block[r])
                .or_default()
                .push((r, fd, Var::Stitch(i)));
        }
        while let Some(x) = work.pop() {
            for &y in &cfg.dom.dom_frontier[x] {
                if !in_scope[r][y] {
                    continue; // the variable does not exist there
                }
                if handlers[y] {
                    return None; // a handler block cannot carry a real phi
                }
                if placed.insert(y) {
                    phi_fields.entry(y).or_default().push((r, fd, Var::Idf));
                    if ever.insert(y) {
                        work.push(y);
                    }
                }
            }
        }
    }
    // Reserve dense value ids for the phis, in the order `apply` mints them.
    let mut slots: Vec<(usize, usize, usize, Var)> = Vec::new(); // (block, root, field)
    for (&b, vars) in phi_fields.iter() {
        for &(r, fd, kind) in vars {
            slots.push((b, r, fd, kind));
        }
    }
    slots.sort_unstable_by_key(|&(b, r, fd, _)| (b, r, fd));
    let base = f.values.len() as u32;
    let phi_dst: FxHashMap<(usize, usize, usize), ValueId> = slots
        .iter()
        .enumerate()
        .map(|(i, &(b, r, fd, _))| ((b, r, fd), ValueId(base + i as u32)))
        .collect();
    // Then the slot machinery's values: the zero constant first, then one
    // per write, in walk order.
    let mut next_write = base + slots.len() as u32;
    let slot_zero = if is_slot {
        next_write += 1;
        Some(ValueId(next_write - 1))
    } else {
        None
    };

    // ---- renaming walk over the dominator tree ----------------------------
    let mut plan = Plan {
        remove: web.touch.iter().copied().collect(),
        remove_phis: web
            .obj_phis
            .iter()
            .map(|&(b, pi, _)| (b, f.blocks[b].phis[pi].dst))
            .collect(),
        rewrites: Vec::new(),
        phis: Vec::new(),
        fields: fields.len(),
        alloc_count: web.sites.len(),
        lanes: if matches!(shape, Shape::Slot(_)) {
            4
        } else {
            1
        },
        vec_reads: Vec::new(),
        vec_writes: Vec::new(),
        scratch: match shape {
            Shape::Slot(s) => Some(s),
            _ => None,
        },
        lane_reads: Vec::new(),
        lane_writes: Vec::new(),
        zero: slot_zero,
        zero_splats: Vec::new(),
    };
    // A slot's allocation is replaced by its zero splat rather than removed.
    if !is_slot {
        for (b, k, _, _) in &web.sites {
            plan.remove.push((*b, *k));
        }
    }
    plan.remove.sort_unstable();
    plan.remove.dedup();

    let site_at: FxHashMap<(usize, usize), (usize, Vec<ValueId>)> = web
        .sites
        .iter()
        .map(|(b, k, r, init)| ((*b, *k), (*r, init.clone())))
        .collect();
    let vars: Vec<(usize, usize)> = {
        let mut v: BTreeSet<(usize, usize)> = web.def_blocks.keys().copied().collect();
        for &(_, r, fd, _) in &slots {
            v.insert((r, fd));
        }
        for r in 0..web.root_block.len() {
            for &fd in &fields {
                v.insert((r, fd));
            }
        }
        v.into_iter().collect()
    };
    let mut stacks: BTreeMap<(usize, usize), Vec<ValueId>> =
        vars.iter().map(|&k| (k, Vec::new())).collect();
    let mut incoming: FxHashMap<(usize, usize, usize), Vec<(BlockId, ValueId)>> =
        FxHashMap::default();

    enum Item {
        Visit(usize),
        Restore(Vec<usize>),
    }
    // The walk covers the whole function: different roots live in different
    // regions, and a variable is simply undefined outside its own.
    let mut walk = vec![Item::Visit(0)];
    while let Some(item) = walk.pop() {
        let b = match item {
            Item::Restore(saved) => {
                for (i, key) in vars.iter().enumerate() {
                    stacks.get_mut(key).expect("known var").truncate(saved[i]);
                }
                continue;
            }
            Item::Visit(b) => b,
        };
        let saved: Vec<usize> = vars.iter().map(|key| stacks[key].len()).collect();

        if let Some(flds) = phi_fields.get(&b) {
            for &(r, fd, _) in flds {
                let v = phi_dst[&(b, r, fd)];
                stacks.get_mut(&(r, fd)).expect("known var").push(v);
            }
        }
        for (k, ins) in f.blocks[b].instrs.iter().enumerate() {
            if let Some((r, init)) = site_at.get(&(b, k)) {
                for (j, &a) in init.iter().enumerate() {
                    stacks.get_mut(&(*r, j)).expect("known var").push(a);
                }
                // A fresh slot is sixteen zero bytes, which the flat form
                // and the backends can both name: a splat of zero minted
                // in the allocation's place.
                if plan.zero.is_some() {
                    let v = ValueId(next_write);
                    next_write += 1;
                    plan.zero_splats.push((b, k, v));
                    stacks.get_mut(&(*r, 0)).expect("known var").push(v);
                }
                continue;
            }
            if let Some(&(elem, lane)) = web.lane_touch.get(&(b, k)) {
                match ins {
                    Instr::MemGet { base, .. } => {
                        let r = web.root_of[base];
                        plan.lane_reads
                            .push(((b, k), elem, lane, *stacks[&(r, 0)].last()?));
                    }
                    Instr::MemSet { base, .. } => {
                        let r = web.root_of[base];
                        let cur = *stacks[&(r, 0)].last()?;
                        let v = ValueId(next_write);
                        next_write += 1;
                        plan.lane_writes.push(LaneWrite {
                            at: (b, k),
                            elem,
                            lane,
                            src: cur,
                            dst: v,
                        });
                        stacks.get_mut(&(r, 0)).expect("known var").push(v);
                    }
                    _ => unreachable!("lane touches are memory accesses"),
                }
                continue;
            }
            if web.vec_touch.contains(&(b, k)) {
                let Instr::VecOp { out, args, .. } = ins else {
                    unreachable!("vec touches are VecOps");
                };
                // Operands read the value current before the instruction;
                // the write defines a new one after.
                for (i, a) in args.iter().enumerate() {
                    if let VecArg::Slot { base, .. } = a
                        && let Some(&r) = web.root_of.get(base)
                    {
                        plan.vec_reads.push(((b, k), i, *stacks[&(r, 0)].last()?));
                    }
                }
                if let VecOut::Slot { base, .. } = out
                    && let Some(&r) = web.root_of.get(base)
                {
                    let v = ValueId(next_write);
                    next_write += 1;
                    plan.vec_writes.push(((b, k), v));
                    stacks.get_mut(&(r, 0)).expect("known var").push(v);
                }
                continue;
            }
            if !web.touch.contains(&(b, k)) {
                continue;
            }
            match ins {
                Instr::FieldSet {
                    obj, field, src, ..
                } => {
                    let r = web.root_of[obj];
                    stacks.get_mut(&(r, *field)).expect("known var").push(*src);
                }
                Instr::SetEnumField {
                    value, field, src, ..
                } => {
                    let r = web.root_of[value];
                    stacks.get_mut(&(r, *field)).expect("known var").push(*src);
                }
                Instr::FieldGet {
                    dst, obj, field, ..
                } => {
                    // A read with nothing on the stack is a read of the
                    // object's initial state, which cannot be named.
                    let r = web.root_of[obj];
                    plan.rewrites.push((*dst, *stacks[&(r, *field)].last()?));
                }
                Instr::EnumField {
                    dst, value, field, ..
                } => {
                    let r = web.root_of[value];
                    plan.rewrites.push((*dst, *stacks[&(r, *field)].last()?));
                }
                _ => {}
            }
        }
        for &s in &cfg.succs[b] {
            let Some(flds) = phi_fields.get(&s.idx()) else {
                continue;
            };
            for &(r, fd, kind) in flds {
                let cur = match kind {
                    Var::Idf => *stacks[&(r, fd)].last()?,
                    Var::Stitch(i) => {
                        // The stitch reads whichever root flowed in on this
                        // edge, not the phi's own variable.
                        let (pb, pi, _) = web.obj_phis[i];
                        let inc = &f.blocks[pb].phis[pi].incoming;
                        let &(_, v) = inc.iter().find(|&&(p, _)| p.idx() == b)?;
                        *stacks[&(web.root_of[&v], fd)].last()?
                    }
                };
                incoming
                    .entry((s.idx(), r, fd))
                    .or_default()
                    .push((BlockId(b as u32), cur));
            }
        }

        walk.push(Item::Restore(saved));
        for &child in cfg.dom.dom_children[b].iter().rev() {
            walk.push(Item::Visit(child));
        }
    }

    for &(b, r, fd, _) in &slots {
        let inc = incoming.remove(&(b, r, fd))?;
        if inc.len() != cfg.preds[b].len() {
            return None;
        }
        plan.phis.push((
            BlockId(b as u32),
            Phi {
                dst: phi_dst[&(b, r, fd)],
                incoming: inc,
            },
            *web.field_ty.get(&fd)?,
        ));
    }

    // Every replacement lengthens the live range of the value it forwards.
    let is_param = param_values(f);
    let claims = RegClaims::build(f);
    let forwarded = plan
        .rewrites
        .iter()
        .map(|&(_, src)| src)
        .chain(plan.vec_reads.iter().map(|&(_, _, src)| src))
        .chain(plan.lane_reads.iter().map(|&(_, _, _, src)| src))
        .chain(plan.lane_writes.iter().map(|w| w.src));
    for src in forwarded {
        // A value the plan mints is a phi with a register of its own.
        if src.idx() >= f.values.len() {
            continue;
        }
        if feeds_handler_phi(f, &handlers, src) {
            return None;
        }
        if !claims.is_exclusive(f, src) && is_param[src.idx()] {
            return None;
        }
    }
    Some(plan)
}

fn apply(f: &mut Function, plan: Plan) -> Result<()> {
    // Mint the phi values in the order their ids were reserved.
    for (b, phi, ty) in &plan.phis {
        let ty = *ty;
        let reg = f.new_reg(ty);
        let v = f.new_vector_value(ty, reg, plan.lanes);
        if v != phi.dst {
            anyhow::bail!("sroa: phi value id {} was not reserved densely", phi.dst.0);
        }
        f.blocks[b.idx()].phis.push(phi.clone());
    }
    // Then every value the slot rewrite mints, in id order, and the
    // rewrites themselves. A lane access and a zero splat replace their
    // instruction; a `VecOp` is edited in place.
    if let Some(scratch) = plan.scratch {
        f.simd_scratch = Some(scratch);
        let mut minted: Vec<(ValueId, u16)> = plan
            .vec_writes
            .iter()
            .map(|&(_, v)| (v, plan.lanes))
            .chain(plan.lane_writes.iter().map(|w| (w.dst, plan.lanes)))
            .chain(plan.zero_splats.iter().map(|&(_, _, v)| (v, plan.lanes)))
            .chain(plan.zero.iter().map(|&v| (v, 1)))
            .collect();
        minted.sort_unstable();
        for (v, lanes) in minted {
            let ty = scratch.int_ty;
            let reg = f.new_reg(ty);
            let got = f.new_vector_value(ty, reg, lanes);
            if got != v {
                anyhow::bail!("sroa: slot value id {} was not reserved densely", v.0);
            }
        }
        for &((b, k), v) in &plan.vec_writes {
            let Instr::VecOp { dst, out, .. } = &mut f.blocks[b].instrs[k] else {
                anyhow::bail!("sroa: slot write is not a VecOp");
            };
            *dst = v;
            *out = VecOut::Value;
        }
        for &((b, k), i, v) in &plan.vec_reads {
            let Instr::VecOp { args, .. } = &mut f.blocks[b].instrs[k] else {
                anyhow::bail!("sroa: slot read is not a VecOp");
            };
            args[i] = VecArg::Value(v);
        }
        for &((b, k), elem, lane, src) in &plan.lane_reads {
            let Instr::MemGet { dst, .. } = f.blocks[b].instrs[k] else {
                anyhow::bail!("sroa: lane read is not a MemGet");
            };
            f.blocks[b].instrs[k] = Instr::VecExtract {
                elem,
                lane,
                dst,
                src,
            };
        }
        for w in &plan.lane_writes {
            let (b, k) = w.at;
            let Instr::MemSet { src: value, .. } = f.blocks[b].instrs[k] else {
                anyhow::bail!("sroa: lane write is not a MemSet");
            };
            f.blocks[b].instrs[k] = Instr::VecInsert {
                elem: w.elem,
                lane: w.lane,
                dst: w.dst,
                src: w.src,
                value,
            };
        }
        if let Some(zero) = plan.zero {
            for &(b, k, dst) in &plan.zero_splats {
                f.blocks[b].instrs[k] = Instr::VecSplat { dst, src: zero };
            }
        }
    }
    // Positions are consumed above; the zero constant goes in last, after
    // the entry block's parameters.
    let zero_def = plan.zero.map(|dst| {
        let idx = f.intern_int(0, |_| None);
        Instr::Int { dst, idx }
    });

    // `obj.a = obj.b` makes one read feed another field, so a replacement's
    // target may itself have been replaced.
    let mut subst: FxHashMap<ValueId, ValueId> = FxHashMap::default();
    let is_param = param_values(f);
    let mut claims = RegClaims::build(f);
    for &(from, to) in &plan.rewrites {
        let mut to = to;
        for _ in 0..plan.rewrites.len() + 1 {
            match subst.get(&to) {
                Some(&n) if n != to => to = n,
                _ => break,
            }
        }
        if !privatize(f, to, &mut claims, is_param[to.idx()]) {
            anyhow::bail!("sroa: v{} could not be given a private register", to.0);
        }
        subst.insert(from, to);
        replace_all_uses(f, from, to);
    }

    for &(b, k) in plan.remove.iter().rev() {
        f.blocks[b].instrs.remove(k);
    }
    for &(b, dst) in &plan.remove_phis {
        f.blocks[b].phis.retain(|p| p.dst != dst);
    }
    if let Some(def) = zero_def {
        let at = f.blocks[0]
            .instrs
            .iter()
            .take_while(|i| matches!(i, Instr::Param { .. }))
            .count();
        f.blocks[0].instrs.insert(at, def);
    }
    compact_values(f)?;
    Ok(())
}
