//! What a front end knows about the program that the instructions do not say.
//!
//! Bytecode names a callee and nothing about it, so every call is a barrier to every load. A
//! front end that sees the whole program can say what a callee may write, and the passes then
//! move and reuse loads across calls that cannot touch them. The facts are keyed by program
//! entity rather than by instruction, so they survive the passes that move instructions, and
//! they are empty for a function lowered from bytecode: an absent fact means "unknown", which
//! every query reads as the old, conservative answer.

use std::sync::Arc;

use super::analysis::{AliasClass, write_class};
use super::ir::{Function, Instr, TypeRef};
use crate::v2::{FxHashMap, FxHashSet};

/// Most distinct classes a footprint names before it means "anything".
const MAX_CLASSES: usize = 32;

/// The storage a call may write: a set of alias classes, or anything.
///
/// A field is named by the object type the writing code used, as an instruction names it, so a
/// summary is only as precise as the type naming of the lowering that produced the code.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Default)]
pub struct Footprint {
    classes: Vec<AliasClass>,
}

/// Equal as sets: the order classes were added in is not part of the footprint.
impl PartialEq for Footprint {
    fn eq(&self, other: &Footprint) -> bool {
        self.classes.len() == other.classes.len()
            && self.classes.iter().all(|c| other.classes.contains(c))
    }
}

impl Eq for Footprint {}

impl Footprint {
    /// Writes nothing.
    pub fn none() -> Footprint {
        Footprint::default()
    }

    /// Writes anything.
    pub fn any() -> Footprint {
        Footprint {
            classes: vec![AliasClass::Any],
        }
    }

    pub fn of(classes: &[AliasClass]) -> Footprint {
        let mut fp = Footprint::none();
        for c in classes {
            fp.add(*c);
        }
        fp
    }

    pub fn is_any(&self) -> bool {
        self.classes.contains(&AliasClass::Any)
    }

    pub fn is_none(&self) -> bool {
        self.classes.is_empty()
    }

    pub fn classes(&self) -> &[AliasClass] {
        &self.classes
    }

    /// True when a write in this footprint may land on storage `class` names.
    pub fn may_alias(&self, class: AliasClass) -> bool {
        self.classes.iter().any(|c| c.may_alias(class))
    }

    /// Adds a class; true when the footprint grew.
    pub fn add(&mut self, class: AliasClass) -> bool {
        if self.is_any() {
            return false;
        }
        if class == AliasClass::Any {
            *self = Footprint::any();
            return true;
        }
        if self.classes.contains(&class) {
            return false;
        }
        if self.classes.len() == MAX_CLASSES {
            *self = Footprint::any();
        } else {
            self.classes.push(class);
        }
        true
    }

    /// Adds every class of `other`; true when the footprint grew.
    pub fn join(&mut self, other: &Footprint) -> bool {
        let mut grew = false;
        for c in &other.classes {
            grew |= self.add(*c);
        }
        grew
    }
}

/// What a call may do, as far as moving and reusing loads is concerned.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct CallSummary {
    /// Storage the callee, or anything it reaches, may write.
    pub writes: Footprint,
}

/// A set of fields, by declaring class type and field index, that the functions with the same
/// set share: each holds a pointer to one table, and a function that changes its own takes a
/// private copy first.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Default)]
pub struct FieldSet(Option<Arc<FxHashSet<(TypeRef, usize)>>>);

impl FieldSet {
    pub fn contains(&self, key: &(TypeRef, usize)) -> bool {
        self.0.as_ref().is_some_and(|s| s.contains(key))
    }

    pub fn is_empty(&self) -> bool {
        self.0.as_ref().is_none_or(|s| s.is_empty())
    }

    pub fn len(&self) -> usize {
        self.0.as_ref().map_or(0, |s| s.len())
    }

    /// Slots in the table, the part of its storage that does not depend on what it holds.
    pub fn capacity(&self) -> usize {
        self.0.as_ref().map_or(0, |s| s.capacity())
    }

    /// True when both sets are the same table, not two tables that hold the same fields.
    pub fn shares_table_with(&self, other: &FieldSet) -> bool {
        match (&self.0, &other.0) {
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            _ => false,
        }
    }

    pub fn iter(&self) -> impl Iterator<Item = &(TypeRef, usize)> {
        self.0.iter().flat_map(|s| s.iter())
    }

    /// Adds a field; true when it was not there. Copies the table first when others share it.
    pub fn insert(&mut self, key: (TypeRef, usize)) -> bool {
        Arc::make_mut(self.0.get_or_insert_with(Default::default)).insert(key)
    }

    /// Keeps the fields that `other` has too. Nothing is copied when every field stays.
    pub fn intersect(&mut self, other: &FieldSet) {
        let Some(mine) = &mut self.0 else { return };
        if other.0.as_ref().is_some_and(|o| Arc::ptr_eq(mine, o)) {
            return;
        }
        if mine.iter().all(|k| other.contains(k)) {
            return;
        }
        Arc::make_mut(mine).retain(|k| other.contains(k));
    }
}

impl From<FxHashSet<(TypeRef, usize)>> for FieldSet {
    fn from(set: FxHashSet<(TypeRef, usize)>) -> FieldSet {
        FieldSet(Some(Arc::new(set)))
    }
}

impl From<Arc<FxHashSet<(TypeRef, usize)>>> for FieldSet {
    fn from(set: Arc<FxHashSet<(TypeRef, usize)>>) -> FieldSet {
        FieldSet(Some(set))
    }
}

/// Equal as sets, whether or not they share a table.
impl PartialEq for FieldSet {
    fn eq(&self, other: &FieldSet) -> bool {
        match (&self.0, &other.0) {
            (Some(a), Some(b)) => Arc::ptr_eq(a, b) || a == b,
            _ => self.is_empty() && other.is_empty(),
        }
    }
}

impl Eq for FieldSet {}

/// The facts a function carries, as the front end that lowered it learned them.
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Facts {
    /// What a direct call to each function may do, by callee findex.
    pub calls: FxHashMap<usize, CallSummary>,
    /// What a call through an object's method table may do, by the type of the receiver value
    /// and the table slot: the join of what each function the slot may run does.
    pub methods: FxHashMap<(TypeRef, usize), CallSummary>,
    /// Fields, by declaring class type and field index, that nothing in this function writes and
    /// that nothing running during it can: they are written only while their object is being
    /// constructed, and not by the function itself. A load of one is the same wherever the object
    /// is visible, so no store and no call moves or invalidates it.
    pub immutable: FieldSet,
}

impl Facts {
    pub fn is_empty(&self) -> bool {
        self.calls.is_empty() && self.methods.is_empty() && self.immutable.is_empty()
    }

    /// True when a load of field `field` of `ty` is the same value for as long as its object is
    /// visible to this function.
    pub fn immutable_field(&self, ty: TypeRef, field: usize) -> bool {
        self.immutable.contains(&(ty, field))
    }

    /// Storage retained beyond the struct itself, rounded up.
    pub fn allocated_bytes(&self) -> usize {
        let per = std::mem::size_of::<(usize, CallSummary)>() + 8 + MAX_CLASSES / 2 * 16;
        (self.calls.capacity() + self.methods.capacity()) * per
            + self.immutable.capacity() * std::mem::size_of::<(TypeRef, usize)>()
    }

    /// The summary of a direct call, when the front end gave one.
    pub fn call(&self, findex: usize) -> Option<&CallSummary> {
        self.calls.get(&findex)
    }

    /// The summary of a call through the method table at `slot` of a receiver of type `ty`.
    pub fn method(&self, ty: TypeRef, slot: usize) -> Option<&CallSummary> {
        self.methods.get(&(ty, slot))
    }

    /// Takes in the facts of a body copied into this function. A callee both sides know is
    /// the same function, so the wider footprint stands if they ever differ. A field is
    /// immutable in the result only if it is in both: the copied body may be the constructor that
    /// writes it, and a body that says nothing says nothing.
    pub fn merge(&mut self, other: &Facts) {
        self.immutable.intersect(&other.immutable);
        for (findex, s) in &other.calls {
            self.calls
                .entry(*findex)
                .and_modify(|mine| {
                    mine.writes.join(&s.writes);
                })
                .or_insert_with(|| s.clone());
        }
        for (key, s) in &other.methods {
            self.methods
                .entry(*key)
                .and_modify(|mine| {
                    mine.writes.join(&s.writes);
                })
                .or_insert_with(|| s.clone());
        }
    }
}

/// What the calls in a set of functions may write: direct calls by callee, and method-table
/// calls by receiver type and slot.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Summaries {
    pub calls: FxHashMap<usize, CallSummary>,
    pub methods: FxHashMap<(TypeRef, usize), CallSummary>,
}

/// What each of `fns` may write, following direct calls between them to a fixed point.
///
/// A call to a function outside the set is a write to anything unless the caller already
/// carries a summary for it, and so is a method or closure call: nothing here says which body
/// runs. A callee's own cells are its frame's, so they never appear in what it writes.
pub fn summarize<'a>(
    fns: impl IntoIterator<Item = (usize, &'a Function)>,
) -> FxHashMap<usize, CallSummary> {
    summarize_with(fns, &FxHashMap::default()).calls
}

/// As [`summarize`], and a method-table call whose receiver type and slot are in `targets` runs
/// one of the functions listed there, so it writes what they write.
pub fn summarize_with<'a>(
    fns: impl IntoIterator<Item = (usize, &'a Function)>,
    targets: &FxHashMap<(TypeRef, usize), Vec<usize>>,
) -> Summaries {
    let fns: Vec<(usize, &Function)> = fns.into_iter().collect();
    let index: FxHashMap<usize, usize> =
        fns.iter().enumerate().map(|(i, (f, _))| (*f, i)).collect();

    let mut own: Vec<Footprint> = Vec::with_capacity(fns.len());
    let mut callees: Vec<Vec<usize>> = Vec::with_capacity(fns.len());
    for (_, f) in &fns {
        let mut fp = Footprint::none();
        let mut calls = Vec::new();
        let reach = |findex: usize, fp: &mut Footprint, calls: &mut Vec<usize>| {
            if let Some(&i) = index.get(&findex) {
                calls.push(i);
            } else if let Some(s) = f.facts.call(findex) {
                fp.join(&s.writes);
            } else {
                fp.add(AliasClass::Any);
            }
        };
        for ins in f.blocks.iter().flat_map(|b| b.instrs.iter()) {
            match ins {
                Instr::Call { fun, .. } => reach(*fun, &mut fp, &mut calls),
                Instr::CallMethod { field, args, .. } => {
                    let known = args
                        .first()
                        .and_then(|r| targets.get(&(f.values[r.idx()].ty, *field)));
                    match known {
                        Some(list) => {
                            for t in list {
                                reach(*t, &mut fp, &mut calls);
                            }
                        }
                        None => {
                            fp.add(AliasClass::Any);
                        }
                    }
                }
                Instr::CallClosure { .. } => {
                    fp.add(AliasClass::Any);
                }
                _ => match write_class(ins) {
                    Some(AliasClass::Cell(_)) | None => {}
                    Some(c) => {
                        fp.add(c);
                    }
                },
            }
        }
        calls.sort_unstable();
        calls.dedup();
        own.push(fp);
        callees.push(calls);
    }

    let mut callers: Vec<Vec<usize>> = vec![Vec::new(); fns.len()];
    for (f, cs) in callees.iter().enumerate() {
        for &c in cs {
            callers[c].push(f);
        }
    }

    let mut writes = own.clone();
    let mut queued: FxHashSet<usize> = (0..fns.len()).collect();
    let mut work: Vec<usize> = (0..fns.len()).rev().collect();
    while let Some(f) = work.pop() {
        queued.remove(&f);
        let mut now = own[f].clone();
        for &c in &callees[f] {
            now.join(&writes[c]);
        }
        if now != writes[f] {
            writes[f] = now;
            for &caller in &callers[f] {
                if queued.insert(caller) {
                    work.push(caller);
                }
            }
        }
    }

    let calls: FxHashMap<usize, CallSummary> = fns
        .iter()
        .zip(&writes)
        .map(|((findex, _), w)| (*findex, CallSummary { writes: w.clone() }))
        .collect();
    let methods = targets
        .iter()
        .map(|(key, list)| {
            let mut w = Footprint::none();
            for t in list {
                match index.get(t) {
                    Some(&i) => {
                        w.join(&writes[i]);
                    }
                    None => {
                        w.add(AliasClass::Any);
                    }
                }
            }
            (*key, CallSummary { writes: w })
        })
        .collect();
    Summaries { calls, methods }
}

/// Gives `f` the summary of every function it calls directly that `summaries` has.
/// Returns how many it took.
pub fn attach(f: &mut Function, summaries: &FxHashMap<usize, CallSummary>) -> usize {
    let mut taken = 0;
    for b in &f.blocks {
        for ins in &b.instrs {
            if let Instr::Call { fun, .. } = ins
                && let Some(s) = summaries.get(fun)
                && !f.facts.calls.contains_key(fun)
            {
                f.facts.calls.insert(*fun, s.clone());
                taken += 1;
            }
        }
    }
    taken
}

/// Gives `f` the summary of every call it makes that `summaries` covers, direct or through a
/// method table. Returns how many it took.
pub fn attach_all(f: &mut Function, summaries: &Summaries) -> usize {
    let mut taken = attach(f, &summaries.calls);
    let mut methods = Vec::new();
    for b in &f.blocks {
        for ins in &b.instrs {
            if let Instr::CallMethod { field, args, .. } = ins
                && let Some(r) = args.first()
            {
                let key = (f.values[r.idx()].ty, *field);
                if let Some(s) = summaries.methods.get(&key)
                    && !f.facts.methods.contains_key(&key)
                {
                    methods.push((key, s.clone()));
                }
            }
        }
    }
    for (key, s) in methods {
        if f.facts.methods.insert(key, s).is_none() {
            taken += 1;
        }
    }
    taken
}
