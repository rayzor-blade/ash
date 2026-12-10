//! Which values are live where.
//!
//! AIR has never needed this: a value's register is the HL register it came
//! from, and de-SSA puts it back there, so nothing ever had to ask which
//! values interfere. Three things now do.
//!
//! * **OSR.** An entry resumes at a loop header and takes the live state as a
//!   buffer indexed by register. Several values share a register over a
//!   function's life, so "which value holds register 7" is only answerable at
//!   a program point. Inverting the value->register map globally picks an
//!   arbitrary one, which is a wrong answer rather than a slow one.
//! * **Register assignment.** Returning every value to its originating
//!   register means a value that cannot go home needs a fresh one: one large
//!   function serializes 19 registers into 236. Reuse needs interference, and
//!   interference needs this.
//! * **Dependence.** The vectorizer refuses over a thousand loops for
//!   loop-carried dependence, a question that starts here.
//!
//! # Phis
//!
//! A phi is a parallel copy on the edge, not an instruction in the block. Its
//! destination is defined at block entry, so it is not live-in; its sources
//! are live at the end of the *predecessor the edge comes from*, and only
//! that one. Treating a phi as an ordinary use would keep every source live
//! along every edge, which is wrong in exactly the case OSR cares about -- a
//! loop header, whose phis take one value from outside the loop and one from
//! the back edge.

use super::analysis::CfgInfo;
use super::ir::{BlockId, Function, ValueId};

/// A set of values as a bit per value id. Ids are dense indices into
/// [`Function::values`], so the set is a few words, a union is a word-wise or,
/// and iteration runs in id order.
#[derive(Debug, Clone, Default)]
pub struct LiveSet {
    words: Vec<u64>,
}

impl LiveSet {
    /// An empty set with room for ids below `universe`.
    pub fn new(universe: usize) -> Self {
        LiveSet {
            words: vec![0; universe.div_ceil(64)],
        }
    }

    pub fn contains(&self, v: ValueId) -> bool {
        let (w, bit) = split(v);
        self.words.get(w).is_some_and(|word| word & bit != 0)
    }

    /// Adds `v`; whether it was absent.
    pub fn insert(&mut self, v: ValueId) -> bool {
        let (w, bit) = split(v);
        if w >= self.words.len() {
            self.words.resize(w + 1, 0);
        }
        let absent = self.words[w] & bit == 0;
        self.words[w] |= bit;
        absent
    }

    /// Removes `v`; whether it was present.
    pub fn remove(&mut self, v: ValueId) -> bool {
        let (w, bit) = split(v);
        match self.words.get_mut(w) {
            Some(word) => {
                let present = *word & bit != 0;
                *word &= !bit;
                present
            }
            None => false,
        }
    }

    pub fn len(&self) -> usize {
        self.words.iter().map(|w| w.count_ones() as usize).sum()
    }

    pub fn is_empty(&self) -> bool {
        self.words.iter().all(|&w| w == 0)
    }

    pub fn clear(&mut self) {
        self.words.fill(0);
    }

    /// The members, lowest id first.
    pub fn iter(&self) -> Iter<'_> {
        Iter {
            words: &self.words,
            next: 1,
            current: self.words.first().copied().unwrap_or(0),
        }
    }

    fn assign(&mut self, other: &LiveSet) {
        self.words.clear();
        self.words.extend_from_slice(&other.words);
    }

    fn union_with(&mut self, other: &LiveSet) {
        if other.words.len() > self.words.len() {
            self.words.resize(other.words.len(), 0);
        }
        for (w, o) in self.words.iter_mut().zip(&other.words) {
            *w |= o;
        }
    }

    fn subtract(&mut self, other: &LiveSet) {
        for (w, o) in self.words.iter_mut().zip(&other.words) {
            *w &= !o;
        }
    }
}

fn split(v: ValueId) -> (usize, u64) {
    ((v.0 / 64) as usize, 1u64 << (v.0 % 64))
}

/// Equal when they hold the same ids, whatever room each was made with.
impl PartialEq for LiveSet {
    fn eq(&self, other: &Self) -> bool {
        let (short, long) = if self.words.len() <= other.words.len() {
            (&self.words, &other.words)
        } else {
            (&other.words, &self.words)
        };
        short[..] == long[..short.len()] && long[short.len()..].iter().all(|&w| w == 0)
    }
}

impl Eq for LiveSet {}

impl Extend<ValueId> for LiveSet {
    fn extend<I: IntoIterator<Item = ValueId>>(&mut self, iter: I) {
        for v in iter {
            self.insert(v);
        }
    }
}

impl FromIterator<ValueId> for LiveSet {
    fn from_iter<I: IntoIterator<Item = ValueId>>(iter: I) -> Self {
        let mut set = LiveSet::default();
        set.extend(iter);
        set
    }
}

impl<'a> IntoIterator for &'a LiveSet {
    type Item = ValueId;
    type IntoIter = Iter<'a>;

    fn into_iter(self) -> Iter<'a> {
        self.iter()
    }
}

/// The members of a [`LiveSet`] in id order.
pub struct Iter<'a> {
    words: &'a [u64],
    /// The index of the word after `current`.
    next: usize,
    current: u64,
}

impl Iterator for Iter<'_> {
    type Item = ValueId;

    fn next(&mut self) -> Option<ValueId> {
        while self.current == 0 {
            self.current = *self.words.get(self.next)?;
            self.next += 1;
        }
        let bit = self.current.trailing_zeros();
        self.current &= self.current - 1;
        Some(ValueId(((self.next - 1) * 64) as u32 + bit))
    }
}

/// Live-in and live-out sets, one per block.
#[derive(Debug, Clone)]
pub struct Liveness {
    live_in: Vec<LiveSet>,
    live_out: Vec<LiveSet>,
}

impl Liveness {
    /// Backward dataflow to a fixpoint.
    ///
    /// A block is summarised once as what it reads before defining (`gen`) and
    /// what it defines (`kill`), so each sweep is a few word-wise operations
    /// per edge: `in = gen | (out & !kill)`, `out` the union of the
    /// successors' `in` and the phi sources the block sends them.
    ///
    /// Reverse block order because a backward analysis converges fastest
    /// against the direction it flows; the loop runs to a fixpoint either way,
    /// so the order is a speed choice and not a correctness one.
    pub fn analyze(f: &Function, cfg: &CfgInfo) -> Self {
        let n = f.blocks.len();
        let universe = f.values.len();
        let empty = LiveSet::new(universe);

        let mut gen_set = vec![empty.clone(); n];
        let mut kill = vec![empty.clone(); n];
        for (b, blk) in f.blocks.iter().enumerate() {
            let (g, k) = (&mut gen_set[b], &mut kill[b]);
            g.extend(blk.term.uses());
            for ins in blk.instrs.iter().rev() {
                if let Some(d) = ins.dst() {
                    g.remove(d);
                    k.insert(d);
                }
                g.extend(ins.uses());
            }
            // A phi's destination is defined at block entry, so it is not
            // live-in.
            for phi in &blk.phis {
                g.remove(phi.dst);
                k.insert(phi.dst);
            }
        }

        // The phi sources a block sends along its edges. A successor's
        // live-in already excludes its own phi destinations, which are
        // defined there rather than arriving from here.
        let mut sent = vec![empty.clone(); n];
        for (b, succs) in cfg.succs.iter().enumerate().take(n) {
            for &s in succs {
                for phi in &f.blocks[s.idx()].phis {
                    for &(pred, v) in &phi.incoming {
                        if pred.idx() == b {
                            sent[b].insert(v);
                        }
                    }
                }
            }
        }

        let mut live_in = vec![empty.clone(); n];
        let mut live_out = vec![empty.clone(); n];
        let mut out = empty.clone();
        let mut inn = empty;

        let mut changed = true;
        while changed {
            changed = false;
            for b in (0..n).rev() {
                out.assign(&sent[b]);
                for &s in &cfg.succs[b] {
                    out.union_with(&live_in[s.idx()]);
                }
                inn.assign(&out);
                inn.subtract(&kill[b]);
                inn.union_with(&gen_set[b]);

                if inn != live_in[b] || out != live_out[b] {
                    live_in[b].assign(&inn);
                    live_out[b].assign(&out);
                    changed = true;
                }
            }
        }

        Liveness { live_in, live_out }
    }

    /// Values live on entry to `b`, i.e. defined before it and read at or
    /// after it. This is the set an OSR entry at `b` has to be handed.
    pub fn live_in(&self, b: BlockId) -> &LiveSet {
        &self.live_in[b.idx()]
    }

    /// Values live on exit from `b`.
    pub fn live_out(&self, b: BlockId) -> &LiveSet {
        &self.live_out[b.idx()]
    }
}
