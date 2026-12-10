//! The bitset liveness against the plain set-per-block formulation it replaced, and the set type
//! itself.

use std::collections::BTreeSet;

use super::*;
use crate::v2::liveness::{LiveSet, Liveness};

/// Per block live-in and live-out, by running every block's whole transfer function to a fixpoint
/// over ordered sets.
fn reference(f: &Function, cfg: &CfgInfo) -> (Vec<BTreeSet<ValueId>>, Vec<BTreeSet<ValueId>>) {
    let n = f.blocks.len();
    let mut live_in: Vec<BTreeSet<ValueId>> = vec![BTreeSet::new(); n];
    let mut live_out: Vec<BTreeSet<ValueId>> = vec![BTreeSet::new(); n];
    let mut changed = true;
    while changed {
        changed = false;
        for b in (0..n).rev() {
            let mut out = BTreeSet::new();
            for &s in &cfg.succs[b] {
                out.extend(live_in[s.idx()].iter().copied());
                for phi in &f.blocks[s.idx()].phis {
                    for &(pred, v) in &phi.incoming {
                        if pred.idx() == b {
                            out.insert(v);
                        }
                    }
                }
            }
            let mut live = out.clone();
            live.extend(f.blocks[b].term.uses());
            for ins in f.blocks[b].instrs.iter().rev() {
                if let Some(d) = ins.dst() {
                    live.remove(&d);
                }
                live.extend(ins.uses());
            }
            for phi in &f.blocks[b].phis {
                live.remove(&phi.dst);
            }
            if live != live_in[b] || out != live_out[b] {
                live_in[b] = live;
                live_out[b] = out;
                changed = true;
            }
        }
    }
    (live_in, live_out)
}

fn assert_same(name: &str, f: &Function) {
    let cfg = CfgInfo::build(f);
    let live = Liveness::analyze(f, &cfg);
    let (want_in, want_out) = reference(f, &cfg);
    for b in 0..f.blocks.len() {
        let id = BlockId(b as u32);
        let got_in: Vec<ValueId> = live.live_in(id).iter().collect();
        let got_out: Vec<ValueId> = live.live_out(id).iter().collect();
        assert_eq!(
            got_in,
            want_in[b].iter().copied().collect::<Vec<_>>(),
            "{name}: live-in of b{b}\n{}",
            f.dump()
        );
        assert_eq!(
            got_out,
            want_out[b].iter().copied().collect::<Vec<_>>(),
            "{name}: live-out of b{b}\n{}",
            f.dump()
        );
    }
}

#[test]
fn matches_the_set_per_block_formulation_on_every_fixture() {
    let fixtures: Vec<(&str, (Vec<Opcode>, Vec<TypeRef>))> = vec![
        ("straight_line", fix_straight_line()),
        ("diamond", fix_diamond()),
        ("loop", fix_loop()),
        ("loop_no_label", fix_loop_no_label()),
        ("loop_invariant", fix_loop_invariant()),
        ("switch", fix_switch()),
        ("trap", fix_trap()),
        ("nested_traps", fix_nested_traps()),
        ("multi_endtrap", fix_multi_endtrap()),
        ("incr", fix_incr()),
        ("ref", fix_ref()),
        ("setenumfield", fix_setenumfield()),
        ("swap_loop", fix_swap_loop()),
        ("rotate_loop", fix_rotate_loop()),
        ("chain_loop", fix_chain_loop()),
        ("nested_loops", fix_nested_loops()),
        ("calls_natives", fix_calls_natives()),
        ("tail_sum", fix_tail_sum()),
        ("tail_swap", fix_tail_swap()),
        ("tail_in_trap", fix_tail_in_trap()),
        ("sroa_local_object", fix_sroa_local_object()),
        ("sroa_merged_field", fix_sroa_merged_field()),
        ("sroa_in_trap", fix_sroa_in_trap()),
        ("widen", widen_fixture()),
        ("widen_reduction", widen_reduction_fixture()),
    ];
    let mut compared = 0;
    for (name, (ops, tys)) in fixtures {
        let f = lower(&ops, &tys).unwrap_or_else(|e| panic!("{name}: lower: {e}"));
        assert_same(name, &f);
        compared += 1;
        // After the passes, which leave phis and cells in other shapes.
        let mut g = f.clone();
        PassManager::new(OptLevel::O3)
            .run(&mut g)
            .unwrap_or_else(|e| panic!("{name}: passes: {e}"));
        assert_same(&format!("{name} at O3"), &g);
        compared += 1;
    }
    assert!(compared >= 50);
}

#[test]
fn set_members_come_back_in_id_order_across_word_boundaries() {
    let ids = [0u32, 1, 63, 64, 65, 127, 128, 1000, 4095];
    let mut set = LiveSet::new(4096);
    for &i in ids.iter().rev() {
        assert!(set.insert(ValueId(i)));
        assert!(!set.insert(ValueId(i)));
    }
    assert_eq!(set.iter().map(|v| v.0).collect::<Vec<_>>(), ids);
    assert_eq!(set.len(), ids.len());
    assert!(set.contains(ValueId(64)) && !set.contains(ValueId(66)));
    assert!(set.remove(ValueId(64)) && !set.remove(ValueId(64)));
    assert!(!set.contains(ValueId(64)));
    assert!(!set.contains(ValueId(9000)));
    assert!(!set.remove(ValueId(9000)));
    set.clear();
    assert!(set.is_empty() && set.iter().next().is_none());
}

#[test]
fn sets_compare_by_members_and_grow_on_insert() {
    let mut small = LiveSet::new(8);
    let mut large = LiveSet::new(512);
    assert_eq!(small, large);
    small.insert(ValueId(3));
    assert_ne!(small, large);
    large.insert(ValueId(3));
    assert_eq!(small, large);
    large.insert(ValueId(300));
    assert_ne!(small, large);
    small.insert(ValueId(300));
    assert_eq!(small, large);
    let collected: LiveSet = [ValueId(9), ValueId(2)].into_iter().collect();
    assert_eq!(
        collected.iter().map(|v| v.0).collect::<Vec<_>>(),
        vec![2, 9]
    );
}
