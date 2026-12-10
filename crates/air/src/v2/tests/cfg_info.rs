//! `CfgInfo` against the formulation it replaced: successors per block, predecessors from them, and
//! a dominator tree over a copy of the graph in the v1 shape.

use super::*;
use crate::cfg::{BasicBlock, CFG};
use crate::dominance::DominatorTree;

struct Old {
    succs: Vec<Vec<BlockId>>,
    preds: Vec<Vec<BlockId>>,
    dom: DominatorTree,
}

fn old(f: &Function) -> Old {
    let n = f.blocks.len();
    let succs: Vec<Vec<BlockId>> = (0..n)
        .map(|b| {
            let blk = &f.blocks[b];
            let mut out: Vec<BlockId> = Vec::new();
            for s in blk.term.successors() {
                if !out.contains(&s) {
                    out.push(s);
                }
            }
            if let Some(h) = blk.handler
                && f.block_may_throw(BlockId(b as u32))
                && !out.contains(&h)
            {
                out.push(h);
            }
            out
        })
        .collect();
    let mut preds: Vec<Vec<BlockId>> = vec![vec![]; n];
    for (b, ss) in succs.iter().enumerate() {
        for s in ss {
            if !preds[s.idx()].contains(&BlockId(b as u32)) {
                preds[s.idx()].push(BlockId(b as u32));
            }
        }
    }
    let blocks = (0..n)
        .map(|id| BasicBlock {
            id,
            start: 0,
            end: 0,
            successors: succs[id].iter().map(|s| s.idx()).collect(),
            predecessors: preds[id].iter().map(|p| p.idx()).collect(),
        })
        .collect();
    let dom = DominatorTree::build(&CFG {
        blocks,
        block_of: vec![],
    });
    Old { succs, preds, dom }
}

fn assert_same(name: &str, f: &Function) {
    let want = old(f);
    let got = CfgInfo::build(f);
    assert_eq!(got.succs, want.succs, "{name}: successors\n{}", f.dump());
    assert_eq!(got.preds, want.preds, "{name}: predecessors\n{}", f.dump());
    assert_eq!(f.preds(), want.preds, "{name}: Function::preds");
    assert_eq!(got.dom.idom, want.dom.idom, "{name}: idom");
    assert_eq!(
        got.dom.dom_children, want.dom.dom_children,
        "{name}: dom_children"
    );
    assert_eq!(got.dom.rpo, want.dom.rpo, "{name}: rpo");
    assert_eq!(
        got.dom.rpo_number, want.dom.rpo_number,
        "{name}: rpo_number"
    );
    assert_eq!(
        got.frontiers(),
        &want.dom.dom_frontier[..],
        "{name}: frontiers"
    );
}

#[test]
fn matches_the_formulation_it_replaced_on_every_fixture() {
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
        ("sroa_in_trap", fix_sroa_in_trap()),
        ("widen", widen_fixture()),
        ("widen_reduction", widen_reduction_fixture()),
    ];
    let mut compared = 0;
    for (name, (ops, tys)) in fixtures {
        let f = lower(&ops, &tys).unwrap_or_else(|e| panic!("{name}: lower: {e}"));
        assert_same(name, &f);
        let mut g = f.clone();
        PassManager::new(OptLevel::O3)
            .run(&mut g)
            .unwrap_or_else(|e| panic!("{name}: passes: {e}"));
        assert_same(&format!("{name} at O3"), &g);
        compared += 2;
    }
    assert!(compared >= 40);
}

#[test]
fn a_function_with_no_blocks_has_no_graph() {
    let f = empty_func(vec![]);
    let mut f = f;
    f.blocks.clear();
    let cfg = CfgInfo::build(&f);
    assert!(cfg.succs.is_empty() && cfg.preds.is_empty() && cfg.frontiers().is_empty());
}

#[test]
fn successor_lists_are_compared_without_building_them() {
    for (name, (ops, tys)) in [
        ("diamond", fix_diamond()),
        ("switch", fix_switch()),
        ("trap", fix_trap()),
        ("nested_traps", fix_nested_traps()),
        ("nested_loops", fix_nested_loops()),
    ] {
        let f = lower(&ops, &tys).unwrap();
        for b in 0..f.blocks.len() {
            let id = BlockId(b as u32);
            let list = f.succ_blocks(id);
            assert!(f.succ_blocks_are(id, &list), "{name}: b{b}");
            // One fewer, one more, and one swapped for another block all differ.
            if !list.is_empty() {
                assert!(!f.succ_blocks_are(id, &list[1..]), "{name}: b{b} shorter");
                let mut other = list.clone();
                other[0] = BlockId(other[0].0 + f.blocks.len() as u32);
                assert!(!f.succ_blocks_are(id, &other), "{name}: b{b} changed");
            }
            let mut longer = list.clone();
            longer.push(BlockId(f.blocks.len() as u32));
            assert!(!f.succ_blocks_are(id, &longer), "{name}: b{b} longer");
        }
    }
}

#[test]
fn the_shared_graph_is_reused_until_the_graph_changes() {
    let (ops, tys) = fix_diamond();
    let mut f = lower(&ops, &tys).unwrap();
    CfgInfo::forget_shared();
    let first = CfgInfo::shared(&f);
    // The same graph, even after the function's instructions change.
    f.blocks[0].instrs.clear();
    let second = CfgInfo::shared(&f);
    assert!(std::rc::Rc::ptr_eq(&first, &second));
    // A different branch target is a different graph.
    let n = f.blocks.len();
    let moved = f
        .blocks
        .iter_mut()
        .find_map(|b| match &mut b.term {
            Terminator::CondJump { if_false, .. } => Some(if_false),
            _ => None,
        })
        .expect("the diamond branches");
    *moved = BlockId(((moved.0 as usize + 1) % n) as u32);
    let third = CfgInfo::shared(&f);
    assert!(!std::rc::Rc::ptr_eq(&second, &third));
    assert_eq!(third.succs, CfgInfo::build(&f).succs);
    CfgInfo::forget_shared();
}
