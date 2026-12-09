//! What the typed program adds to the AIR reaches the engines. The same function goes through
//! the optimizer the engines use, over a program built with the facts the lowering attached and
//! over one built without them, and the loop it contains is read: with the call summary, the
//! load of `limit` leaves the loop, and without it the call keeps the load there.
//!
//! Needs the Haxe with the `ash_tast` plugin (`ASH_HAXE_NATIVE`). Skipped without it.

mod common;

use air::v2::analysis::{CfgInfo, LoopForest};
use air::v2::ir::{Function, Instr};
use ash_core::air_pipeline::{
    AirConfigKey, AshModule, CalleeView, install_overlay, optimized_with_config,
};
use ash_nair::lower::Module;
use ash_tast::Tast;
use std::sync::Arc;

/// The reads of a field inside any loop of `f`.
fn loads_in_loops(f: &Function) -> usize {
    let cfg = CfgInfo::build(f);
    let forest = LoopForest::analyze(f, &cfg);
    let mut in_loop = std::collections::HashSet::new();
    for l in forest.innermost_first() {
        in_loop.extend(forest.get(l).blocks.iter().copied());
    }
    in_loop
        .iter()
        .flat_map(|b| f.blocks[b.idx()].instrs.iter())
        .filter(|i| matches!(i, Instr::FieldGet { .. }))
        .count()
}

/// The loads in the loops of `Acc.run`, as the engines' optimizer leaves them, for a program
/// built with the facts or without.
fn loads_left(bytes: &[u8], facts: bool) -> usize {
    let tast = Tast::parse(bytes).expect("a valid TAST file");
    let mut module = Module::new(tast);
    let acc = module.types.class_id("Acc").expect("the class");
    let run = module.types.declared_field(acc, "run").expect("Acc.run");
    let lowered = module.lower_all(&[run]).expect("the program lowers");
    let findex = lowered.iter().find(|l| l.name == "Acc.run").unwrap().findex;
    let program = ash_nair_hl::program_with(&module, &lowered, findex, facts).expect("a program");
    let bytecode = Arc::new(program.bytecode);
    let _overlay = install_overlay(&bytecode, program.module.clone());
    let engines = AshModule::new(&bytecode);
    let f = bytecode
        .functions
        .iter()
        .find(|f| f.findex == findex as i32)
        .unwrap();
    // no inlining, so that what the call is known to write is what decides
    let key = AirConfigKey {
        callees: CalleeView::None,
        ..AirConfigKey::standard()
    };
    let optimized = optimized_with_config(&engines.view(CalleeView::None), f, key)
        .unwrap_or_else(|e| panic!("the passes: {e:?}"));
    loads_in_loops(&optimized.ir)
}

#[test]
fn the_facts_of_the_front_end_change_what_the_engines_optimizer_does() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_NATIVE to a haxe with the ash_tast plugin built");
        return;
    };
    let bytes = common::export(&compiler, "tests/objects", "facts");
    assert_eq!(
        loads_left(&bytes, false),
        1,
        "the call keeps `limit` in the loop"
    );
    assert_eq!(
        loads_left(&bytes, true),
        0,
        "its summary lets the load leave"
    );
}
