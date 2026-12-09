//! `try` and `catch`: the functions are lowered, and they verify as lowered and after the
//! passes, which is where a trap region that is not closed, or a block that names the wrong
//! handler, shows. What they print is checked on the engines, in the `ash_nair_hl` tests.

mod common;

use air::v2::ir::{Function, Instr, Terminator};
use air::v2::passes::OptLevel;
use air::v2::verify::verify;
use ash_nair::info::{NairModule, optimize};
use ash_nair::lower::Module;
use ash_tast::Tast;

fn traps(f: &Function) -> usize {
    f.blocks
        .iter()
        .filter(|b| matches!(b.term, Terminator::Trap { .. }))
        .count()
}

fn end_traps(f: &Function) -> usize {
    f.blocks
        .iter()
        .flat_map(|b| b.instrs.iter())
        .filter(|i| matches!(i, Instr::EndTrap { .. }))
        .count()
}

#[test]
fn try_regions_are_balanced_and_survive_the_passes() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_NATIVE to a haxe with the ash_tast plugin built");
        return;
    };
    let bytes = common::export(&compiler, "tests/trycatch", "trycatch");
    let tast = Tast::parse(&bytes).expect("a valid TAST file");
    let mut module = Module::new(tast);
    let class = module.types.class_id("Main").expect("the class");
    let names = [
        "plain",
        "written",
        "value",
        "loop",
        "nested",
        "returnInLoop",
    ];
    let entries: Vec<u32> = names
        .iter()
        .map(|n| module.types.declared_field(class, n).expect("a function"))
        .collect();
    let done = module.lower_all(&entries).expect("the program lowers");
    for l in &done {
        verify(&l.function)
            .unwrap_or_else(|e| panic!("{} does not verify: {e}\n{}", l.name, l.function.dump()));
    }
    let of = |name: &str| {
        &done
            .iter()
            .find(|l| l.name == format!("Main.{name}"))
            .unwrap()
            .function
    };
    // one region for each try, and one way out of it for each way the body ends
    assert_eq!(traps(of("plain")), 1);
    assert_eq!(traps(of("nested")), 2);
    // `plain` leaves its region by the return and by falling off the end
    assert_eq!(end_traps(of("plain")), 1);
    // a break, a continue and the end of the body each close the region
    assert_eq!(traps(of("loop")), 1);
    assert_eq!(end_traps(of("loop")), 3);
    // the local the body assigns is in memory
    assert!(!of("written").cells.is_empty());

    let info = NairModule::new(&module, &done);
    for level in [OptLevel::O2, OptLevel::O3] {
        for l in &done {
            let mut f = l.function.clone().with_findex(l.findex as usize);
            optimize(&info, &mut f, level, false).expect("the passes run");
            verify(&f).unwrap_or_else(|e| {
                panic!("{} after {level:?}: {e}\n{}", l.name, f.dump());
            });
        }
    }
}

#[test]
fn typed_catches_ask_the_class_value_and_raise_again() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_NATIVE to a haxe with the ash_tast plugin built");
        return;
    };
    let bytes = common::export(&compiler, "tests/typed_catch", "typed_catch");
    let tast = Tast::parse(&bytes).expect("a valid TAST file");
    let mut module = Module::new(tast);
    let class = module.types.class_id("Main").expect("the class");
    let field = module.types.declared_field(class, "typed").expect("typed");
    // the function alone: the std's `isOfType`, which the compiler's own catch of a thrown value
    // calls, is lowered with the switch it has
    let lowered = module.lower_field(field).expect("typed lowers");
    verify(&lowered.function).unwrap_or_else(|e| {
        panic!("typed does not verify: {e}\n{}", lowered.function.dump());
    });
    let f = &lowered.function;
    let rethrows = f
        .blocks
        .iter()
        .filter(|b| matches!(b.term, Terminator::Rethrow { .. }))
        .count();
    // a thrown value that no catch takes, and the rethrow of the compiler's own catch
    assert!(rethrows >= 1, "{}", f.dump());
    // each catch of a class asks `check`: MyErr, String, and the compiler's ValueException
    let checks = f
        .blocks
        .iter()
        .flat_map(|b| b.instrs.iter())
        .filter(|i| matches!(i, Instr::Call { .. } | Instr::CallMethod { .. }))
        .count();
    assert!(checks >= 3, "{}", f.dump());
}
