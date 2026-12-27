//! `get` of a string map of `Int`: the runtime reads the integer, and the answer is a null or a
//! box in the two arms of a branch. A caller that only tests it for null or reads it as an
//! integer is left with no box after the AIR passes; one that hands it on keeps the box.

mod common;

use air::v2::ir::{CastKind, Function, Instr};
use air::v2::passes::OptLevel;
use air::v2::verify::verify;
use ash_nair::info::{NairModule, optimize};
use ash_nair::lower::{Lowered, Module};
use ash_tast::Tast;

fn by_name<'l>(done: &'l [Lowered], name: &str) -> &'l Lowered {
    done.iter()
        .find(|l| l.name == name)
        .unwrap_or_else(|| panic!("{name} was lowered"))
}

fn count(f: &Function, wanted: impl Fn(&Instr) -> bool) -> usize {
    f.blocks
        .iter()
        .flat_map(|b| b.instrs.iter())
        .filter(|i| wanted(i))
        .count()
}

fn boxes(f: &Function) -> usize {
    count(f, |i| {
        matches!(
            i,
            Instr::Cast {
                kind: CastKind::ToDyn,
                ..
            }
        )
    })
}

fn dynamic_reads(f: &Function) -> usize {
    count(f, |i| {
        matches!(
            i,
            Instr::Cast {
                kind: CastKind::SafeCast,
                ..
            } | Instr::Null { .. }
        )
    })
}

#[test]
fn the_box_of_a_string_map_get_is_gone_when_it_is_only_tested_and_read() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_HOME to a Haxe compiler bundle");
        return;
    };
    let bytes = common::export(&compiler, "tests/maps", "maps");
    let tast = Tast::parse(&bytes).expect("a valid TAST file");
    let mut module = Module::new(tast);
    let class = module.types.class_id("Main").expect("the class");
    let entries: Vec<u32> = ["bump", "present", "value", "kept", "text"]
        .iter()
        .map(|n| {
            module
                .types
                .declared_field(class, n)
                .unwrap_or_else(|| panic!("Main.{n}"))
        })
        .collect();
    let done = module.lower_all(&entries).expect("the program lowers");
    for l in &done {
        verify(&l.function)
            .unwrap_or_else(|e| panic!("{} does not verify: {e}\n{}", l.name, l.function.dump()));
    }
    if std::env::var("ASH_NAIR_DUMP").is_ok() {
        for l in &done {
            eprintln!("== {}\n{}", l.name, l.function.dump());
        }
    }

    // the integer comes back through a reference to a cell, once, in the Int maps only
    let reads = |name: &str| {
        count(&by_name(&done, name).function, |i| {
            matches!(i, Instr::CellRef { .. })
        })
    };
    for name in ["Main.bump", "Main.present", "Main.value", "Main.kept"] {
        assert_eq!(reads(name), 1, "{name}");
    }
    assert_eq!(reads("Main.text"), 0);

    let info = NairModule::new(&module, &done);
    // the pass that carries a nullable integer unboxed is part of O3
    for level in [OptLevel::O3] {
        let optimized = |name: &str| -> Function {
            let l = by_name(&done, name);
            let mut f = l.function.clone().with_findex(l.findex as usize);
            optimize(&info, &mut f, level, false).expect("the passes run");
            verify(&f).unwrap_or_else(|e| panic!("{name} after {level:?}: {e}\n{}", f.dump()));
            f
        };
        // the set still boxes its value; the get leaves none
        let bump = optimized("Main.bump");
        assert_eq!(boxes(&bump), 1, "{level:?}\n{}", bump.dump());
        assert_eq!(dynamic_reads(&bump), 0, "{level:?}\n{}", bump.dump());
        for name in ["Main.present", "Main.value"] {
            let f = optimized(name);
            assert_eq!(boxes(&f), 0, "{name} {level:?}\n{}", f.dump());
            assert_eq!(dynamic_reads(&f), 0, "{name} {level:?}\n{}", f.dump());
        }
        // handed on, the answer is the box
        let kept = optimized("Main.kept");
        assert_eq!(boxes(&kept), 1, "{level:?}\n{}", kept.dump());
    }
}
