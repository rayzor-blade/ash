//! Calls on a receiver typed as an interface. A local that is declared holding one object and
//! never assigned again calls that object's class directly, when no subclass overrides the
//! method; any other receiver is called through the interface's method slot.

mod common;

use air::v2::FxHashMap;
use air::v2::ir::{CastKind, Function, Instr};
use air::v2::passes::OptLevel;
use air::v2::verify::verify;
use ash_nair::eval::{Program, Val, run};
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

fn slot_calls(f: &Function) -> usize {
    count(f, |i| matches!(i, Instr::CallMethod { .. }))
}

#[test]
fn an_interface_call_is_direct_when_the_object_is_known_and_a_slot_call_otherwise() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_HOME to a Haxe compiler bundle");
        return;
    };
    let bytes = common::export(&compiler, "tests/interfaces", "interfaces");
    let tast = Tast::parse(&bytes).expect("a valid TAST file");
    let mut module = Module::new(tast);
    let class = module.types.class_id("Main").expect("the class");
    let entries: Vec<u32> = ["once", "looped", "again", "param", "overridden", "keyed"]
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

    let calls = |name: &str| slot_calls(&by_name(&done, name).function);
    assert_eq!(calls("Main.once"), 0);
    assert_eq!(calls("Main.looped"), 0);
    assert_eq!(calls("Main.again"), 1);
    assert_eq!(calls("Main.param"), 1);
    assert_eq!(calls("Main.overridden"), 1);
    // only the iterator's hasNext and next are left: keys and get of the map are direct
    assert_eq!(calls("Main.keyed"), 2);

    let check = |what: &str, functions: FxHashMap<usize, &Function>| {
        let program = Program::new(functions, &module.ints, &module.floats, &module.types.table);
        let findex = |name: &str| by_name(&done, name).findex as usize;
        assert_eq!(
            run(&program, findex("Main.once"), &[Val::I(5)]),
            Ok(Val::I(6)),
            "{what}"
        );
        assert_eq!(
            run(&program, findex("Main.looped"), &[Val::I(4)]),
            Ok(Val::I(4)),
            "{what}"
        );
    };
    check(
        "as lowered",
        done.iter()
            .map(|l| (l.findex as usize, &l.function))
            .collect(),
    );

    let info = NairModule::new(&module, &done);
    for level in [OptLevel::O2, OptLevel::O3] {
        let mut optimized: Vec<(usize, Function)> = Vec::new();
        for l in &done {
            let mut f = l.function.clone().with_findex(l.findex as usize);
            optimize(&info, &mut f, level, false).expect("the passes run");
            verify(&f).unwrap_or_else(|e| panic!("{} after {level:?}: {e}", l.name));
            if matches!(l.name.as_str(), "Main.once" | "Main.looped") {
                // the proxy nothing reads is gone
                assert_eq!(
                    count(&f, |i| matches!(
                        i,
                        Instr::Cast {
                            kind: CastKind::ToVirtual,
                            ..
                        }
                    )),
                    0,
                    "{} after {level:?}",
                    l.name
                );
            }
            optimized.push((l.findex as usize, f));
        }
        check(
            &format!("after {level:?}"),
            optimized.iter().map(|(i, f)| (*i, f)).collect(),
        );
    }
}
