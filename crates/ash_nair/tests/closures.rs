//! Function expressions, functions used as values, and calls of function values. The functions
//! are lowered, verified, run in the reference interpreter, and run again after the passes.

mod common;

use std::collections::HashMap;

use air::v2::ir::{Function, Instr};
use air::v2::passes::OptLevel;
use air::v2::verify::verify;
use ash_nair::eval::{Heap, Program, Val, run_in};
use ash_nair::hl::HlType;
use ash_nair::info::{NairModule, optimize};
use ash_nair::lower::{Lowered, Module};
use ash_tast::Tast;

fn by_name<'l>(done: &'l [Lowered], name: &str) -> &'l Lowered {
    done.iter()
        .find(|l| l.name == name)
        .unwrap_or_else(|| panic!("{name} was lowered"))
}

fn count(f: &Function, pred: impl Fn(&Instr) -> bool) -> usize {
    f.blocks
        .iter()
        .flat_map(|b| b.instrs.iter())
        .filter(|i| pred(i))
        .count()
}

#[test]
fn closures_capture_what_they_use_and_are_called_as_values() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_NATIVE to a haxe with the ash_tast plugin built");
        return;
    };
    let bytes = common::export(&compiler, "tests/closures", "closures");
    let tast = Tast::parse(&bytes).expect("a valid TAST file");
    let mut module = Module::new(tast);

    let wanted = [
        ("Main", "noCapture"),
        ("Main", "oneInt"),
        ("Main", "two"),
        ("Main", "oneObject"),
        ("Main", "maker"),
        ("Main", "useMaker"),
        ("Main", "viaStatic"),
        ("Main", "nested"),
        ("Main", "shared"),
        ("Main", "method"),
        ("Main", "methodOf"),
        ("Main", "field"),
        ("Main", "callResult"),
    ];
    let entries: Vec<u32> = wanted
        .iter()
        .map(|(class, name)| {
            let c = module
                .types
                .class_id(class)
                .unwrap_or_else(|| panic!("{class}"));
            module
                .types
                .declared_field(c, name)
                .unwrap_or_else(|| panic!("{class}.{name}"))
        })
        .collect();
    let done = module.lower_all(&entries).expect("the program lowers");
    for l in &done {
        verify(&l.function)
            .unwrap_or_else(|e| panic!("{} does not verify: {e}\n{}", l.name, l.function.dump()));
    }

    // what each shape of capture lowers to
    let static_closures = |name: &str| {
        count(&by_name(&done, name).function, |i| {
            matches!(i, Instr::StaticClosure { .. })
        })
    };
    let environments = |name: &str| {
        count(&by_name(&done, name).function, |i| {
            matches!(i, Instr::EnumAlloc { .. })
        })
    };
    let bound = |name: &str| {
        count(&by_name(&done, name).function, |i| {
            matches!(i, Instr::InstanceClosure { .. })
        })
    };
    assert_eq!(static_closures("Main.noCapture"), 1);
    assert_eq!(environments("Main.noCapture"), 0);
    assert_eq!(environments("Main.oneInt"), 1);
    assert_eq!(environments("Main.two"), 1);
    // an object is bound directly, with no environment around it
    assert_eq!(environments("Main.oneObject"), 0);
    assert_eq!(bound("Main.oneObject"), 1);
    assert_eq!(static_closures("Main.viaStatic"), 1);
    // the environments a function makes and its closures make, from that function alone
    let environments_from = |class: &str, name: &str| {
        let mut alone = Module::new(tast);
        let c = alone.types.class_id(class).unwrap();
        let entry = alone.types.declared_field(c, name).unwrap();
        let lowered = alone.lower_all(&[entry]).expect("the function lowers");
        lowered
            .iter()
            .map(|l| count(&l.function, |i| matches!(i, Instr::EnumAlloc { .. })))
            .sum::<usize>()
    };
    // `g` takes `a`, `b` and `x`, and `x` is not in the environment of `f`, so `g` has its own
    assert_eq!(environments_from("Main", "nested"), 2);
    // `g` takes only `a`, which the environment of `f` holds, so it uses that one
    assert_eq!(environments_from("Main", "shared"), 1);
    // `get` is overridden, so the object's method table says which function is bound
    assert_eq!(
        count(&by_name(&done, "Box.getter").function, |i| {
            matches!(i, Instr::VirtualClosure { .. })
        }),
        1
    );

    let run = |what: &str, functions: HashMap<usize, &Function>| {
        let program = Program::new(functions, &module.ints, &module.floats, &module.types.table)
            .with_strings(&module.strings)
            .with_constants(&module.constants)
            .with_natives(&module.natives);
        let mut heap = Heap::default();
        let findex = |name: &str| by_name(&done, name).findex as usize;
        let find_type = |name: &str| {
            module
                .types
                .table
                .types
                .iter()
                .position(
                    |t| matches!(t, HlType::Obj(o) if module.types.table.objs[*o].name == name),
                )
                .unwrap_or_else(|| panic!("a type {name}"))
        };
        let (box_ty, sub_ty) = (find_type("Box"), find_type("Sub"));
        let at = |ty: usize, name: &str| module.types.slot_in(ty, name).unwrap().index as usize;
        let (n_at, cb_at) = (at(box_ty, "n"), at(box_ty, "cb"));
        let make = |heap: &mut Heap, ty: usize, n: i32| {
            heap.object(&program, ty, &[(n_at, Val::I(n))]).unwrap()
        };
        let call = |heap: &mut Heap, name: &str, args: &[Val]| {
            run_in(&program, findex(name), args, heap)
                .unwrap_or_else(|e| panic!("{what}: {name}: {e}"))
        };

        assert_eq!(call(&mut heap, "Main.noCapture", &[]), Val::I(42), "{what}");
        assert_eq!(call(&mut heap, "Main.oneInt", &[]), Val::I(15), "{what}");
        assert_eq!(
            call(&mut heap, "Main.two", &[Val::I(3), Val::F(0.5)]),
            Val::F(4.5),
            "{what}"
        );
        let b = make(&mut heap, box_ty, 7);
        assert_eq!(call(&mut heap, "Main.oneObject", &[b]), Val::I(7), "{what}");
        assert_eq!(
            call(&mut heap, "Main.useMaker", &[]),
            Val::I(1314),
            "{what}"
        );
        assert_eq!(call(&mut heap, "Main.viaStatic", &[]), Val::I(81), "{what}");
        assert_eq!(
            call(&mut heap, "Main.nested", &[Val::I(10), Val::I(20)]),
            Val::I(33),
            "{what}"
        );
        assert_eq!(
            call(&mut heap, "Main.shared", &[Val::I(10), Val::I(20)]),
            Val::I(32),
            "{what}"
        );
        // the same closure code, on an object and on one of a subclass
        assert_eq!(call(&mut heap, "Main.method", &[b]), Val::I(7), "{what}");
        let s = make(&mut heap, sub_ty, 7);
        assert_eq!(call(&mut heap, "Main.method", &[s]), Val::I(107), "{what}");
        assert_eq!(
            call(&mut heap, "Main.methodOf", &[s]),
            Val::I(107),
            "{what}"
        );
        assert_eq!(
            call(&mut heap, "Main.field", &[b, Val::I(5)]),
            Val::I(12),
            "{what}"
        );
        assert!(
            heap.field(b, cb_at).is_some_and(|v| v != Val::Void),
            "{what}"
        );
        assert_eq!(
            call(&mut heap, "Main.callResult", &[Val::I(5)]),
            Val::I(12),
            "{what}"
        );
    };
    run(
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
            optimized.push((l.findex as usize, f));
        }
        run(
            &format!("after {level:?}"),
            optimized.iter().map(|(i, f)| (*i, f)).collect(),
        );
    }
}
