//! The OCaml exporter in the compiler writes the same program as the Haxe exporter: every
//! function has the same text, and the entry is the same function.
//!
//! Needs the Haxe compiler bundle (`ASH_HAXE_HOME`, an unpacked bundle from
//! `scripts/package_haxe_bundle.sh`). Skipped without it.

use std::path::PathBuf;

use ash_haxe::Compiler;

use zerocopy::little_endian::U32;

use ash_tast::dump::Dumper;
use ash_tast::format::*;
use ash_tast::{Stack, Tast};

fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
}

/// The bundle `ASH_HAXE_HOME` names. A path that is not a bundle fails the test run: it is not a
/// reason to skip.
fn native_haxe() -> Option<Compiler> {
    Compiler::from_env().unwrap_or_else(|e| panic!("ASH_HAXE_HOME: {e}"))
}

fn export(haxe: &Compiler, init: &[&str], out: &std::path::Path, extra: &[&str]) {
    export_in("tests/export", haxe, init, out, extra)
}

/// Compiles `dir`'s `Main` with `--no-output` and the arguments `init`, `OUT` standing for `out`.
fn export_in(dir: &str, haxe: &Compiler, init: &[&str], out: &std::path::Path, extra: &[&str]) {
    let root = root();
    let output = haxe
        .command()
        .arg("-cp")
        .arg(root.join("haxe"))
        .arg("-cp")
        .arg(root.join(dir))
        .args(
            init.iter()
                .map(|a| a.replace("OUT", &out.display().to_string())),
        )
        // what `ash run` builds with: the native flags define it, so the Haxe exporter's run does too
        .args(["-D", "retain-untyped-meta"])
        .args(extra)
        .args(["-main", "Main", "--hl", "unused.hl", "--no-output"])
        .output()
        .expect("run haxe");
    assert!(
        output.status.success(),
        "haxe failed:\n{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn the_native_writer_exports_the_same_program() {
    let Some(haxe) = native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_HOME to a Haxe compiler bundle");
        return;
    };
    let dir = std::env::temp_dir();
    let id = std::process::id();
    let (from_haxe, from_native) = (
        dir.join(format!("ash_tast_native_{id}_haxe.tast")),
        dir.join(format!("ash_tast_native_{id}_native.tast")),
    );
    export(
        &haxe,
        &["--macro", "ash.tast.Export.init(\"OUT\")"],
        &from_haxe,
        &[],
    );
    export(&haxe, &["--ash-tast-early", "OUT"], &from_native, &[]);

    let (a, b) = (
        std::fs::read(&from_haxe).unwrap(),
        std::fs::read(&from_native).unwrap(),
    );
    let _ = std::fs::remove_file(&from_haxe);
    let _ = std::fs::remove_file(&from_native);
    let one = Stack::parse(&[&a]).expect("the Haxe export is valid");
    let two = Stack::parse(&[&b]).expect("the native export is valid");

    let expected = Dumper::new(&one).own_functions(0);
    let actual = Dumper::new(&two).own_functions(0);
    assert!(expected.len() > 100, "the program has its functions");
    let missing: Vec<_> = expected
        .keys()
        .filter(|k| !actual.contains_key(*k))
        .collect();
    let extra: Vec<_> = actual
        .keys()
        .filter(|k| !expected.contains_key(*k))
        .collect();
    assert!(
        missing.is_empty() && extra.is_empty(),
        "missing {missing:?}, extra {extra:?}"
    );
    for (key, text) in &expected {
        assert_eq!(&actual[key], text, "{key} differs");
    }

    let entry = |stack: &Stack| {
        let tast = &stack.layers()[0];
        Dumper::new(stack).function_text(0, tast.entry().expect("an entry") as usize)
    };
    assert_eq!(entry(&one), entry(&two));
}

/// `--ash-tast` writes the program after DCE and the type filters, which is what the HashLink
/// generator receives: smaller than the `--ash-tast-early` export, with field initializers already
/// moved into constructors.
#[test]
fn the_final_export_is_the_program_after_dce() {
    let Some(haxe) = native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_HOME to a Haxe compiler bundle");
        return;
    };
    let dir = std::env::temp_dir();
    let id = std::process::id();
    let (early, late) = (
        dir.join(format!("ash_tast_native_final_{id}_early.tast")),
        dir.join(format!("ash_tast_native_final_{id}_late.tast")),
    );
    let dce = ["-dce", "full"];
    export(&haxe, &["--ash-tast-early", "OUT"], &early, &dce);
    export(&haxe, &["--ash-tast", "OUT"], &late, &dce);
    let (a, b) = (
        std::fs::read(&early).unwrap(),
        std::fs::read(&late).unwrap(),
    );
    let _ = std::fs::remove_file(&early);
    let _ = std::fs::remove_file(&late);
    let (one, two) = (Tast::parse(&a).unwrap(), Tast::parse(&b).unwrap());

    assert!(two.entry().is_some(), "the final program has an entry");
    assert!(
        two.nodes().len() < one.nodes().len(),
        "DCE removed code: {} nodes against {}",
        two.nodes().len(),
        one.nodes().len()
    );
    let (early_fns, late_fns) = (
        Dumper::new(&Stack::parse(&[&a]).unwrap()).own_functions(0),
        Dumper::new(&Stack::parse(&[&b]).unwrap()).own_functions(0),
    );
    assert!(late_fns.len() < early_fns.len());
    assert!(late_fns.len() > 100, "the program keeps what main reaches");
}

/// With `-D ash_tast_positions` both writers record the same positions, on the same nodes.
#[test]
fn the_native_writer_records_the_same_positions() {
    let Some(haxe) = native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_HOME to a Haxe compiler bundle");
        return;
    };
    let dir = std::env::temp_dir();
    let id = std::process::id();
    let (from_haxe, from_native) = (
        dir.join(format!("ash_tast_native_pos_{id}_haxe.tast")),
        dir.join(format!("ash_tast_native_pos_{id}_native.tast")),
    );
    let flags = ["-D", "ash_tast_positions"];
    export(
        &haxe,
        &["--macro", "ash.tast.Export.init(\"OUT\")"],
        &from_haxe,
        &flags,
    );
    export(&haxe, &["--ash-tast-early", "OUT"], &from_native, &flags);
    let (a, b) = (
        std::fs::read(&from_haxe).unwrap(),
        std::fs::read(&from_native).unwrap(),
    );
    let _ = std::fs::remove_file(&from_haxe);
    let _ = std::fs::remove_file(&from_native);
    let (one, two) = (Tast::parse(&a).unwrap(), Tast::parse(&b).unwrap());

    // The native exporter also writes what the Haxe exporter cannot reach (`__init__` blocks, metadata), so
    // the comparison is over the program's own file.
    let own = |t: &Tast, pos: U32| {
        t.opt_string(t.positions()[pos.get() as usize].file)
            .is_some_and(|f| f.ends_with("export/Main.hx"))
    };
    let spans = |t: &Tast| {
        let mut all: Vec<(u32, u32)> = t
            .positions()
            .iter()
            .enumerate()
            .filter(|(i, _)| own(t, U32::new(*i as u32)))
            .map(|(_, p)| (p.start.get(), p.end.get()))
            .collect();
        all.sort();
        all
    };
    assert!(!spans(&one).is_empty());
    assert_eq!(spans(&one), spans(&two));
    let placed = |t: &Tast| {
        t.nodes()
            .iter()
            .filter(|n| n.pos.get() != NONE && own(t, n.pos))
            .count()
    };
    assert_eq!(placed(&one), placed(&two));
}

/// A metadata argument as source text.
fn show(t: &Tast, n: &NodeRec) -> String {
    let join = |nodes: Vec<String>| nodes.join(", ");
    match n.kind {
        node_kind::CONST => match n.flags {
            const_kind::STRING => format!("{:?}", t.string(n.a.get())),
            const_kind::INT => (n.a.get() as i32).to_string(),
            const_kind::FLOAT => t.string(n.a.get()).to_owned(),
            const_kind::BOOL => (n.a.get() == 1).to_string(),
            const_kind::NULL => "null".to_owned(),
            other => panic!("constant kind {other}"),
        },
        node_kind::IDENT => t.string(n.a.get()).to_owned(),
        node_kind::ARRAY_DECL => {
            format!("[{}]", join(t.kids(n).iter().map(|k| show(t, k)).collect()))
        }
        node_kind::OBJECT_DECL => format!(
            "{{{}}}",
            join(
                t.kids(n)
                    .iter()
                    .map(|f| format!("{}: {}", t.string(f.a.get()), show(t, &t.kids(f)[0])))
                    .collect()
            )
        ),
        other => panic!("node kind {other}"),
    }
}

/// What the exporter writes beyond the code: the order, `__init__` blocks, declaration and
/// expression metadata, field flags, optional arguments, constraints, runtime metadata, defines
/// and resources.
#[test]
fn the_exporter_writes_what_the_lowering_reads() {
    let Some(haxe) = native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_HOME to a Haxe compiler bundle");
        return;
    };
    let out = std::env::temp_dir().join(format!(
        "ash_tast_native_content_{}.tast",
        std::process::id()
    ));
    let resource = format!("{}@hello", root().join("tests/native/hello.txt").display());
    export_in(
        "tests/native",
        &haxe,
        &["--ash-tast", "OUT"],
        &out,
        &["-D", "my_flag=value", "-resource", &resource],
    );
    let bytes = std::fs::read(&out).unwrap();
    let _ = std::fs::remove_file(&out);
    let t = Tast::parse(&bytes).expect("a valid file");

    let class_id = |name: &str| {
        t.classes()
            .iter()
            .position(|c| t.opt_string(c.name) == Some(name))
            .unwrap_or_else(|| panic!("class {name}")) as u32
    };
    let field_id = |class: &str, name: &str| {
        let c = &t.classes()[class_id(class) as usize];
        let first = c.fields_first.get();
        (first..first + c.fields_count.get())
            .find(|f| t.opt_string(t.fields()[*f as usize].name) == Some(name))
            .unwrap_or_else(|| panic!("field {class}.{name}")) as u32
    };
    let metas = |kind: u32, owner: u32| -> Vec<(String, String)> {
        t.metas_of(kind, owner)
            .map(|m| {
                let args: Vec<String> = t.meta_args(m).iter().map(|a| show(&t, a)).collect();
                (t.string(m.name.get()).to_owned(), args.join(", "))
            })
            .collect()
    };
    let has = |list: &[(String, String)], name: &str, args: &str| {
        assert!(
            list.iter().any(|(n, a)| n == name && a == args),
            "{name}({args}) in {list:?}"
        )
    };
    let (main, point, shape) = (class_id("Main"), class_id("Point"), class_id("Shape"));

    // Metadata of our own namespace on a class, with every argument shape.
    let on_main = metas(meta_owner::CLASS, main);
    has(&on_main, ":ash.pure", "\"a\", -1, 2.5, true, null, foo.bar");
    has(
        &metas(meta_owner::CLASS, point),
        ":ash.layout",
        "{align: 16, fields: [\"x\", \"y\"]}",
    );
    // Runtime metadata (`@author`) is not declaration metadata: it is an object for reflection.
    assert!(on_main.iter().all(|(n, _)| n != "author"));
    // Metadata on a field and on a local.
    has(
        &metas(meta_owner::FIELD, field_id("Point", "x")),
        ":ash.noThrow",
        "",
    );
    has(
        &metas(meta_owner::FIELD, field_id("Main", "counter")),
        ":ash.hot",
        "",
    );
    let local = t
        .locals()
        .iter()
        .position(|l| t.opt_string(l.name) == Some("local"))
        .expect("the local") as u32;
    has(&metas(meta_owner::LOCAL, local), ":ash.keep", "");
    // Metadata on an expression keeps its arguments after the expression.
    let on_expr = t
        .nodes()
        .iter()
        .find(|n| n.kind == node_kind::META && t.string(n.a.get()) == ":ash.unchecked")
        .expect("the :ash.unchecked node");
    let kids: Vec<String> = t
        .kids(on_expr)
        .iter()
        .skip(1)
        .map(|k| show(&t, k))
        .collect();
    assert_eq!(kids, ["1", "2"]);

    // `__init__`, and the compiler's order: an interface before the class that implements it.
    let main_rec = &t.classes()[main as usize];
    assert_ne!(main_rec.init_func.get(), NONE);
    assert_eq!(t.classes()[point as usize].init_func.get(), NONE);
    let at = |class: u32| {
        t.order()
            .iter()
            .position(|o| o.kind.get() == u32::from(module_kind::CLASS) && o.id.get() == class)
            .expect("listed in the order")
    };
    assert!(at(shape) < at(point));

    // Field kinds.
    let flags = |class: &str, name: &str| t.fields()[field_id(class, name) as usize].flags.get();
    assert_ne!(flags("Point", "y") & field_flag::NOT_PHYSICAL, 0);
    assert_eq!(flags("Point", "x") & field_flag::NOT_PHYSICAL, 0);
    assert_ne!(flags("Main", "replaceable") & field_flag::DYNAMIC, 0);
    assert_eq!(flags("Main", "opt") & field_flag::DYNAMIC, 0);

    // `?b` and `c = 3` are optional, `a` is not.
    let opt = &t.types()[t.fields()[field_id("Main", "opt") as usize].ty.get() as usize];
    assert_eq!(opt.kind, type_kind::FUN);
    assert_eq!(opt.opt_mask.get(), 0b110);

    // A type parameter's constraint takes the place of its interfaces.
    let constrained = t.classes().iter().any(|c| {
        c.flags.get() & class_flag::TYPE_PARAM != 0
            && t.type_args(c.interfaces_first, c.interfaces_count)
                .iter()
                .any(|ty| {
                    let ty = &t.types()[ty.get() as usize];
                    ty.kind == type_kind::CLASS && ty.def.get() == shape
                })
    });
    assert!(constrained, "T:Shape has its constraint");

    // The runtime metadata object `{obj: {author: ["native"]}}`.
    let root = t.node(main_rec.meta_root.get());
    assert_eq!(root.kind, node_kind::OBJECT_DECL);
    assert_eq!(show(&t, root), "{obj: {author: [\"native\"]}}");

    // An abstract unwraps to its underlying type with the arguments applied; a core abstract has none.
    let abstract_id = |name: &str| {
        t.abstracts()
            .iter()
            .position(|a| t.opt_string(a.name) == Some(name))
            .unwrap_or_else(|| panic!("abstract {name}")) as u32
    };
    let via_of = |name: &str| {
        let id = abstract_id(name);
        let ty = t
            .types()
            .iter()
            .find(|ty| ty.kind == type_kind::ABSTRACT && ty.def.get() == id)
            .unwrap_or_else(|| panic!("a type of {name}"));
        assert_ne!(ty.via.get(), NONE, "{name} unwraps");
        (ty, &t.types()[ty.via.get() as usize])
    };
    let class_of = |ty: &TypeRec| t.classes()[ty.def.get() as usize];
    let (_, box_via) = via_of("Box");
    assert_eq!(box_via.kind, type_kind::CLASS);
    assert_eq!(t.opt_string(class_of(box_via).name), Some("Array"));
    let [element] = t.type_args(box_via.args_first, box_via.args_count) else {
        panic!("Array<Int> has one argument")
    };
    assert_eq!(t.types()[element.get() as usize].kind, type_kind::ABSTRACT);
    let (_, handle_via) = via_of("Handle");
    assert_eq!(t.opt_string(class_of(handle_via).name), Some("hl.Abstract"));
    let [constant] = t.type_args(handle_via.args_first, handle_via.args_count) else {
        panic!("hl.Abstract has one argument")
    };
    let constant = class_of(&t.types()[constant.get() as usize]);
    assert_ne!(constant.flags.get() & class_flag::CONST_ARG, 0);
    assert_eq!(t.opt_string(constant.name), Some("Sfixture_handle"));
    let int = t
        .types()
        .iter()
        .find(|ty| {
            ty.kind == type_kind::ABSTRACT
                && t.opt_string(t.abstracts()[ty.def.get() as usize].name) == Some("Int")
        })
        .expect("Int");
    assert_eq!(
        int.via.get(),
        NONE,
        "a core abstract has no underlying type"
    );

    // The type of `haxe.Log` as a value is the statics of that class, not a structure of fields.
    let log = class_id("haxe.Log");
    assert!(
        t.types().iter().any(|ty| ty.kind == type_kind::ANON
            && ty.flags == anon_status::STATICS
            && ty.args_first.get() == log),
        "the statics of haxe.Log"
    );

    // The type parameters a declaration has, which a back end substitutes when it specializes.
    let params = |kind: u32, owner: u32| t.generics_of(kind, owner).to_vec();
    let is_type_param = |ty: U32| {
        let ty = &t.types()[ty.get() as usize];
        ty.kind == type_kind::CLASS
            && t.classes()[ty.def.get() as usize].flags.get() & class_flag::TYPE_PARAM != 0
    };
    let pair = params(meta_owner::CLASS, class_id("Pair"));
    assert_eq!(pair.len(), 2, "Pair<A, B>");
    assert!(pair.iter().all(|p| is_type_param(*p)));
    assert_eq!(params(meta_owner::ABSTRACT, abstract_id("Box")).len(), 1);
    assert!(params(meta_owner::CLASS, main).is_empty());
    let strings = params(meta_owner::FIELD, field_id("Main", "strings"));
    assert_eq!(strings.len(), 1, "strings<T:String>");
    let constraint = t.classes()[t.types()[strings[0].get() as usize].def.get() as usize];
    let [only] = t.type_args(constraint.interfaces_first, constraint.interfaces_count) else {
        panic!("T has one constraint")
    };
    assert_eq!(
        t.opt_string(t.classes()[t.types()[only.get() as usize].def.get() as usize].name),
        Some("String")
    );

    // Defines and resources.
    assert_eq!(t.define("my_flag"), Some("value"));
    assert!(t.define("hl").is_some());
    assert_eq!(t.define("no_such_define"), None);
    let [resource] = t.resources() else {
        panic!("one resource")
    };
    assert_eq!(t.string(resource.name.get()), "hello");
    assert_eq!(t.resource_data(resource), b"hello from the fixture\n");
    assert!(t.entry().is_some());
}
