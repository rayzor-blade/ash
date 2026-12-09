//! Programs run on the runtime from the typed program with no `.hl` file and no opcodes: the
//! runtime's tables are built from the type table and the bodies are the AIR that nAIR lowered,
//! with its facts. Each prints what genhl's file printed for the same Haxe, on the walker alone
//! and with the Cranelift and LLVM tiers, which compile from the same AIR.
//!
//! Needs the Haxe with the `ash_tast` plugin (`ASH_HAXE_NATIVE`). Skipped without it.

mod common;

use std::process::Command;

/// A fixture, and what genhl's file printed for it.
const PROGRAMS: &[(&str, &str)] = &[
    ("program", "fib 610\ncounter 10\nsum 13 of 4\nsqrt 1.5\n"),
    (
        "closure_program",
        "captured 15\nstatic 81\nmade 13 14\nnested 33\nmethods 7 107\ntotal 3\n",
    ),
    (
        "class_values",
        "dog Dog of Animal\ncat Cat of Animal\nanimal of none\nmeow\n",
    ),
    (
        "trycatch",
        "plain 1 -1\nwritten 3 109\nvalue 4 -7\nloop 105\nnested 1 12\nreturn 40 -1\n",
    ),
    ("typed_catch", "typed 2 7 -2\n"),
    (
        "enums",
        "area 12 6 0\nlight green yellow red\nkind one few hundred many\nbig 1 2 0\nword 1 2 3 0\n",
    ),
    (
        "defaults",
        "scale 15 10\nratio 1.5 6\nflag 1 0\nlabel hi! hi?\nmaybe -1 4\nclosure 11 3\ndynamic 3\n",
    ),
];

/// How the runtime is asked to run a program, as `nair_run` takes it.
const MODES: &[&str] = &["--interp", "--tiered", "--eager", "--compiled", "--llvm"];

#[test]
fn programs_run_from_air_alone_and_print_what_genhls_file_prints() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_NATIVE to a haxe with the ash_tast plugin built");
        return;
    };
    let dir = std::env::temp_dir();
    let id = std::process::id();
    for (fixture, expected) in PROGRAMS {
        let tast = dir.join(format!("ash_nair_hl_{id}_direct_{fixture}.tast"));
        std::fs::write(
            &tast,
            common::export(&compiler, &format!("tests/{fixture}"), "direct"),
        )
        .unwrap();
        for mode in MODES {
            let out = Command::new(env!("CARGO_BIN_EXE_nair_run"))
                .arg(mode)
                .arg(&tast)
                .arg("Main.main")
                .output()
                .expect("run nair_run");
            let stdout = String::from_utf8_lossy(&out.stdout);
            assert!(
                out.status.success() && stdout == *expected,
                "{fixture} {mode}: exit {:?}\nstdout: {stdout}\nstderr: {}",
                out.status.code(),
                String::from_utf8_lossy(&out.stderr)
            );
        }
        let _ = std::fs::remove_file(&tast);
    }
}

/// The benchmark programs: the directory they are in, the class, what genhl's file printed, and
/// the engines to run them on. The interpreter is left out for those that are long on it.
const BENCHMARKS: &[(&str, &str, &[&str])] = &[
    (
        "BenchDeltaBlue",
        "Checksum: 14065400\n",
        &["--interp", "--eager", "--compiled", "--llvm"],
    ),
    (
        "BenchBinaryTrees",
        "Checksum: -104864\n",
        &["--eager", "--compiled", "--llvm"],
    ),
    (
        "BenchClosureCall",
        "BenchClosureCall -1737346944\n",
        &["--compiled", "--llvm"],
    ),
    (
        "BenchFib",
        "BenchFib 102334155\n",
        &["--compiled", "--llvm"],
    ),
];

#[test]
fn benchmark_programs_run_from_air_alone_and_print_what_genhls_file_prints() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_NATIVE to a haxe with the ash_tast plugin built");
        return;
    };
    let dir = std::env::temp_dir();
    let id = std::process::id();
    let sources = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../ash/test/tests");
    for (class, expected, modes) in BENCHMARKS {
        let tast = dir.join(format!("ash_nair_hl_{id}_bench_{class}.tast"));
        common::haxe_from(
            &compiler,
            &sources,
            class,
            &[
                "--macro",
                &format!("AshTastNative.exportFinal(\"{}\")", tast.display()),
                "--hl",
                "unused.hl",
                "--no-output",
            ],
        );
        for mode in *modes {
            let out = Command::new(env!("CARGO_BIN_EXE_nair_run"))
                .arg(mode)
                .arg(&tast)
                .arg(format!("{class}.main"))
                .output()
                .expect("run nair_run");
            let stdout = String::from_utf8_lossy(&out.stdout);
            assert!(
                out.status.success() && stdout == *expected,
                "{class} {mode}: exit {:?}\nstdout: {stdout}\nstderr: {}",
                out.status.code(),
                String::from_utf8_lossy(&out.stderr)
            );
        }
        let _ = std::fs::remove_file(&tast);
    }
}
