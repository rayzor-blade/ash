//! Tree fusion over AIR: a tree that is built and consumed at once is folded into one recursion
//! that builds nothing, in a program that has no opcodes. The helper is a function that is AIR,
//! the rewritten callers are AIR, and the program prints what it printed before and allocates a
//! fraction of what it did.
//!
//! Needs the Haxe with the `ash_tast` plugin (`ASH_HAXE_NATIVE`). Skipped without it.

mod common;

use std::path::Path;
use std::process::{Command, Output};

/// Runs `nair_run` on `tast` with `flags`, the collector's report asked for.
fn run(tast: &Path, entry: &str, flags: &[&str]) -> Output {
    let out = Command::new(env!("CARGO_BIN_EXE_nair_run"))
        .env("ASH_GC_STATS", "1")
        .args(flags)
        .arg(tast)
        .arg(entry)
        .output()
        .expect("run nair_run");
    assert!(
        out.status.success(),
        "{flags:?}: exit {:?}\n{}",
        out.status.code(),
        String::from_utf8_lossy(&out.stderr)
    );
    out
}

/// The megabytes the collector says the program allocated.
fn allocated(out: &Output) -> f64 {
    let text = String::from_utf8_lossy(&out.stderr);
    text.lines()
        .find_map(|l| l.strip_prefix("[gc] bytes allocated:"))
        .and_then(|l| l.split_whitespace().next())
        .and_then(|n| n.trim_end_matches("MB").parse().ok())
        .unwrap_or_else(|| panic!("no allocation line in\n{text}"))
}

/// The `key=value` of a word in the helper line of the fusion log.
fn field(log: &str, word: &str) -> Option<String> {
    let line = log.lines().find(|l| l.contains("helper="))?;
    line.split_whitespace()
        .find_map(|w| w.strip_prefix(word))
        .map(str::to_owned)
}

#[test]
fn a_tree_built_and_consumed_at_once_is_fused_in_a_program_that_is_air() {
    let Some(compiler) = common::native_haxe() else {
        eprintln!("skipped: set ASH_HAXE_NATIVE to a haxe with the ash_tast plugin built");
        return;
    };
    let id = std::process::id();
    let tast = std::env::temp_dir().join(format!("ash_nair_hl_{id}_fusion.tast"));
    let sources = Path::new(env!("CARGO_MANIFEST_DIR")).join("../ash/test/tests");
    common::haxe_from(
        &compiler,
        &sources,
        "BenchBinaryTrees",
        &[
            "--macro",
            &format!("AshTastNative.exportFinal(\"{}\")", tast.display()),
            "--hl",
            "unused.hl",
            "--no-output",
        ],
    );
    for engine in ["--compiled", "--llvm"] {
        let fused = run(
            &tast,
            "BenchBinaryTrees.main",
            &[engine, "--tree-fusion-log"],
        );
        let plain = run(
            &tast,
            "BenchBinaryTrees.main",
            &[engine, "--no-tree-fusion"],
        );
        let log = String::from_utf8_lossy(&fused.stderr);
        // one helper that allocates no node, and the three sites that call it
        assert_eq!(
            field(&log, "node_allocations=").as_deref(),
            Some("0"),
            "{engine}:\n{log}"
        );
        assert!(
            log.contains("transformed_sites=3 helpers=1"),
            "{engine}:\n{log}"
        );
        // the same answer, from a program that allocates a fraction of what it did
        assert_eq!(fused.stdout, plain.stdout, "{engine}");
        assert_eq!(
            String::from_utf8_lossy(&fused.stdout),
            "Checksum: -104864\n"
        );
        let (with, without) = (allocated(&fused), allocated(&plain));
        assert!(
            with * 10.0 < without,
            "{engine}: fused {with} MB, unfused {without} MB"
        );
    }
    let _ = std::fs::remove_file(&tast);
}

/// What the fusion log of a helper says: its registers and the nodes it allocates.
fn helper(report: &[String]) -> (String, String) {
    let line = report
        .iter()
        .find(|l| l.starts_with("helper="))
        .unwrap_or_else(|| panic!("no helper in {report:?}"));
    let word = |name: &str| {
        line.split_whitespace()
            .find_map(|w| w.strip_prefix(name))
            .unwrap()
            .to_owned()
    };
    (word("regs="), word("node_allocations="))
}

#[test]
fn fusing_as_air_a_program_read_from_a_file_finds_what_fusing_it_as_opcodes_finds() {
    let path =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../ash/test/tests/bench_binary_trees.hl");
    ash_core::native_lib::choose_std_linkage(&path);
    ash_core::native_lib::init_std_library().unwrap();
    let decoded = ash_core::bytecode::BytecodeDecoder::decode(&path).unwrap();

    let (_, opcodes) = ash_core::tree_fusion::prepare_standalone(&decoded).unwrap();
    let mut as_air = decoded.clone();
    let fused = ash_core::tree_fusion::fuse_air(&mut as_air, None).unwrap();

    let sites = |report: &[String]| {
        report
            .iter()
            .find_map(|l| l.strip_prefix("transformed_sites="))
            .and_then(|l| l.split_whitespace().next().map(str::to_owned))
            .unwrap()
    };
    assert_eq!(sites(&opcodes), sites(&fused.report));
    assert_eq!(fused.sites, 3);
    // the same helper: the same registers, and no node built
    assert_eq!(helper(&opcodes), helper(&fused.report));
    assert_eq!(helper(&fused.report).1, "0");
    // the helper and the callers are AIR now, and the program holds no opcodes for them
    assert!(
        as_air
            .functions
            .iter()
            .filter(|f| f.is_air_defined())
            .count()
            >= 2
    );
    assert_eq!(as_air.generated_helpers.len(), 1);
}
