//! Compiles a fixture with the Haxe compiler bundle, for the tests that need a typed program.
//! Set `ASH_HAXE_HOME` to an unpacked bundle (`scripts/package_haxe_bundle.sh` makes one); the
//! tests skip without it.

use air::v2::FxHashSet;
use ash_haxe::Compiler;
use std::path::{Path, PathBuf};

pub fn tast_crate() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../ash_tast")
}

/// The bundle `ASH_HAXE_HOME` names. A path that is not a bundle fails the test run: it is not a
/// reason to skip.
pub fn native_haxe() -> Option<Compiler> {
    Compiler::from_env().unwrap_or_else(|e| panic!("ASH_HAXE_HOME: {e}"))
}

pub fn haxe(compiler: &Compiler, fixture: &str, args: &[&str]) {
    let output = compiler
        .command()
        .arg("-cp")
        .arg(compiler.macro_path())
        .arg("-cp")
        .arg(tast_crate().join(fixture))
        .args(["-D", "retain-untyped-meta", "-main", "Main"])
        .args(args)
        .output()
        .expect("run haxe");
    assert!(
        output.status.success(),
        "haxe failed:\n{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

/// The program's TAST file, exported after the filters.
pub fn export(compiler: &Compiler, fixture: &str, tag: &str) -> Vec<u8> {
    let path = std::env::temp_dir().join(format!(
        "ash_nair_{}_{}_{}.tast",
        std::process::id(),
        fixture.replace('/', "_"),
        tag
    ));
    haxe(
        compiler,
        fixture,
        &[
            "--macro",
            &format!("AshTastNative.exportFinal(\"{}\")", path.display()),
            "--hl",
            "unused.hl",
            "--no-output",
        ],
    );
    let bytes = std::fs::read(&path).unwrap();
    let _ = std::fs::remove_file(&path);
    bytes
}

/// The loads that sit in a loop of `f`. Not every test crate that includes this module uses it.
#[allow(dead_code)]
pub fn loads_in_loops(f: &air::v2::ir::Function) -> usize {
    use air::v2::analysis::{CfgInfo, LoopForest};
    use air::v2::ir::Instr;
    let cfg = CfgInfo::build(f);
    let forest = LoopForest::analyze(f, &cfg);
    let mut in_loop = FxHashSet::default();
    for l in forest.innermost_first() {
        in_loop.extend(forest.get(l).blocks.iter().copied());
    }
    in_loop
        .iter()
        .flat_map(|b| f.blocks[b.idx()].instrs.iter())
        .filter(|i| matches!(i, Instr::FieldGet { .. }))
        .count()
}
