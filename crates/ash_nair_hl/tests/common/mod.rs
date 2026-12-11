//! Compiles a fixture with the Haxe compiler bundle, for the tests that need a typed program.
//! Set `ASH_HAXE_HOME` to an unpacked bundle (`scripts/package_haxe_bundle.sh` makes one); the
//! tests skip without it.

// Each test crate that includes this module uses some of the helpers.
#![allow(dead_code)]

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
    haxe_from(compiler, &tast_crate().join(fixture), "Main", args)
}

/// Compiles the class `main` of the Haxe sources in `dir`, with the plugin on the path.
pub fn haxe_from(compiler: &Compiler, dir: &Path, main: &str, args: &[&str]) {
    let output = compiler
        .command()
        .arg("-cp")
        .arg(compiler.macro_path())
        .arg("-cp")
        .arg(dir)
        .args(["-D", "retain-untyped-meta", "-main", main])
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

/// The `ash` binary the compiled files are run with: `ASH_BIN`, else the release build.
pub fn ash_binary() -> Option<PathBuf> {
    if let Ok(p) = std::env::var("ASH_BIN") {
        return Some(PathBuf::from(p));
    }
    let release = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../target/release/ash");
    release.exists().then_some(release)
}

/// genhl's own `.hl` for the fixture.
pub fn genhl_file(compiler: &Compiler, fixture: &str, tag: &str) -> Vec<u8> {
    let path = std::env::temp_dir().join(format!(
        "ash_nair_hl_{}_{}_{}.hl",
        std::process::id(),
        fixture.replace('/', "_"),
        tag
    ));
    haxe(compiler, fixture, &["--hl", &path.display().to_string()]);
    let bytes = std::fs::read(&path).unwrap();
    let _ = std::fs::remove_file(&path);
    bytes
}
