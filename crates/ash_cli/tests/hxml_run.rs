//! `ash run build.hxml` compiles a Haxe program with the compiler bundle and runs it.
//!
//! Needs a bundle: set `ASH_HAXE_HOME` to an unpacked one (scripts/package_haxe_bundle.sh).
//! The tests skip without it.
mod common;

use common::ash_cli_bin;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn bundle() -> Option<String> {
    let home = std::env::var("ASH_HAXE_HOME").ok()?;
    Path::new(&home).join("haxe").exists().then_some(home)
}

const MAIN: &str = r#"class Main {
	static function main() {
		var sum = 0;
		for (i in 0...10)
			sum += i;
		var args = Sys.args();
		Sys.println("sum " + sum + " args " + args.length);
		for (i in 0...args.length)
			Sys.println("arg " + args[i]);
	}
}
"#;

/// A project directory with `Main.hx` as given and a build file for it.
fn project(dir: &Path, source: &str) -> PathBuf {
    std::fs::write(dir.join("Main.hx"), source).unwrap();
    let hxml = dir.join("build.hxml");
    std::fs::write(&hxml, "-cp .\n-main Main\n-hl out.hl\n").unwrap();
    hxml
}

/// Runs `ash [options] run <hxml> [args]` with a private temporary directory, which it returns so
/// that a test can see what the run left in it.
fn ash_run(
    home: &str,
    options: &[&str],
    hxml: &Path,
    args: &[&str],
) -> (Output, tempfile::TempDir) {
    let tmp = tempfile::tempdir().unwrap();
    let output = Command::new(ash_cli_bin())
        .args(options)
        .arg("run")
        .arg(hxml)
        .args(args)
        .env("ASH_HAXE_HOME", home)
        .env("TMPDIR", tmp.path())
        .output()
        .unwrap();
    (output, tmp)
}

fn stdout(o: &Output) -> String {
    String::from_utf8_lossy(&o.stdout).into_owned()
}

#[test]
fn a_build_file_runs_and_leaves_nothing_behind() {
    let Some(home) = bundle() else {
        eprintln!("skipped: set ASH_HAXE_HOME to an unpacked Haxe compiler bundle");
        return;
    };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), MAIN);
    let (output, tmp) = ash_run(&home, &[], &hxml, &[]);
    assert!(output.status.success(), "{output:?}");
    assert_eq!(stdout(&output), "sum 45 args 0\n");
    // the compiler's output is not written, and what the command used to run it is gone
    let left = |d: &Path| {
        let mut names: Vec<_> = std::fs::read_dir(d)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        names.sort();
        names
    };
    assert_eq!(left(dir.path()), ["Main.hx", "build.hxml"]);
    assert_eq!(left(tmp.path()), Vec::<String>::new());
}

#[test]
fn arguments_after_the_build_file_reach_the_program() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), MAIN);
    let (output, _tmp) = ash_run(&home, &[], &hxml, &["one", "--two", "3"]);
    assert!(output.status.success(), "{output:?}");
    assert_eq!(
        stdout(&output),
        "sum 45 args 3\narg one\narg --two\narg 3\n"
    );
}

#[test]
fn every_mode_prints_the_same() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(dir.path(), MAIN);
    for mode in ["interp", "hybrid", "jit"] {
        let (output, _tmp) = ash_run(&home, &["--mode", mode], &hxml, &[]);
        assert!(output.status.success(), "{mode}: {output:?}");
        assert_eq!(stdout(&output), "sum 45 args 0\n", "{mode}");
    }
}

#[test]
fn a_compile_error_is_the_compilers_and_nothing_runs() {
    let Some(home) = bundle() else { return };
    let dir = tempfile::tempdir().unwrap();
    let hxml = project(
        dir.path(),
        "class Main {\n\tstatic function main() {\n\t\tvar x:Int = \"text\";\n\t}\n}\n",
    );
    let (output, tmp) = ash_run(&home, &[], &hxml, &[]);
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("Main.hx:3"), "{stderr}");
    assert!(stderr.contains("String should be Int"), "{stderr}");
    assert!(stdout(&output).is_empty());
    assert_eq!(std::fs::read_dir(tmp.path()).unwrap().count(), 0);
}

#[test]
fn a_build_file_for_another_target_is_refused_before_the_compiler_runs() {
    let dir = tempfile::tempdir().unwrap();
    let hxml = dir.path().join("build.hxml");
    std::fs::write(&hxml, "-main Main\n-js out.js\n").unwrap();
    // no bundle is needed: the file is read first
    let output = Command::new(ash_cli_bin())
        .arg("run")
        .arg(&hxml)
        .env("ASH_HAXE_HOME", dir.path())
        .output()
        .unwrap();
    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("-hl"), "{stderr}");
}
