//! A string map or an int map of `Int` keeps its values unboxed, and every way of reading it
//! gives the same answers as the boxed map: the integers at the ends of the range, null and 0 and
//! -1 apart, removal, clearing, and a map that is also seen as a map of `Dynamic`, which a null
//! turns back into boxes. Runs the program from source, so it needs a Haxe compiler bundle.
mod common;

use common::{ash_cli_bin, render_output, run_with_timeout, tests_dir};
use std::path::Path;
use std::process::Command;
use std::time::Duration;

fn bundle() -> Option<String> {
    let home = std::env::var("ASH_HAXE_HOME").ok()?;
    Path::new(&home).join("haxe").exists().then_some(home)
}

// The output of Haxe's evaluator for TestMapInt. The program prints nothing that depends on the
// order a map lists its keys in.
const EXPECTED: &str = "\
count 613 sum 6000 first w0=10\n\
weighted 22922 plain 6000\n\
-2147483648 2147483647 -1 0\n\
false true true\n\
flags true true false false\n\
true true false false\n\
again 7 size 617\n\
cleared 0 of 617 null\n\
after 5 null\n\
a 1 b 2\n\
a 1 c null true b 2\n\
a 11 c 9 b 2 a,b,c\n\
t text a 11\n\
[k => 3]\n\
big 3001 199990000\n\
";

// The output of Haxe's evaluator for TestIntMapInt, which prints nothing that depends on the order
// a map lists its keys in either.
const INT_EXPECTED: &str = "\
count 613 sum 6000 first -300=10\n\
weighted 44908 plain 6000\n\
-2147483648 2147483647 -1 0\n\
false true true\n\
flags true true false false\n\
true true false false\n\
again 7 size 617\n\
cleared 0 of 617 null\n\
after 5 null\n\
a 1 b 2\n\
a 1 c null true b 2\n\
a 11 c 9 b 2 1,2,3\n\
t text a 11\n\
[-5 => 3]\n\
big 3001 199990000\n\
";

#[test]
fn a_string_map_of_int_reads_the_same_unboxed() {
    check("TestMapInt", EXPECTED);
}

#[test]
fn an_int_map_of_int_reads_the_same_unboxed() {
    check("TestIntMapInt", INT_EXPECTED);
}

/// Runs `program` from source in every engine and compares what it prints with `expected`.
fn check(program: &str, expected: &str) {
    let Some(home) = bundle() else {
        eprintln!("skipped: set ASH_HAXE_HOME to an unpacked Haxe compiler bundle");
        return;
    };
    let dir = tempfile::tempdir().unwrap();
    std::fs::copy(
        tests_dir().join(format!("{program}.hx")),
        dir.path().join(format!("{program}.hx")),
    )
    .unwrap();
    let hxml = dir.path().join("build.hxml");
    std::fs::write(&hxml, format!("-cp .\n-main {program}\n-hl out.hl\n")).unwrap();
    let mut modes: Vec<&[&str]> = vec![
        &["--mode", "interp"],
        &["--mode", "hybrid", "--jit-threshold", "1"],
        &["--mode", "jit"],
        &["--mode", "jit", "--jit-tier", "cranelift"],
    ];
    if cfg!(feature = "llvm") {
        modes.push(&["--mode", "jit", "--jit-tier", "llvm"]);
    }
    for mode in modes {
        let mut command = Command::new(ash_cli_bin());
        command
            .args(mode)
            .arg("--quiet")
            .arg("run")
            .arg(&hxml)
            .env("ASH_HAXE_HOME", &home);
        let result = run_with_timeout(command, Duration::from_secs(120));
        assert!(
            !result.timed_out && result.output.status.success(),
            "{mode:?}: {}",
            render_output(&result.output)
        );
        let stdout = String::from_utf8_lossy(&result.output.stdout);
        assert_eq!(stdout, expected, "{program} {mode:?}");
    }
}
