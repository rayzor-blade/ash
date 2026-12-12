//! A loop whose `switch` sets flags that the next pass and the test after the `switch` read goes
//! from the typed program to a `.hl` file and runs on each of the real engines; what it prints is
//! what genhl's file prints. Each flag needs a phi at the loop header.
//!
//! Needs the Haxe compiler bundle (`ASH_HAXE_HOME`) and an `ash` binary
//! (`ASH_BIN`, or `target/release/ash`). Skipped without them.

mod common;

use std::path::Path;
use std::process::Command;

use ash_nair::lower::Module;
use ash_tast::Tast;

/// What `file` prints on `mode`, and its exit code.
fn run(ash: &Path, mode: &str, file: &Path) -> (String, i32) {
    let (stdout, _, code) = run_with(ash, mode, &[], file);
    (stdout, code)
}

/// What `file` prints to standard output and to standard error, and its exit code, with `flags`.
fn run_with(ash: &Path, mode: &str, flags: &[&str], file: &Path) -> (String, String, i32) {
    let out = Command::new(ash)
        .args(["--mode", mode])
        .args(flags)
        .arg(file)
        .output()
        .expect("run ash");
    (
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
        out.status.code().unwrap_or(-1),
    )
}

/// The `.hl` file of the program in `tast_bytes`, which starts in the function that sets the
/// classes up and then calls `Main.main`.
fn nair_file(tast_bytes: &[u8]) -> Vec<u8> {
    let tast = Tast::parse(tast_bytes).expect("a valid TAST file");
    let mut module = Module::new(tast);
    let class = module.types.class_id("Main").expect("the class");
    let main = module
        .types
        .declared_field(class, "main")
        .expect("Main.main");
    let classes = module.program_classes();
    let init = module
        .lower_init(&classes, Some(main))
        .expect("the init function lowers");
    let mut lowered = module.lower_all(&[main]).expect("the program lowers");
    let entry = init.findex;
    lowered.push(init);
    // the method tables name methods the program never calls: they are stubs in the file
    let stubs = module
        .stubs_for_layouts(&lowered)
        .expect("the method tables are stubbed");
    lowered.extend(stubs);
    let bc = ash_nair_hl::assemble(&module, &lowered, entry).expect("the module assembles");
    ash_nair_hl::encode(&bc).expect("the module encodes")
}

#[test]
fn loop_flags_set_in_a_switch_are_read_back_as_genhls_file_does() {
    let (Some(compiler), Some(ash)) = (common::native_haxe(), common::ash_binary()) else {
        eprintln!("skipped: set ASH_HAXE_HOME and ASH_BIN");
        return;
    };
    let dir = std::env::temp_dir();
    let id = std::process::id();
    let genhl = dir.join(format!("ash_nair_hl_{id}_loopphis_genhl.hl"));
    let nair = dir.join(format!("ash_nair_hl_{id}_loopphis_nair.hl"));
    std::fs::write(
        &genhl,
        common::genhl_file(&compiler, "tests/loopphis", "lg"),
    )
    .unwrap();
    let tast = common::export(&compiler, "tests/loopphis", "ln");
    std::fs::write(&nair, nair_file(&tast)).unwrap();

    for mode in ["interp", "jit", "hybrid"] {
        let (expected, code) = run(&ash, mode, &genhl);
        assert_eq!(
            expected,
            "12  ok 2\n0  ok 1\n-7  ok 2\n1.5  ok 3\n1e5  ok 3\n1e+5  ok 4\n01  bad 2\n1.  bad 2\n-  bad 1\n2.5e-3  ok 6\n",
            "genhl's file on {mode} (exit {code})"
        );
        let (actual, nair_code) = run(&ash, mode, &nair);
        assert_eq!(actual, expected, "nAIR's file on {mode} (exit {nair_code})");
        assert_eq!(nair_code, code, "nAIR's exit code on {mode}");
    }
    let _ = std::fs::remove_file(&genhl);
    let _ = std::fs::remove_file(&nair);
}
