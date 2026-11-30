//! Threads that wait in a threaded wasm module built without the fiber
//! transform: a thread waiting for a mutex stops for a collection, and a
//! lock's wait answers as it does natively.
//!
//! Skipped without the runtime object:
//! `scripts/build_wasm_runtime.py --target wasm32-wasip1-threads`.
mod common;

use common::{ash_cli_bin, render_output, run_with_timeout, tests_dir};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::Duration;

const TARGET: &str = "wasm32-wasip1-threads";

fn runtime_object() -> Option<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../target");
    ["release", "debug"]
        .iter()
        .map(|p| root.join(p).join(TARGET).join("ash_runtime.o"))
        .find(|p| p.is_file())
}

#[test]
fn a_waiting_thread_stops_for_collections_and_waits_out_its_lock() {
    let Some(runtime) = runtime_object() else {
        eprintln!("skipped: no wasm runtime object for {TARGET}");
        return;
    };
    let dir = tempfile::tempdir().unwrap();
    let wasm = dir.path().join("waits.wasm");
    let mut build = Command::new(ash_cli_bin());
    build
        .env("ASH_WASM_FIBERS", "0")
        .args(["--target", TARGET, "--runtime"])
        .arg(&runtime)
        .arg("--build")
        .arg(&wasm)
        .arg(tests_dir().join("test_thread_waits.hl"));
    let built = run_with_timeout(build, Duration::from_secs(600));
    assert!(
        !built.timed_out && built.output.status.success(),
        "{}",
        render_output(&built.output)
    );

    let mut run = Command::new(ash_cli_bin());
    run.arg("run").arg(&wasm);
    let ran = run_with_timeout(run, Duration::from_secs(60));
    let output = render_output(&ran.output);
    assert!(!ran.timed_out && ran.output.status.success(), "{output}");
    let printed: Vec<String> = String::from_utf8_lossy(&ran.output.stdout)
        .lines()
        .filter(|line| !line.starts_with('['))
        .map(str::to_owned)
        .collect();
    assert_eq!(
        printed,
        [
            "allocated 2000",
            "mutex taken",
            "untimed wait true",
            "timed wait false",
            "end",
        ],
        "{output}"
    );
}
