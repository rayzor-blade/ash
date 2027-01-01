//! The VM an app links runs a program and reloads it, on the machine that runs
//! the tests. A VM runs once per process, so the test starts itself again with
//! `ASH_VM_TEST_PROGRAM` set, and that child runs the program.
//!
//! The programs are the compiled fixtures under `crates/ash/test/hot_reload`;
//! `crates/ash_cli/tests/hot_reload.rs` covers every kind of reload.

use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

const PROGRAM: &str = "ASH_VM_TEST_PROGRAM";

/// Set for a child that plays the host of an app: it watches the file itself and stages the
/// reload, and the program never calls `hl.Api.checkReload()`.
const HOST: &str = "ASH_VM_TEST_HOST";

/// Stage the reload the way an app's host does when the program's file changes.
fn play_host(program: PathBuf) {
    let modified = move || std::fs::metadata(&program).and_then(|m| m.modified()).ok();
    let first = modified();
    std::thread::spawn(move || {
        while modified() == first {
            std::thread::sleep(Duration::from_millis(50));
        }
        match ash_core::reload::stage_reload() {
            Ok(diff) => eprintln!("[host] staged, changes: {}", diff.has_changes()),
            Err(why) => eprintln!("[host] refused: {why}"),
        }
    });
}

fn main() {
    if let Some(program) = std::env::var_os(PROGRAM) {
        if std::env::var_os(HOST).is_some() {
            play_host(PathBuf::from(&program));
        }
        let status = match ash_vm::run(Path::new(&program)) {
            Ok(()) => 0,
            Err(e) => {
                eprintln!("{e:#}");
                1
            }
        };
        // As the `ash` command leaves: compile threads may still be running.
        std::io::Write::flush(&mut std::io::stdout()).ok();
        unsafe { libc::_exit(status) };
    }
    a_changed_closure_list_reloads();
    println!("test a_changed_closure_list_reloads ... ok");
    a_class_added_reloads();
    println!("test a_class_added_reloads ... ok");
    a_change_that_cannot_load_is_refused();
    println!("test a_change_that_cannot_load_is_refused ... ok");
    a_reload_staged_by_the_host_reaches_a_compiled_loop();
    println!("test a_reload_staged_by_the_host_reaches_a_compiled_loop ... ok");
}

fn fixture(family: &str, version: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../ash/test/hot_reload")
        .join(family)
        .join(format!("{version}.hl"))
}

/// Run `from`, put `to` in its place once it says `ready`, and return the
/// lines it printed after that, with its stderr. With `refused`, stop at the
/// refusal.
fn reload(family: &str, from: &str, to: &str, refused: bool) -> (Vec<String>, String) {
    reload_as(family, from, to, refused, false)
}

/// `reload`, with the child playing the host that stages the reload when `host` is set.
fn reload_as(
    family: &str,
    from: &str,
    to: &str,
    refused: bool,
    host: bool,
) -> (Vec<String>, String) {
    let dir = tempfile::tempdir().unwrap();
    let program = dir.path().join("main.hl");
    std::fs::copy(fixture(family, from), &program).unwrap();
    let stderr_path = dir.path().join("stderr");
    let mut command = Command::new(std::env::current_exe().unwrap());
    command.env(PROGRAM, &program).env("ROUNDS", "1");
    if host {
        command.env(HOST, "1");
    }
    let mut child = command
        .stdout(Stdio::piped())
        .stderr(std::fs::File::create(&stderr_path).unwrap())
        .spawn()
        .unwrap();
    let stderr = || std::fs::read_to_string(&stderr_path).unwrap_or_default();
    let (sender, lines) = mpsc::channel();
    let stdout = child.stdout.take().unwrap();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines().map_while(Result::ok) {
            if sender.send(line).is_err() {
                break;
            }
        }
    });
    // A program that never ends on its own is a reload that was not applied.
    let deadline = Instant::now() + Duration::from_secs(if host { 40 } else { 120 });
    loop {
        match lines.recv_timeout(deadline.saturating_duration_since(Instant::now())) {
            Ok(line) if line == "ready" => break,
            Ok(_) => {}
            Err(e) => {
                child.kill().ok();
                panic!("{family} {from}: never said ready ({e})\n{}", stderr());
            }
        }
    }
    // The reload is found by the file's modification time.
    std::thread::sleep(Duration::from_millis(1100));
    let next = dir.path().join("next.hl");
    std::fs::copy(fixture(family, to), &next).unwrap();
    std::fs::rename(&next, &program).unwrap();
    if refused {
        while !stderr().contains("reload refused") {
            assert!(
                Instant::now() < deadline,
                "{family} {from} -> {to}: not refused\n{}",
                stderr()
            );
            std::thread::sleep(Duration::from_millis(50));
        }
        child.kill().ok();
        child.wait().ok();
        return (Vec::new(), stderr());
    }
    let mut printed = Vec::new();
    while let Ok(line) = lines.recv_timeout(deadline.saturating_duration_since(Instant::now())) {
        printed.push(line);
    }
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break status;
        }
        if Instant::now() > deadline {
            child.kill().ok();
            panic!("{family} {from} -> {to}: timed out\n{}", stderr());
        }
        std::thread::sleep(Duration::from_millis(50));
    };
    assert!(status.success(), "{family} {from} -> {to}\n{}", stderr());
    (printed, stderr())
}

fn a_changed_closure_list_reloads() {
    let (printed, stderr) = reload("closures", "v1", "v2", false);
    let expected = [
        "reloaded",
        "old 6,10",
        "new 6,105,10",
        "reflect 6,105,10",
        "apply 60,1050,100",
        "done",
    ];
    assert_eq!(printed, expected, "{stderr}");
}

fn a_class_added_reloads() {
    let (printed, stderr) = reload("classes", "v1", "v2", false);
    let expected = [
        "reloaded",
        "render child 5,extra x #1,total 1",
        "again child 5,extra x #2,total 2",
        "source e:x",
        "done",
    ];
    assert_eq!(printed, expected, "{stderr}");
}

fn a_change_that_cannot_load_is_refused() {
    // `v3` declares a static variable ahead of a bound function.
    let (_, stderr) = reload("statics", "v1", "v3", true);
    assert!(stderr.contains("[hot-reload] reload refused:"), "{stderr}");
}

fn a_reload_staged_by_the_host_reaches_a_compiled_loop() {
    // The frame of `v1` prints nothing and calls nothing once it is compiled, so no call of
    // the interpreter returns for the reload to be applied at. `v2` says `reloaded` and ends.
    let (printed, stderr) = reload_as("loop", "v1", "v2", false, true);
    assert_eq!(printed, ["reloaded", "done"], "{stderr}");
    assert!(stderr.contains("[hot-reload] reloaded"), "{stderr}");
}
