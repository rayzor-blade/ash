//! `ash --dev` for the iOS simulator writes an executable that carries the VM
//! and the program as bytecode, in place of compiled code.
//!
//! The link cases are skipped without Xcode and the VM library, which is a
//! separate build:
//! `cargo rustc -p ash_vm --target aarch64-apple-ios-sim --release --crate-type staticlib`.
#![cfg(feature = "llvm")]
mod common;
use common::{ash_cli_bin, render_output, run_with_timeout, tests_dir};
use std::process::Command;
use std::time::Duration;

#[cfg(target_os = "macos")]
use common::{c_archive, macho_platform, repo_root};
#[cfg(target_os = "macos")]
use std::path::PathBuf;

const SIMULATOR: &str = "aarch64-apple-ios-sim";

/// `ash --dev` with `args`, the way a developer with only the SDK runs it.
fn dev(args: &[&std::ffi::OsStr]) -> common::RunResult {
    let mut cmd = Command::new(ash_cli_bin());
    cmd.arg("--dev").args(args).env("CC", "/usr/bin/clang");
    for var in [
        "ASH_LINKER",
        "ASH_SYSROOT",
        "ASH_LINK_ARGS",
        "ASH_ANDROID_API",
        "BINDGEN_EXTRA_CLANG_ARGS",
    ] {
        cmd.env_remove(var);
    }
    run_with_timeout(cmd, Duration::from_secs(300))
}

#[test]
fn an_ios_device_is_refused_for_the_code_it_cannot_create() {
    let program = tests_dir().join("test_basic.hl");
    let ran = dev(&[
        "--target".as_ref(),
        "aarch64-apple-ios".as_ref(),
        program.as_os_str(),
    ]);
    let output = render_output(&ran.output);
    assert!(!ran.timed_out && !ran.output.status.success(), "{output}");
    assert!(output.contains("device cannot create code"), "{output}");
    assert!(output.contains(SIMULATOR), "{output}");
}

#[cfg(target_os = "macos")]
fn vm_library() -> Option<PathBuf> {
    let path = repo_root()
        .join("target")
        .join(SIMULATOR)
        .join("release/libash_vm.a");
    if path.is_file() {
        Some(path)
    } else {
        eprintln!("skipped {SIMULATOR}: no {}", path.display());
        None
    }
}

/// The address of `symbol` in `nm`'s listing of `binary`.
#[cfg(target_os = "macos")]
fn address(binary: &std::path::Path, symbol: &str) -> Option<u64> {
    let nm = Command::new("xcrun")
        .args(["nm", "-g"])
        .arg(binary)
        .output()
        .ok()?;
    String::from_utf8_lossy(&nm.stdout)
        .lines()
        .find_map(|line| {
            let mut fields = line.split_whitespace();
            let (value, _kind, name) = (fields.next()?, fields.next()?, fields.next()?);
            (name == symbol)
                .then(|| u64::from_str_radix(value, 16).ok())
                .flatten()
        })
}

/// The app links the VM, the program and the loop of a host linked beside it,
/// and records that it is for the simulator.
#[cfg(target_os = "macos")]
#[test]
fn an_ios_app_carries_the_program_and_runs_under_the_loop_of_its_host() {
    const IOS_SIMULATOR: u32 = 7;
    let Some(vm) = vm_library() else {
        return;
    };
    let dir = tempfile::tempdir().unwrap();
    let Some(host) = c_archive(dir.path(), "hostloop") else {
        return eprintln!("skipped: no Xcode");
    };
    let program = tests_dir().join("test_host_loop.hl");
    let out = dir.path().join("app");
    let ran = dev(&[
        "--target".as_ref(),
        SIMULATOR.as_ref(),
        "--runtime".as_ref(),
        vm.as_os_str(),
        "--native-lib".as_ref(),
        host.as_os_str(),
        "--build".as_ref(),
        out.as_os_str(),
        program.as_os_str(),
    ]);
    let output = render_output(&ran.output);
    assert!(!ran.timed_out && ran.output.status.success(), "{output}");

    let bytes = std::fs::read(&out).unwrap();
    assert_eq!(macho_platform(&bytes), Some(IOS_SIMULATOR));

    let nm = Command::new("xcrun")
        .args(["nm", "-gU"])
        .arg(&out)
        .output()
        .unwrap();
    let defined = String::from_utf8_lossy(&nm.stdout);
    assert!(defined.contains("_xwindow_run_turns"), "{defined}");
    assert!(defined.contains("_main"), "{defined}");

    // The two symbols bound the program's bytes, which the app writes out.
    let start = address(&out, "_ash_app_program").expect("the program's start");
    let end = address(&out, "_ash_app_program_end").expect("the program's end");
    assert_eq!(end - start, std::fs::metadata(&program).unwrap().len());
}

/// Without a host's loop the entry points are null, and the app links.
#[cfg(target_os = "macos")]
#[test]
fn an_ios_app_without_a_host_loop_links() {
    let Some(vm) = vm_library() else {
        return;
    };
    let dir = tempfile::tempdir().unwrap();
    let out = dir.path().join("plain");
    let program = tests_dir().join("test_basic.hl");
    let ran = dev(&[
        "--target".as_ref(),
        SIMULATOR.as_ref(),
        "--runtime".as_ref(),
        vm.as_os_str(),
        "--build".as_ref(),
        out.as_os_str(),
        program.as_os_str(),
    ]);
    let output = render_output(&ran.output);
    assert!(!ran.timed_out && ran.output.status.success(), "{output}");
    assert!(out.is_file(), "{output}");
}
