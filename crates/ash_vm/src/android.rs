//! The app's entry on Android. The program is written to the app's files
//! directory and runs from there, so that the app can write a new version over
//! it and reload.

use crate::app;
use anyhow::{Context, Result, anyhow};
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};

/// The entry the window host calls on the activity's thread.
///
/// It returns when the program does, and the host then finishes the activity.
/// Android can start another activity in the same process; the VM runs once
/// per process, so that call ends the process and Android starts a fresh one.
#[unsafe(no_mangle)]
pub extern "C" fn xwindow_main() {
    static ENTERED: AtomicBool = AtomicBool::new(false);
    if ENTERED.swap(true, Ordering::SeqCst) {
        exit(0);
        return;
    }
    // A panic must not cross into the host.
    match std::panic::catch_unwind(start) {
        Ok(Ok(())) => {}
        Ok(Err(e)) => app::report(&e),
        Err(_) => eprintln!("[ash] the VM panicked"),
    }
}

/// `Sys.exit`, which flushes what the program wrote.
fn exit(status: i32) {
    type Exit = unsafe extern "C" fn(i32);
    if let Some(address) = ash_core::native_lib::std_symbol_addr("hlp_sys_exit") {
        // SAFETY: the address is `hlp_sys_exit`.
        let exit: Exit = unsafe { std::mem::transmute(address) };
        unsafe { exit(status) };
    }
}

/// Stops `malloc` tagging the pointers it returns. A tagged pointer has a
/// byte above bit 55 that the VM's 48-bit value box drops, so a box and the
/// memory it names stop comparing equal. Disabling is permanent and allowed
/// while other threads run; a system without the option has nothing to turn
/// off, so the result is ignored.
fn disable_heap_tagging() {
    unsafe extern "C" {
        fn mallopt(option: i32, value: i32) -> i32;
    }
    // M_BIONIC_SET_HEAP_TAGGING_LEVEL, M_HEAP_TAGGING_LEVEL_NONE.
    // SAFETY: `mallopt` takes two integers and has no other precondition.
    unsafe { mallopt(-204, 0) };
}

fn start() -> Result<()> {
    disable_heap_tagging();
    app::register_natives();
    // A dot name, which an app's own files are unlikely to take.
    let path = app::install(app::program(), &files_directory()?.join(".ash"))?;
    crate::run(&path)
}

/// The app's own files directory, which `Context.getFilesDir()` answers: the
/// process is named for the package, and the user is the high part of its id.
fn files_directory() -> Result<PathBuf> {
    let command = std::fs::read("/proc/self/cmdline").context("reading the process name")?;
    // `package` or `package:process`, NUL-terminated.
    let package = command
        .split(|&b| b == 0 || b == b':')
        .next()
        .filter(|name| !name.is_empty())
        .ok_or_else(|| anyhow!("the process has no name"))?;
    let package = std::str::from_utf8(package).context("reading the process name")?;
    // SAFETY: `getuid` has no preconditions.
    let user = unsafe { libc::getuid() } / 100_000;
    Ok(PathBuf::from(format!("/data/user/{user}/{package}/files")))
}
