//! The app's entry on iOS. UIKit owns the main thread and calls an app back
//! once per pass of its loop, so `main` gives the program to the window host's
//! loop, which runs it as a fiber, as the entry of a compiled program does.
//!
//! The program is written to the app's data directory and runs from there,
//! since the app bundle is read-only, so that the app can write a new version
//! over it and reload.

use crate::app;
use anyhow::{Result, anyhow};
use ash_core::native_lib;
use std::ffi::{c_char, c_int, c_void};
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

/// The window host's loop entry points, as the object `ash --dev` adds to the
/// link reads them: weakly, so both are null when no host is linked.
#[repr(C)]
struct HostLoop {
    run_turns: *const c_void,
    set_yield: *const c_void,
}

unsafe extern "C" {
    static ash_app_host: HostLoop;

    // `ash_std`'s, which this library carries. Named here rather than looked up
    // by `std_symbol_addr`, whose table holds only the runtime's top-level files.
    fn hlp_gc_set_stack_top(top: usize);
    fn hlp_program_start() -> i32;
    fn hlp_host_set_program_stack(bytes: usize);
    fn hlp_host_run_program(
        run_turns: *const c_void,
        set_yield: *const c_void,
        entry: unsafe extern "C" fn() -> i64,
    ) -> i32;
}

/// The stack of the fiber the program runs on. The interpreter takes far more
/// of it than compiled code does.
const PROGRAM_STACK: usize = 8 * 1024 * 1024;

/// The program's file, for the fiber that runs it.
static PROGRAM: OnceLock<PathBuf> = OnceLock::new();

/// The process's entry. It returns the program's exit status, which a host
/// loop that never returns makes moot: the program's end is the app's.
#[unsafe(no_mangle)]
pub extern "C" fn main(_argc: c_int, _argv: *const *const c_char) -> c_int {
    match std::panic::catch_unwind(start) {
        Ok(Ok(status)) => status,
        Ok(Err(e)) => {
            app::report(&e);
            1
        }
        Err(_) => {
            eprintln!("[ash] the VM panicked");
            1
        }
    }
}

fn start() -> Result<c_int> {
    app::register_natives();
    // A dot name, which an app's own files are unlikely to take.
    let path = app::install(app::program(), &data_directory()?.join(".ash"))?;
    native_lib::choose_std_linkage(&path);
    native_lib::init_std_library()?;
    PROGRAM
        .set(path)
        .map_err(|_| anyhow!("the VM already started"))?;

    // Conservative scanning of this thread's stack begins at this frame, which
    // lives as long as the host's loop does.
    let anchor = 0u8;
    // SAFETY: the host's loop and the program's entry are what
    // `hlp_host_run_program` documents; `ash_app_host` is a table the build
    // wrote.
    unsafe {
        hlp_gc_set_stack_top(&raw const anchor as usize);
        // What the host links beside the program starts here, once the heap is
        // up. A nonzero status is the host's.
        let started = hlp_program_start();
        if started != 0 {
            return Ok(started);
        }
        hlp_host_set_program_stack(PROGRAM_STACK);
        let host = &ash_app_host;
        Ok(hlp_host_run_program(host.run_turns, host.set_yield, entry))
    }
}

/// The program, on the fiber that the host's loop gives turns to.
unsafe extern "C" fn entry() -> i64 {
    let Some(path) = PROGRAM.get() else {
        return 1;
    };
    match std::panic::catch_unwind(|| crate::run(path)) {
        Ok(Ok(())) => 0,
        Ok(Err(e)) => {
            app::report(&e);
            1
        }
        Err(_) => {
            eprintln!("[ash] the VM panicked");
            1
        }
    }
}

/// The app's data container, which `NSHomeDirectory()` answers and the
/// platform keeps in `HOME`. The app writes here and the platform does not
/// clear it. The directory is `Library`, not `Documents`, which the user can
/// browse.
fn data_directory() -> Result<PathBuf> {
    let home = std::env::var_os("HOME")
        .map(PathBuf::from)
        .filter(|home| home.is_absolute() && home != Path::new("/"))
        .ok_or_else(|| anyhow!("the app has no home directory"))?;
    Ok(home.join("Library"))
}
