//! The app's entry. `ash --dev` links the program and the table of linked
//! primitives into the library; the entry writes the program to the
//! app's files directory and runs it from there, so that the app can write a
//! new version over it and reload.

use anyhow::{Context, Result, anyhow};
use std::ffi::{CStr, c_char};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};

/// One row of the linked primitives; a null name ends the table.
#[repr(C)]
struct LinkedNative {
    name: *const c_char,
    resolver: *const u8,
}

// Defined by the object `ash --dev` adds to the link.
unsafe extern "C" {
    static ash_app_natives: LinkedNative;
    static ash_app_program: u8;
    static ash_app_program_end: u8;
}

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
        Ok(Err(e)) => report(&e),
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

fn report(error: &anyhow::Error) {
    let text = format!("{error:#}");
    if text.starts_with("Uncaught exception:") {
        eprintln!("{text}");
    } else {
        eprintln!("Error: {text}");
    }
}

fn start() -> Result<()> {
    // SAFETY: the build ends the table with a null name, and every other row
    // names a `DEFINE_PRIM` resolver.
    unsafe { crate::register_linked_natives(linked_natives()) };
    // SAFETY: the two symbols bound the program's bytes.
    let program = unsafe {
        let start = &raw const ash_app_program;
        let end = &raw const ash_app_program_end;
        std::slice::from_raw_parts(start, end as usize - start as usize)
    };
    // A dot name, which an app's own files are unlikely to take.
    let path = install(program, &files_directory()?.join(".ash"))?;
    crate::run(&path)
}

unsafe fn linked_natives() -> Vec<(String, usize)> {
    let mut natives = Vec::new();
    let mut row = &raw const ash_app_natives;
    unsafe {
        while !(*row).name.is_null() {
            let name = CStr::from_ptr((*row).name).to_string_lossy().into_owned();
            natives.push((name, (*row).resolver as usize));
            row = row.add(1);
        }
    }
    natives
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

/// Put the program at `directory/main.hl` and return that path.
///
/// The file there is kept while the app carries the same program as the last
/// time, so that a restarted app runs the version it was last given. An app
/// built with another program replaces it.
fn install(program: &[u8], directory: &Path) -> Result<PathBuf> {
    let path = directory.join("main.hl");
    let built = directory.join("built.hl");
    let same_app = std::fs::read(&built).is_ok_and(|previous| previous == program);
    if same_app && path.is_file() {
        return Ok(path);
    }
    let write = |to: &Path| {
        std::fs::write(to, program).with_context(|| format!("writing {}", to.display()))
    };
    std::fs::create_dir_all(directory)
        .with_context(|| format!("creating {}", directory.display()))?;
    write(&path)?;
    write(&built)?;
    Ok(path)
}
