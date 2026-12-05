//! What an app library has in common on every platform: the program and the
//! table of primitives that `ash --dev` links into it, and where the program
//! lives once the app is running.

use anyhow::{Context, Result};
use std::ffi::{CStr, c_char};
use std::path::{Path, PathBuf};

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

/// The program as the build put it in the library.
pub(crate) fn program() -> &'static [u8] {
    // SAFETY: the two symbols bound the program's bytes.
    unsafe {
        let start = &raw const ash_app_program;
        let end = &raw const ash_app_program_end;
        std::slice::from_raw_parts(start, end as usize - start as usize)
    }
}

/// Tell the VM which primitives the app's libraries define.
pub(crate) fn register_natives() {
    let mut natives = Vec::new();
    let mut row = &raw const ash_app_natives;
    // SAFETY: the build ends the table with a null name, and every other row
    // names a `DEFINE_PRIM` resolver.
    unsafe {
        while !(*row).name.is_null() {
            let name = CStr::from_ptr((*row).name).to_string_lossy().into_owned();
            natives.push((name, (*row).resolver as usize));
            row = row.add(1);
        }
        crate::register_linked_natives(natives);
    }
}

/// Put the program at `directory/main.hl` and return that path.
///
/// The file there is kept while the app carries the same program as the last
/// time, so that a restarted app runs the version it was last given. An app
/// built with another program replaces it.
pub(crate) fn install(program: &[u8], directory: &Path) -> Result<PathBuf> {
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

/// Print why the program did not run to its end.
pub(crate) fn report(error: &anyhow::Error) {
    let text = format!("{error:#}");
    if text.starts_with("Uncaught exception:") {
        eprintln!("{text}");
    } else {
        eprintln!("Error: {text}");
    }
}
