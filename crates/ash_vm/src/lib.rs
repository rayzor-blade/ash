//! The ASH VM as a library an app links in. It runs a `.hl` program on the
//! interpreter and the Cranelift tier, with hot reload on: after the file
//! changes, `hl.Api.checkReload()` loads it into the running program.
//!
//! The library is the app: `ash --dev` links it with the window host, the app's
//! native libraries and the program. On Android it defines the `xwindow_main`
//! that the host calls. On iOS it defines `main`, which gives the program to
//! the host's loop.

use anyhow::{Result, anyhow};
use ash_core::bytecode::BytecodeDecoder;
use ash_core::native_lib::{self, NativeFunctionResolver};
use ash_interp::interpreter::{HLInterpreter, TierPreset, TieredConfig};
use std::path::Path;
use std::sync::Arc;

#[cfg(any(target_os = "android", target_os = "ios"))]
mod app;

#[cfg(target_os = "android")]
mod android;

#[cfg(target_os = "ios")]
mod ios;

pub use ash_core::native_lib::register_linked_natives;

/// Run the program in the file at `program` until it ends. An error is a
/// program that could not start, or an exception it did not catch.
///
/// A process runs one program once, on the thread that makes this call.
pub fn run(program: &Path) -> Result<()> {
    native_lib::choose_std_linkage(program);
    native_lib::init_std_library()?;
    init_sys(program)?;

    let bytecode = Arc::new(BytecodeDecoder::decode(program)?);
    let mut natives = NativeFunctionResolver::new();
    let beside = program.parent().unwrap_or_else(|| Path::new("."));
    natives.discover_and_load_libraries(beside, &bytecode.natives, true)?;
    name_functions(&bytecode);

    let mut interpreter = HLInterpreter::new(&bytecode, &natives);
    let config = TieredConfig {
        enabled: true,
        hot_reload: true,
        ..TierPreset::Application.to_config()
    };
    interpreter.enable_tiered(program, &natives, &bytecode, config)?;
    let result = interpreter.execute_entrypoint(&bytecode, &natives);
    interpreter.quiesce_promotions();
    // A compile thread may still read what the interpreter owns.
    std::mem::forget(interpreter);
    result.map(drop)
}

/// Give the runtime the program's path, which `Sys.programPath()` answers and
/// an app writes a new version to.
fn init_sys(program: &Path) -> Result<()> {
    type SysInit = unsafe extern "C" fn(*mut *mut u8, i32, *mut u8);
    let address = native_lib::std_symbol_addr("hlp_sys_init")
        .ok_or_else(|| anyhow!("hlp_sys_init not found in ash_std"))?;
    // SAFETY: the address is `hlp_sys_init`, which copies the path before it
    // returns.
    let sys_init: SysInit = unsafe { std::mem::transmute(address) };
    let mut path = program.to_string_lossy().into_owned().into_bytes();
    path.push(0);
    unsafe { sys_init(std::ptr::null_mut(), 0, path.as_mut_ptr()) };
    Ok(())
}

/// Name the program's functions for crash reports and stack traces.
fn name_functions(bytecode: &ash_core::bytecode::DecodedBytecode) {
    let methods = bytecode.method_names();
    let functions = bytecode.functions.iter().map(|f| {
        let findex = f.findex as usize;
        let name = methods.get(&findex).cloned().unwrap_or_else(|| f.name());
        (findex as u32, name)
    });
    let natives = bytecode
        .natives
        .iter()
        .map(|n| (n.findex as u32, format!("{}@{}", n.lib, n.name)));
    ash_core::profile::set_static_names(functions.chain(natives));
}
