//! Runs a `.hl` program the way `ash_vm::run` starts one, with no window host,
//! so a device can run programs from a shell. `RUN_MODE` picks the tier:
//! `app` (the default, the Application preset), `eager` (promote at the first
//! call), `compiled` (compile every function before its first call) or
//! `interp` (no tiers). On Android, `RUN_NOTAG=1` turns heap tagging off first.
//!
//! Build it for a device the way the static library is built, with
//! `--example run_hl` in place of `--crate-type staticlib`.

use ash_core::bytecode::BytecodeDecoder;
use ash_core::native_lib::{self, NativeFunctionResolver};
use ash_interp::interpreter::{HLInterpreter, TierPreset, TieredConfig};
use std::path::Path;
use std::sync::Arc;

#[cfg(target_os = "android")]
unsafe extern "C" {
    fn mallopt(option: i32, value: i32) -> i32;
}

fn main() {
    // M_BIONIC_SET_HEAP_TAGGING_LEVEL (-204) to M_HEAP_TAGGING_LEVEL_NONE (0).
    #[cfg(target_os = "android")]
    if std::env::var("RUN_NOTAG").is_ok() {
        let ok = unsafe { mallopt(-204, 0) };
        eprintln!("run_hl: heap tagging off, mallopt returned {ok}");
    }
    let path = std::env::args().nth(1).expect("usage: run_hl <program.hl>");
    if let Err(e) = run(Path::new(&path)) {
        eprintln!("run_hl: {e:#}");
        std::process::exit(1);
    }
}

fn run(program: &Path) -> anyhow::Result<()> {
    native_lib::choose_std_linkage(program);
    native_lib::init_std_library()?;

    let bytecode = Arc::new(BytecodeDecoder::decode(program)?);
    let mut natives = NativeFunctionResolver::new();
    let beside = program.parent().unwrap_or_else(|| Path::new("."));
    natives.discover_and_load_libraries(beside, &bytecode.natives, true)?;

    let mut config = TieredConfig {
        enabled: true,
        hot_reload: true,
        ..TierPreset::Application.to_config()
    };
    match std::env::var("RUN_MODE").as_deref() {
        Ok("eager") => config.jit_threshold = 1,
        Ok("compiled") => config.compiled_only = true,
        Ok("interp") => config.enabled = false,
        _ => {}
    }
    let mut interpreter = HLInterpreter::new(&bytecode, &natives);
    if config.enabled {
        interpreter.enable_tiered(program, &natives, &bytecode, config)?;
    }
    let result = interpreter.execute_entrypoint(&bytecode, &natives);
    interpreter.quiesce_promotions();
    std::mem::forget(interpreter);
    result.map(drop)
}
