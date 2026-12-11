//! Runs a program from its TAST file on the runtime, with no `.hl` file.
//!
//!     cargo run -p ash_nair_hl --bin nair_run -- [--no-facts] [--no-tree-fusion] [--tree-fusion-log] [--tiered|--eager|--compiled|--llvm] program.tast Main.main

use ash_nair_hl::run::{Engines, Options, compile_with, run_with};

// The same allocator the `ash` command uses on Linux, so runs of the two compare like for like.
#[cfg(target_os = "linux")]
#[global_allocator]
static GLOBAL: tikv_jemallocator::Jemalloc = tikv_jemallocator::Jemalloc;

fn main() {
    // Before anything can reach LLVM: its constructors are not in `.init_array` on this
    // build (build.rs).
    #[cfg(all(target_os = "linux", feature = "llvm"))]
    ash_core::llvm_init::set_deferred(run_llvm_constructors);
    // `ASH_PROFILE` asks for the phases and the sampling the `ash` command reports
    ash_core::profile::init();
    let mut args: Vec<String> = std::env::args().skip(1).collect();
    // `--no-facts` leaves off what the typed program adds, to see what it is worth
    let facts = !args.iter().any(|a| a == "--no-facts");
    args.retain(|a| a != "--no-facts");
    let tree_fusion = !args.iter().any(|a| a == "--no-tree-fusion");
    let tree_fusion_log = args.iter().any(|a| a == "--tree-fusion-log");
    args.retain(|a| a != "--no-tree-fusion" && a != "--tree-fusion-log");
    let engines = match args.first().map(String::as_str) {
        Some("--tiered") => Engines::Tiered,
        Some("--interp") => Engines::Interp,
        Some("--eager") => Engines::Eager,
        Some("--compiled") => Engines::Compiled,
        Some("--llvm") => Engines::Llvm,
        _ => Engines::Interp,
    };
    if args.first().is_some_and(|a| a.starts_with("--")) {
        args.remove(0);
    }
    // The walker and the tiered ladder reach LLVM only when a promotion needs it; the
    // engines that compile before the first call may reach it from any thread, so they run
    // the constructors now, while there is one.
    #[cfg(feature = "llvm")]
    if matches!(engines, Engines::Compiled | Engines::Llvm) {
        ash_core::llvm_init::ensure();
    }
    let [tast, entry] = args.as_slice() else {
        eprintln!(
            "usage: nair_run [--no-facts] [--no-tree-fusion] [--tree-fusion-log] [--tiered|--eager|--compiled|--llvm] program.tast Class.method"
        );
        std::process::exit(2);
    };
    let bytes = std::fs::read(tast).expect("read the TAST file");
    let began = std::time::Instant::now();
    let program = match compile_with(&bytes, entry, facts) {
        Ok(p) => p,
        Err(e) => {
            eprintln!("nair_run: {e}");
            std::process::exit(1);
        }
    };
    // the program owns what it needs; nothing reads the file again
    drop(bytes);
    // `NAIR_RUN_TIMES=1` says how long lowering the typed program took, which a file never costs
    if std::env::var_os("NAIR_RUN_TIMES").is_some() {
        eprintln!(
            "[nair_run] lowered in {:.1} ms",
            began.elapsed().as_secs_f64() * 1000.0
        );
    }
    let beside = std::path::Path::new(tast)
        .parent()
        .map(std::path::Path::to_path_buf)
        .unwrap_or_default();
    let options = Options {
        tree_fusion,
        tree_fusion_log,
        ..Options::new(engines)
    };
    let code = match run_with(program, &beside, options) {
        Ok(()) => 0,
        Err(e) => {
            eprintln!("nair_run: {e:#}");
            1
        }
    };
    if std::env::var_os("NAIR_RUN_TIMES").is_some() {
        for line in ash_core::air_pipeline::pass_time_report()
            .into_iter()
            .chain(ash_core::air_pipeline::cache_report())
        {
            eprintln!("{line}");
        }
    }
    ash_core::profile::report();
    // Leave as the `ash` command does, without the process's `atexit` handlers: LLVM's tear down
    // the JIT state a promotion still running on a broker thread is using, and a program that
    // fusion makes quick can end while one is.
    ash_std::sys::exit_process(code)
}

/// Runs the LLVM static constructors the link moved out of `.init_array` (llvm-init.ld), in
/// link order, as the loader would have.
#[cfg(all(target_os = "linux", feature = "llvm"))]
unsafe extern "C" fn run_llvm_constructors() {
    type Ctor = unsafe extern "C" fn();
    unsafe extern "C" {
        static __ash_llvm_init_start: usize;
        static __ash_llvm_init_end: usize;
    }
    unsafe {
        let mut entry = &raw const __ash_llvm_init_start;
        let end = &raw const __ash_llvm_init_end;
        while entry < end {
            // `.ctors` lists may carry 0 and -1 as terminators.
            let f = *entry;
            if f != 0 && f != usize::MAX {
                std::mem::transmute::<usize, Ctor>(f)();
            }
            entry = entry.add(1);
        }
    }
}
