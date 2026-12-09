//! Runs a program from its TAST file on the runtime, with no `.hl` file.
//!
//!     cargo run -p ash_nair_hl --bin nair_run -- [--no-facts] [--tiered|--eager|--compiled|--llvm] program.tast Main.main

use ash_nair_hl::run::{Engines, compile_with, run};

fn main() {
    let mut args: Vec<String> = std::env::args().skip(1).collect();
    // `--no-facts` leaves off what the typed program adds, to see what it is worth
    let facts = !args.iter().any(|a| a == "--no-facts");
    args.retain(|a| a != "--no-facts");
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
    let [tast, entry] = args.as_slice() else {
        eprintln!(
            "usage: nair_run [--no-facts] [--tiered|--eager|--compiled|--llvm] program.tast Class.method"
        );
        std::process::exit(2);
    };
    let bytes = std::fs::read(tast).expect("read the TAST file");
    let program = match compile_with(&bytes, entry, facts) {
        Ok(p) => p,
        Err(e) => {
            eprintln!("nair_run: {e}");
            std::process::exit(1);
        }
    };
    let beside = std::path::Path::new(tast)
        .parent()
        .map(std::path::Path::to_path_buf)
        .unwrap_or_default();
    if let Err(e) = run(program, &beside, engines) {
        eprintln!("nair_run: {e:#}");
        std::process::exit(1);
    }
}
