//! Runs a program from the typed program on the runtime, with no `.hl` file and no opcodes: the
//! runtime's tables are built from the type table, and the bodies of the functions are the AIR
//! the lowering made, with the facts it attached.

use std::path::Path;
use std::sync::Arc;

use ash_core::air_pipeline::install_overlay;
use ash_core::native_lib::{self, NativeFunctionResolver};
use ash_interp::interpreter::{HLInterpreter, TierPreset, TieredConfig};
use ash_nair::lower::Module;
use ash_tast::Tast;
use ash_tast::format::{NONE, field_flag};

use crate::Program;

/// Lowers the program in `tast_bytes`, which starts in the static function `entry`, a
/// `Class.method`: the start-up function that makes the class and enum values, then the entry.
pub fn compile(tast_bytes: &[u8], entry: &str) -> crate::Result<Program> {
    compile_with(tast_bytes, entry, true)
}

/// [`compile`], with the facts the typed program adds kept or left off the functions.
pub fn compile_with(tast_bytes: &[u8], entry: &str, facts: bool) -> crate::Result<Program> {
    use ash_core::profile::scope;
    let tast = {
        let _p = scope("parse the typed program");
        Tast::parse(tast_bytes).map_err(|e| format!("not a TAST file: {e}"))?
    };
    let (class, method) = entry.rsplit_once('.').ok_or("the entry is Class.method")?;
    let mut module = {
        let _p = scope("type table");
        Module::new(tast)
    };
    let c = module
        .types
        .class_id(class)
        .ok_or_else(|| format!("no class {class}"))?;
    let rec = tast.classes()[c as usize];
    let field = (rec.fields_first.get()..rec.fields_first.get() + rec.fields_count.get())
        .find(|f| {
            let fr = &tast.fields()[*f as usize];
            tast.opt_string(fr.name) == Some(method)
                && fr.flags.get() & field_flag::STATIC != 0
                && fr.func.get() != NONE
        })
        .ok_or_else(|| format!("no static function {entry}"))?;
    let init = {
        let _p = scope("lower the start-up");
        module
            .lower_init_with_types(Some(field))
            .map_err(|e| format!("the start-up: {e}"))?
    };
    let mut lowered = {
        let _p = scope("lower the functions");
        module
            .lower_all(&[field])
            .map_err(|e| format!("lowering: {e}"))?
    };
    let start = init.findex;
    lowered.push(init);
    // the method tables name methods the program never calls: they are stubs
    let stubs = {
        let _p = scope("method table stubs");
        module
            .stubs_for_layouts(&lowered)
            .map_err(|e| format!("the method tables: {e}"))?
    };
    lowered.extend(stubs);
    // `NAIR_RUN_DUMP=<findex>` prints that function as lowered; `all` lists every one
    if let Ok(which) = std::env::var("NAIR_RUN_DUMP") {
        for l in &lowered {
            if which == "shl" {
                for b in &l.function.blocks {
                    for i in &b.instrs {
                        if let air::v2::ir::Instr::BinOp {
                            op: air::v2::ir::BinOp::Shl,
                            a,
                            b,
                            ..
                        } = i
                        {
                            eprintln!(
                                "{} {}: shl {:?} {:?}",
                                l.findex,
                                l.name,
                                module.types.table.types[l.function.value_ty(*a).0 as usize],
                                module.types.table.types[l.function.value_ty(*b).0 as usize]
                            );
                        }
                    }
                }
            } else if which == "all" {
                eprintln!("{} {}", l.findex, l.name);
            } else if which.parse() == Ok(l.findex) {
                eprintln!("{}\n{}", l.name, l.function.dump());
            }
        }
    }
    let _p = scope("build the program");
    crate::program_with(&module, lowered, start, facts)
}

/// How much of the runtime's ladder the program runs on.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Engines {
    /// The AIR walker alone.
    Interp,
    /// The walker, promoting hot functions as the runtime does for any program.
    Tiered,
    /// The walker, promoting each function at its first call.
    Eager,
    /// Every function compiled before its first call.
    Compiled,
    /// Every function compiled by LLVM alone before its first call.
    Llvm,
}

/// How a program is started.
#[derive(Clone, Copy, Debug)]
pub struct Options {
    pub engines: Engines,
    /// Fuse the allocations of recursive objects that are built and consumed at once, when the
    /// program is in the runtime's standalone contract.
    pub tree_fusion: bool,
    /// Say on standard error what tree fusion did.
    pub tree_fusion_log: bool,
}

impl Options {
    pub fn new(engines: Engines) -> Self {
        Options {
            engines,
            tree_fusion: true,
            tree_fusion_log: false,
        }
    }
}

/// Starts `program` on the runtime. `beside` is the directory its libraries are looked for in.
pub fn run(program: Program, beside: &Path, engines: Engines) -> anyhow::Result<()> {
    run_with(program, beside, Options::new(engines))
}

/// [`run`] with the options of how.
pub fn run_with(program: Program, beside: &Path, options: Options) -> anyhow::Result<()> {
    let engines = options.engines;
    // `NAIR_RUN_TIMES=1` says how long each part of starting took
    let times = std::env::var_os("NAIR_RUN_TIMES").is_some();
    let mut mark = std::time::Instant::now();
    let mut lap = |what: &str| {
        if times {
            eprintln!(
                "[nair_run] {what}: {:.1} ms",
                mark.elapsed().as_secs_f64() * 1000.0
            );
        }
        mark = std::time::Instant::now();
    };
    // a path that names the program, for the runtime's choices that read the directory
    let name = beside.join("nair.hl");
    native_lib::choose_std_linkage(&name);
    native_lib::init_std_library()?;
    // the hashes of names are the runtime's, which is up now
    lap("runtime up");
    if ash_core::profile::enabled() {
        ash_core::profile::set_static_names(program.names.iter().cloned());
    }
    let mut tables = program.bytecode;
    ash_core::bytecode::finish_types(&mut tables.types);
    lap("types finished");
    let mut module = program.module;
    // the same fusion of allocations the `ash` command makes of a program, here over AIR
    if options.tree_fusion && ash_core::tree_fusion::enabled() {
        match ash_core::tree_fusion::applicable(&tables) {
            Ok(()) => {
                let fused = ash_core::tree_fusion::fuse_air(&mut tables, Some(module.clone()))?;
                if options.tree_fusion_log {
                    for line in &fused.report {
                        eprintln!("[tree-fusion] {line}");
                    }
                }
                if let Some(overlay) = fused.overlay {
                    module = overlay;
                }
            }
            Err(e) if options.tree_fusion_log => eprintln!("[tree-fusion] not applicable: {e:#}"),
            Err(_) => {}
        }
    }
    lap("tree fusion");
    let bytecode = Arc::new(tables);
    let _overlay = install_overlay(&bytecode, module);
    // `NAIR_RUN_OPT=<findex>` prints that function as the engines get it, after the passes
    if let Some(findex) = std::env::var("NAIR_RUN_OPT")
        .ok()
        .and_then(|v| v.parse::<i32>().ok())
    {
        let module = ash_core::air_pipeline::AshModule::new(&bytecode);
        if let Some(f) = bytecode.functions.iter().find(|f| f.findex == findex) {
            let cfg = ash_core::air_pipeline::interpreter_config_for(f);
            match ash_core::air_pipeline::optimized_with_config(&module, f, cfg) {
                Ok(o) => eprintln!("{}", o.ir.dump()),
                Err(e) => eprintln!("the passes failed: {e:?}"),
            }
        }
    }
    let mut natives = NativeFunctionResolver::new();
    natives.discover_and_load_libraries(beside, &bytecode.natives, true)?;
    lap("natives");
    let mut interpreter = HLInterpreter::new(&bytecode, &natives);
    lap("interpreter");
    if engines != Engines::Interp {
        let mut config = TieredConfig {
            enabled: true,
            hot_reload: false,
            ..TierPreset::Application.to_config()
        };
        match engines {
            Engines::Eager => config.jit_threshold = 1,
            Engines::Compiled => config.compiled_only = true,
            Engines::Llvm => {
                config.compiled_only = true;
                config.tier_mode = ash_interp::interpreter::TierMode::Llvm;
            }
            _ => {}
        }
        interpreter.enable_tiered(&name, &natives, &bytecode, config)?;
    }
    lap("tiers");
    let result = {
        let _p = ash_core::profile::scope("run");
        interpreter.execute_entrypoint(&bytecode, &natives)
    };
    lap("program");
    interpreter.quiesce_promotions();
    // a compile thread may still read what the interpreter owns
    std::mem::forget(interpreter);
    std::mem::forget(_overlay);
    result.map(drop)
}
