//! `ash --dev`: an app that carries the VM and the program as bytecode, in
//! place of compiled code, so that the running app can take a new version of
//! the program. On Android it is the library the activity loads; on the iOS
//! simulator it is the executable.
//!
//! The link is the VM library (`libash_vm.a`), the app's own libraries, and one
//! object made here, which holds the program and the table of primitives the
//! VM resolves natives from.

use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::process::Command;

use anyhow::{Context as _, Result, anyhow, bail};

use crate::bytecode::{BytecodeDecoder, DecodedBytecode};

/// What to build.
pub struct AppRequest<'a> {
    /// The program, compiled to bytecode.
    pub file: &'a Path,
    /// What to write: a library named `.so` for Android, an executable for iOS.
    pub out: &'a Path,
    pub triple: &'a str,
    /// The VM library; `None` looks for it beside `ash`.
    pub vm: Option<&'a Path>,
    /// The app's static libraries, the window host among them.
    pub native_libs: &'a [PathBuf],
    pub abi_version: u32,
    pub quiet: bool,
}

/// The targets the VM compiles for: Android and the iOS simulator, on a
/// processor Cranelift supports.
const TARGETS: [&str; 4] = [
    "aarch64-linux-android",
    "x86_64-linux-android",
    "aarch64-apple-ios-sim",
    "x86_64-apple-ios",
];

/// The Android API level a development app is linked for: window hosts built on
/// the android-activity crate call a function Android added in it.
const API: u32 = 26;

pub fn build(request: &AppRequest<'_>) -> Result<()> {
    let AppRequest {
        file, out, triple, ..
    } = *request;
    if triple == "aarch64-apple-ios" {
        bail!(
            "--dev does not make an app for an iOS device yet: a device cannot create code \
             while the app runs, which the VM's compiler does. Use aarch64-apple-ios-sim or \
             x86_64-apple-ios for the simulator"
        );
    }
    if !TARGETS.contains(&triple) {
        bail!(
            "--dev makes an app for {}, not {triple}",
            TARGETS.join(", ")
        );
    }
    let os = super::mobile_sdk::os(triple).ok_or_else(|| anyhow!("{triple} is not a phone"))?;
    let android_api = (os == "android").then_some(API);
    if os == "android" && out.extension().is_none_or(|e| e != "so") {
        bail!(
            "--dev makes an app library, so name the output libmain.so rather than {}",
            out.display()
        );
    }
    let vm = match request.vm {
        Some(path) => path.to_path_buf(),
        None => super::aot_link::find_vm_library(triple)?,
    };
    let program = BytecodeDecoder::decode(file)?;
    let primitives = primitives(&program, request.native_libs)?;

    let scratch = tempfile::tempdir()?;
    let dir = scratch.path();
    std::fs::copy(file, dir.join("program.hl"))
        .with_context(|| format!("reading {}", file.display()))?;
    std::fs::write(dir.join("app.c"), source(os, &primitives))?;
    let object = dir.join("app.o");
    let (compiler, args) = super::aot_link::compiler(triple, android_api)?;
    let compiled = Command::new(&compiler)
        .args(&args)
        .args(["-c", "-fPIC", "app.c", "-o"])
        .arg(&object)
        // `.incbin` names the program relative to here.
        .current_dir(dir)
        .output()
        .map_err(|e| anyhow!("could not run {compiler}: {e}"))?;
    if !compiled.status.success() {
        bail!(
            "{compiler} could not compile the app's program object:\n{}",
            String::from_utf8_lossy(&compiled.stderr)
        );
    }

    let mut objects = vec![object];
    objects.extend_from_slice(request.native_libs);
    super::aot_link::link_executable(
        &objects,
        out,
        triple,
        super::aot_link::Runtime::Static,
        Some(&vm),
        request.abi_version,
        false,
        request.quiet,
        &primitives,
        android_api,
    )
}

/// The `hlp_<name>` resolvers the VM may be asked for: those the program
/// declares from a library, and every one the app's libraries define, which a
/// later version of the program may declare. A library whose symbols cannot be
/// read, such as one of bitcode, is covered by the declarations alone.
fn primitives(program: &DecodedBytecode, native_libs: &[PathBuf]) -> Result<Vec<String>> {
    let mut names = BTreeSet::new();
    for native in &program.natives {
        let library = native.lib.strip_prefix('?').unwrap_or(&native.lib);
        if crate::native_lib::is_runtime_lib(library) {
            continue;
        }
        let symbol = format!("hlp_{}", native.name);
        if crate::native_lib::std_symbol_addr(&symbol).is_some() {
            bail!(
                "the primitive `{0}` of library `{library}` has the same name as ash_std's \
                 `{symbol}`, and an app links both into one image. Name the library's \
                 primitives with the library's prefix, as HashLink's libraries do \
                 (`{library}_{0}`).",
                native.name
            );
        }
        names.insert(symbol);
    }
    let defined = crate::archive::exported_symbols(native_libs);
    names.extend(defined.into_iter().filter(|name| {
        is_identifier(name)
            && name.starts_with("hlp_")
            && crate::native_lib::std_symbol_addr(name).is_none()
    }));
    if let Some(name) = names.iter().find(|name| !is_identifier(name)) {
        bail!("the program declares a primitive that no C symbol can be named for: {name:?}");
    }
    Ok(names.into_iter().collect())
}

fn is_identifier(name: &str) -> bool {
    name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
}

/// The C source of the app's object. The references are weak, so a primitive no
/// library defines is a null row the VM skips.
fn source(os: &str, primitives: &[String]) -> String {
    let declarations: String = primitives
        .iter()
        .map(|name| format!("extern void {name}(void) __attribute__((weak));\n"))
        .collect();
    let rows: String = primitives
        .iter()
        .map(|name| format!("    {{\"{name}\", {name}}},\n"))
        .collect();
    let table = format!(
        "{declarations}\n\
         const struct {{ const char *name; void (*resolver)(void); }} ash_app_natives[] = {{\n\
         {rows}    {{0, 0}},\n\
         }};\n"
    );
    format!("{table}\n{}", program_and_host(os))
}

/// The program's bytes between two symbols, and on iOS the window host's loop,
/// which the VM runs the program under.
fn program_and_host(os: &str) -> &'static str {
    if os == "ios" {
        // Mach-O prefixes C names with an underscore. The end of the program
        // is an alternate entry, so that the linker keeps it in the same piece
        // as the program's start.
        "extern int xwindow_run_turns(int (*)(void *), void *) __attribute__((weak));\n\
         extern void xwindow_set_turn_yield(void (*)(void)) __attribute__((weak));\n\
         const struct { void *run_turns; void *set_yield; } ash_app_host = {\n\
         \x20   (void *)xwindow_run_turns, (void *)xwindow_set_turn_yield,\n\
         };\n\n\
         __asm__(\".section __DATA,__ash_app\\n\"\n\
         \x20       \".p2align 4\\n\"\n\
         \x20       \".globl _ash_app_program\\n\"\n\
         \x20       \".globl _ash_app_program_end\\n\"\n\
         \x20       \".alt_entry _ash_app_program_end\\n\"\n\
         \x20       \"_ash_app_program:\\n\"\n\
         \x20       \".incbin \\\"program.hl\\\"\\n\"\n\
         \x20       \"_ash_app_program_end:\\n\"\n\
         \x20       \".text\\n\");\n"
    } else {
        "__asm__(\".section .rodata.ash_app,\\\"a\\\"\\n\"\n\
         \x20       \".global ash_app_program\\n\"\n\
         \x20       \".global ash_app_program_end\\n\"\n\
         \x20       \"ash_app_program:\\n\"\n\
         \x20       \".incbin \\\"program.hl\\\"\\n\"\n\
         \x20       \"ash_app_program_end:\\n\"\n\
         \x20       \".previous\\n\");\n"
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn request<'a>(triple: &'a str, out: &'a str) -> AppRequest<'a> {
        AppRequest {
            file: Path::new("main.hl"),
            out: Path::new(out),
            triple,
            vm: None,
            native_libs: &[],
            abi_version: 1,
            quiet: true,
        }
    }

    #[test]
    fn the_object_lists_each_primitive_and_ends_the_table() {
        let source = source(
            "android",
            &["hlp_toy_one".to_string(), "hlp_toy_two".to_string()],
        );
        assert!(source.contains("extern void hlp_toy_one(void) __attribute__((weak));"));
        assert!(source.contains("{\"hlp_toy_two\", hlp_toy_two},\n    {0, 0},"));
        assert!(source.contains(".incbin \\\"program.hl\\\""));
        assert!(!source.contains("ash_app_host"));
    }

    #[test]
    fn an_ios_object_names_its_symbols_for_mach_o_and_carries_the_hosts_loop() {
        let source = source("ios", &["hlp_toy_one".to_string()]);
        assert!(source.contains("\"_ash_app_program:"), "{source}");
        assert!(
            source.contains(".alt_entry _ash_app_program_end"),
            "{source}"
        );
        assert!(source.contains("(void *)xwindow_run_turns"), "{source}");
        assert!(source.contains("{\"hlp_toy_one\", hlp_toy_one},\n    {0, 0},"));
    }

    #[test]
    fn only_targets_the_vm_compiles_for_make_an_app() {
        let refused = build(&request("armv7-linux-androideabi", "libmain.so"))
            .unwrap_err()
            .to_string();
        assert!(refused.contains("aarch64-linux-android"), "{refused}");
        assert!(refused.contains("aarch64-apple-ios-sim"), "{refused}");
    }

    #[test]
    fn an_ios_device_is_refused_for_the_code_it_cannot_create() {
        let refused = build(&request("aarch64-apple-ios", "main"))
            .unwrap_err()
            .to_string();
        assert!(refused.contains("device cannot create code"), "{refused}");
        assert!(refused.contains("aarch64-apple-ios-sim"), "{refused}");
    }

    #[test]
    fn an_android_app_is_a_library_and_an_ios_app_is_not() {
        let refused = build(&request("aarch64-linux-android", "main"))
            .unwrap_err()
            .to_string();
        assert!(refused.contains("libmain.so"), "{refused}");
        // An iOS name has no extension to get wrong: the build goes on to look
        // for the VM library.
        let missing = build(&request("aarch64-apple-ios-sim", "main"));
        let refused = missing.unwrap_err().to_string();
        assert!(!refused.contains("libmain.so"), "{refused}");
    }
}
