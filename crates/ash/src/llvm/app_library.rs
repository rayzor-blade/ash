//! `ash --dev` for Android: an app's library that carries the VM and the
//! program as bytecode, in place of compiled code, so that the running app can
//! take a new version of the program.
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
    /// The library to write, named `.so`.
    pub out: &'a Path,
    pub triple: &'a str,
    /// The VM library; `None` looks for it beside `ash`.
    pub vm: Option<&'a Path>,
    /// The app's static libraries, the window host among them.
    pub native_libs: &'a [PathBuf],
    pub abi_version: u32,
    pub quiet: bool,
}

/// The targets the VM compiles for: Android on a processor Cranelift supports.
const TARGETS: [&str; 2] = ["aarch64-linux-android", "x86_64-linux-android"];

/// The Android API level a development app is linked for: window hosts built on
/// the android-activity crate call a function Android added in it.
const API: u32 = 26;

pub fn build(request: &AppRequest<'_>) -> Result<()> {
    let AppRequest {
        file, out, triple, ..
    } = *request;
    if !TARGETS.contains(&triple) {
        bail!(
            "--dev makes an app library for {}, not {triple}",
            TARGETS.join(" or ")
        );
    }
    if out.extension().is_none_or(|e| e != "so") {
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
    std::fs::write(dir.join("app.c"), source(&primitives))?;
    let object = dir.join("app.o");
    let (compiler, args) = super::aot_link::compiler(triple, Some(API))?;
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
        Some(API),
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
fn source(primitives: &[String]) -> String {
    let declarations: String = primitives
        .iter()
        .map(|name| format!("extern void {name}(void) __attribute__((weak));\n"))
        .collect();
    let rows: String = primitives
        .iter()
        .map(|name| format!("    {{\"{name}\", {name}}},\n"))
        .collect();
    format!(
        "{declarations}\n\
         const struct {{ const char *name; void (*resolver)(void); }} ash_app_natives[] = {{\n\
         {rows}    {{0, 0}},\n\
         }};\n\n\
         __asm__(\".section .rodata.ash_app,\\\"a\\\"\\n\"\n\
         \x20       \".global ash_app_program\\n\"\n\
         \x20       \".global ash_app_program_end\\n\"\n\
         \x20       \"ash_app_program:\\n\"\n\
         \x20       \".incbin \\\"program.hl\\\"\\n\"\n\
         \x20       \"ash_app_program_end:\\n\"\n\
         \x20       \".previous\\n\");\n"
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_object_lists_each_primitive_and_ends_the_table() {
        let source = source(&["hlp_toy_one".to_string(), "hlp_toy_two".to_string()]);
        assert!(source.contains("extern void hlp_toy_one(void) __attribute__((weak));"));
        assert!(source.contains("{\"hlp_toy_two\", hlp_toy_two},\n    {0, 0},"));
        assert!(source.contains(".incbin \\\"program.hl\\\""));
    }

    #[test]
    fn only_android_targets_cranelift_supports_make_an_app_library() {
        let request = AppRequest {
            file: Path::new("main.hl"),
            out: Path::new("libmain.so"),
            triple: "armv7-linux-androideabi",
            vm: None,
            native_libs: &[],
            abi_version: 1,
            quiet: true,
        };
        let refused = build(&request).unwrap_err().to_string();
        assert!(refused.contains("aarch64-linux-android"), "{refused}");
    }
}
