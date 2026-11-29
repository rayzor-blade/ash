//! Turn the objects the emitter wrote into a native binary.
//!
//! There is no C compiler in this path and no C source. A C driver is used
//! purely because it knows where the platform's startup files and libc live;
//! it is the one subprocess here, because linking is what a linker does.
//! Everything else -- finding the runtime, staging it, naming it -- is done
//! in this file. In particular nothing shells out to `otool`,
//! `install_name_tool` or `codesign`: the runtime is built already carrying
//! the identity an HDLL expects (see `std/build.rs`), so staging a copy is
//! `fs::copy` and no signature is ever invalidated.
//!
//! Which runtime to link is not a preference. A program that loads an HDLL
//! must share one runtime with it: two copies in a process means two garbage
//! collectors, and they crash as soon as one meets the other's objects. So an
//! HDLL program links the runtime dynamically and finds it at `@rpath`, and a
//! program with no HDLL links the archive -- and could not link the shared
//! library anyway, since it references the runtime directly.

use std::path::{Path, PathBuf};
use std::process::Command;

use anyhow::{Result, anyhow, bail};

/// How the runtime is linked, which follows from whether the program loads an
/// HDLL rather than from anyone's choice.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Runtime {
    /// The archive, linked into the binary.
    Static,
    /// The shared library, staged beside the binary under HashLink's name.
    Shared,
}

/// Which command-line dialect the driver speaks. MSVC's differs in every
/// particular: `/Fe:` instead of `-o`, bare `.lib` names instead of `-l`, and
/// no notion of an rpath at all.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Dialect {
    Unix,
    Msvc,
}

struct Driver {
    program: String,
    dialect: Dialect,
    args: Vec<String>,
}

fn newest(paths: impl IntoIterator<Item = PathBuf>) -> Option<PathBuf> {
    paths
        .into_iter()
        .filter(|p| p.is_file())
        .filter_map(|p| {
            let t = std::fs::metadata(&p).and_then(|m| m.modified()).ok()?;
            Some((t, p))
        })
        .max_by_key(|(t, _)| *t)
        .map(|(_, p)| p)
}

/// What cargo calls the runtime here. MSVC produces `ash_std.lib` and, for the
/// shared build, an import library beside the DLL; everyone else uses the
/// `lib` prefix.
fn runtime_file_names_for(kind: Runtime, os: &str) -> Vec<&'static str> {
    match (kind, os) {
        (Runtime::Static, "windows") => vec!["ash_std.lib", "libash_std.a"],
        (Runtime::Static, _) => vec!["libash_std.a"],
        (Runtime::Shared, "windows") => vec![
            "libhl.dll.lib",
            "libhl.dll.a",
            "ash_std.dll.lib",
            "libash_std.dll.a",
        ],
        (Runtime::Shared, "macos") => vec!["libash_std.dylib"],
        (Runtime::Shared, _) => vec!["libash_std.so"],
    }
}

/// Where the runtime may be, in the order a user would expect.
///
/// Beside the executable first: that is where an install puts it, and it is
/// also where cargo puts it, so one rule covers both. Then the usual library
/// prefixes for a system-wide install. No build-tree paths are guessed --
/// somebody compiling a Haxe program has no `target/` directory, and the one
/// case where that layout matters is already covered by "beside the
/// executable".
fn runtime_candidates(kind: Runtime) -> Vec<PathBuf> {
    let mut roots: Vec<PathBuf> = Vec::new();
    if let Ok(exe) = std::env::current_exe() {
        if let Some(dir) = exe.parent() {
            roots.push(dir.to_path_buf());
            roots.push(dir.join("../lib"));
        }
    }
    if cfg!(windows) {
        if let Some(pf) = std::env::var_os("ProgramFiles") {
            roots.push(PathBuf::from(pf).join("ash"));
        }
    } else {
        roots.push(PathBuf::from("/usr/local/lib"));
        roots.push(PathBuf::from("/usr/lib"));
    }
    roots
        .into_iter()
        .flat_map(|r| {
            runtime_file_names_for(kind, std::env::consts::OS)
                .into_iter()
                .map(move |n| r.join(n))
        })
        .collect()
}

/// Where to keep a runtime unpacked from this binary, so it is written once
/// rather than per build. Beside the binary that will load it, which is what
/// `@rpath` resolves to anyway.
fn embedded_runtime_path(beside: &Path) -> PathBuf {
    let name = match std::env::consts::OS {
        "macos" => "libhl.dylib",
        "windows" => "libhl.dll",
        _ => "libhl.so",
    };
    beside.parent().unwrap_or(Path::new(".")).join(name)
}

/// The runtime to link against.
///
/// For a program that loads HDLLs there is always an answer: this binary
/// carries the shared runtime, so if none is installed it writes its own out
/// beside the executable being linked. The static archive cannot be produced
/// that way -- it is not embedded, because it would double the size of every
/// `ash` -- so a missing one is reported with the command that builds it.
pub fn find_runtime(kind: Runtime) -> Result<PathBuf> {
    if let Some(explicit) = std::env::var_os("ASH_RUNTIME") {
        let p = PathBuf::from(explicit);
        if p.is_file() {
            return Ok(p);
        }
        bail!("ASH_RUNTIME points at {}, which is not a file", p.display());
    }
    newest(runtime_candidates(kind)).ok_or_else(|| {
        anyhow!(
            "no {} runtime found beside {}, or in the usual library directories; \
             build one with `cargo build --release -p ash_std`, or name it with \
             ASH_RUNTIME",
            match kind {
                Runtime::Static => "static",
                Runtime::Shared => "shared",
            },
            std::env::current_exe()
                .ok()
                .and_then(|e| e.parent().map(|d| d.display().to_string()))
                .unwrap_or_else(|| ".".to_string())
        )
    })
}

fn target_os(triple: &str) -> Result<&'static str> {
    if let Some(mobile) = super::mobile_sdk::os(triple) {
        Ok(mobile)
    } else if triple.contains("windows") {
        Ok("windows")
    } else if triple.contains("darwin") || triple.contains("apple-macos") {
        Ok("macos")
    } else if triple.contains("linux") {
        Ok("linux")
    } else {
        bail!(
            "native executable linking is not configured for {triple}; use --emit-aot or a supported Linux, macOS, Windows, Android or iOS target"
        )
    }
}

fn cross_target(triple: &str) -> bool {
    !crate::target_abi::is_host_triple(triple)
}

fn rust_runtime_triple(triple: &str) -> String {
    triple
        .replacen("riscv64-", "riscv64gc-", 1)
        .replacen("riscv32-", "riscv32gc-", 1)
}

fn target_override(name: &str, triple: &str) -> Option<String> {
    for spelling in [triple.to_string(), rust_runtime_triple(triple)] {
        let key = spelling.replace('-', "_");
        for key in [key.clone(), key.to_ascii_uppercase()] {
            if let Ok(value) = std::env::var(format!("{name}_{key}")) {
                if !value.is_empty() {
                    return Some(value);
                }
            }
        }
    }
    None
}

fn target_setting(name: &str, triple: &str) -> Option<String> {
    target_override(name, triple).or_else(|| std::env::var(name).ok().filter(|v| !v.is_empty()))
}

fn target_runtime_candidates(kind: Runtime, triple: &str, os: &str) -> Vec<PathBuf> {
    target_candidates(runtime_file_names_for(kind, os), triple)
}

/// Where a target's library by one of `names` may be.
fn target_candidates(names: Vec<&'static str>, triple: &str) -> Vec<PathBuf> {
    let mut roots = Vec::new();
    if let Some(dir) = std::env::var_os("ASH_RUNTIME_DIR") {
        roots.push(PathBuf::from(dir).join(triple));
    }
    if let Ok(exe) = std::env::current_exe() {
        if let Some(dir) = exe.parent() {
            roots.push(dir.join(triple));
            roots.push(dir.join("../lib").join(triple));
        }
    }
    roots.push(PathBuf::from("/usr/local/lib/ash").join(triple));
    roots.push(PathBuf::from("/usr/lib/ash").join(triple));
    roots
        .into_iter()
        .flat_map(|r| names.clone().into_iter().map(move |n| r.join(n)))
        .collect()
}

/// The VM library an app library links, installed as a target's runtime is.
pub(super) fn find_vm_library(triple: &str) -> Result<PathBuf> {
    newest(target_candidates(vec!["libash_vm.a"], triple)).ok_or_else(|| {
        anyhow!(
            "no VM library for {triple}; install libash_vm.a in <ash-directory>/{triple}/ or \
             ASH_RUNTIME_DIR/{triple}/, or use --runtime PATH. Build it with `cargo rustc \
             --release -p ash_vm --target {triple} --crate-type staticlib`"
        )
    })
}

/// The C compiler for `triple`, with the arguments that select the target.
/// `android_api` is as in [`link_executable`].
pub(super) fn compiler(triple: &str, android_api: Option<u32>) -> Result<(String, Vec<String>)> {
    let driver = driver_for(triple, target_os(triple)?, android_api)?;
    Ok((driver.program, driver.args))
}

fn find_target_runtime(kind: Runtime, triple: &str, os: &str) -> Result<PathBuf> {
    if let Some(explicit) = target_setting("ASH_RUNTIME", triple) {
        let p = PathBuf::from(explicit);
        if p.is_file() {
            return Ok(p);
        }
        bail!("runtime for {triple} is not a file: {}", p.display());
    }
    if let Some(p) = newest(target_runtime_candidates(kind, triple, os)) {
        return Ok(p);
    }
    if !cross_target(triple) {
        return find_runtime(kind);
    }
    let rust_target = rust_runtime_triple(triple);
    bail!(
        "no {kind:?} runtime for {triple}; install {} in <ash-directory>/{triple}/ or ASH_RUNTIME_DIR/{triple}/, or use --runtime PATH. Build the target runtime with `cargo build --release -p ash_std --target {rust_target}`. The compiler's embedded runtime belongs to its host and cannot be used for a cross build",
        runtime_file_names_for(kind, os).join(" or ")
    )
}

fn driver_for(triple: &str, os: &str, android_api: Option<u32>) -> Result<Driver> {
    let cross = cross_target(triple);
    let key = triple.replace('-', "_").to_ascii_uppercase();
    let rust_key = rust_runtime_triple(triple)
        .replace('-', "_")
        .to_ascii_uppercase();
    let explicit = target_override("ASH_LINKER", triple)
        .or_else(|| std::env::var(format!("CARGO_TARGET_{key}_LINKER")).ok())
        .or_else(|| std::env::var(format!("CARGO_TARGET_{rust_key}_LINKER")).ok())
        .or_else(|| target_override("CC", triple))
        .or_else(|| std::env::var("ASH_LINKER").ok())
        // A bare `CC` names the host's compiler, which cannot link a phone's
        // program, so a mobile target looks past it to the platform SDK.
        .or_else(|| {
            if super::mobile_sdk::os(triple).is_some() {
                None
            } else {
                std::env::var("CC").ok()
            }
        });
    let preferred = if cross && triple.contains("windows-msvc") {
        vec!["clang-cl".into(), "clang".into()]
    } else if cross {
        vec![
            format!("{triple}-gcc"),
            format!("{}-gcc", triple.replace("-unknown-", "-")),
            "clang".into(),
        ]
    } else if os == "windows" {
        vec!["clang-cl".into(), "cl".into(), "clang".into(), "gcc".into()]
    } else {
        vec!["cc".into(), "clang".into(), "gcc".into()]
    };
    // A mobile target's compiler is found in the platform SDK, where the
    // platform's own tools put it; an explicit driver above still wins.
    if explicit.is_none() && super::mobile_sdk::os(triple).is_some() {
        let found = super::mobile_sdk::driver(triple, android_api)?;
        return Ok(Driver {
            program: found.program,
            args: found.args,
            dialect: Dialect::Unix,
        });
    }
    let candidates = if let Some(explicit) = explicit {
        vec![explicit]
    } else {
        preferred
    };
    let mut tried = Vec::new();
    for candidate in candidates {
        let mut words = if Path::new(&candidate).is_file() {
            vec![candidate.clone()]
        } else {
            shlex::split(&candidate)
                .ok_or_else(|| anyhow!("invalid quoting in linker command: {candidate}"))?
        };
        if words.is_empty() {
            continue;
        }
        let program = words.remove(0);
        let name = Path::new(&program)
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or(&program);
        let msvc = name == "cl" || name == "clang-cl";
        let mut args = words;
        if cross {
            if name.contains("clang") {
                args.push(format!("--target={triple}"));
                // Apple's linker links either architecture of macOS; lld is
                // only needed to leave it.
                if !(os == "macos" && cfg!(target_os = "macos")) {
                    args.push("-fuse-ld=lld".into());
                }
            } else if name == "zig" {
                if args.first().map(String::as_str) != Some("cc") {
                    args.insert(0, "cc".into());
                }
                let arch = triple.split('-').next().unwrap();
                let abi = if triple.ends_with("-musl") {
                    "-musl"
                } else if triple.ends_with("-gnu") {
                    "-gnu"
                } else if triple.ends_with("-msvc") {
                    "-msvc"
                } else {
                    ""
                };
                args.extend(["-target".into(), format!("{arch}-{os}{abi}")]);
            } else {
                let probe = Command::new(&program)
                    .args(&args)
                    .arg("-dumpmachine")
                    .output();
                if !probe.is_ok_and(|p| {
                    p.status.success()
                        && compatible_driver(String::from_utf8_lossy(&p.stdout).trim(), triple)
                }) {
                    tried.push(format!("{candidate} (does not target {triple})"));
                    continue;
                }
            }
        }
        if let Some(sysroot) = target_setting("ASH_SYSROOT", triple) {
            args.push(if msvc {
                format!("/winsysroot:{sysroot}")
            } else {
                format!("--sysroot={sysroot}")
            });
        } else if cross && os == "macos" && cfg!(target_os = "macos") {
            if let Ok(sdk) = Command::new("xcrun").arg("--show-sdk-path").output() {
                if sdk.status.success() {
                    args.push(format!(
                        "--sysroot={}",
                        String::from_utf8_lossy(&sdk.stdout).trim()
                    ));
                }
            }
        }
        let ok = Command::new(&program)
            .arg(if msvc { "/?" } else { "--version" })
            .output()
            .is_ok_and(|o| o.status.success());
        if ok {
            return Ok(Driver {
                program,
                args,
                dialect: if msvc { Dialect::Msvc } else { Dialect::Unix },
            });
        }
        tried.push(candidate);
    }
    bail!(
        "no linker driver for {triple} (tried {}); set ASH_LINKER_{}, and ASH_SYSROOT_{} when the driver needs a target SDK/libc",
        tried.join(", "),
        triple.replace('-', "_"),
        triple.replace('-', "_")
    )
}

fn compatible_driver(driver: &str, triple: &str) -> bool {
    crate::target_abi::same_native_abi(driver, triple)
}

/// The system libraries a Rust staticlib needs, and the search paths an HDLL
/// program needs.
///
/// An HDLL imports the runtime by HashLink's name, so a binary that loads one
/// needs an rpath pointing at its own directory. Without it `dlopen` refuses
/// the HDLL with "no LC_RPATH's found", which reads as the HDLL being missing
/// when it is sitting right there. A binary with no HDLL is unaffected: an
/// rpath nobody consults costs nothing. Windows has no rpath and needs none --
/// the loader searches the executable's own directory first.
///
/// `ASH_LINK_ARGS` is appended verbatim, for a platform whose system libraries
/// have moved since this was written.
fn platform_args(dialect: Dialect, os: &str, triple: &str) -> Result<Vec<String>> {
    let base: &[&str] = match (dialect, os) {
        (Dialect::Msvc, _) => &[
            // The C runtime is named rather than selected with `/MD`. That
            // flag picks a runtime for a COMPILATION, and this invocation
            // compiles nothing -- every input is already an object or a
            // library -- so it has nothing to attach to and leaves the UCRT
            // half linked: `legacy_stdio_definitions.lib` below resolves
            // `_vsscanf_l`, and then nothing provides the
            // `__stdio_common_vsscanf` it forwards to. That is what 53
            // unresolved externals looked like.
            //
            // These three are the dynamic CRT, which is what rustc's
            // x86_64-pc-windows-msvc target links, so the objects and
            // `ash_std` agree about which runtime they are in.
            "msvcrt.lib",
            "ucrt.lib",
            "vcruntime.lib",
            "kernel32.lib",
            "advapi32.lib",
            "bcrypt.lib",
            "ntdll.lib",
            "userenv.lib",
            "ws2_32.lib",
            // GetProcessMemoryInfo, which `Sys.processMemory` calls.
            "psapi.lib",
            "synchronization.lib",
            "dbghelp.lib",
            "legacy_stdio_definitions.lib",
        ],
        (Dialect::Unix, "windows") => &[
            "-lws2_32",
            "-lpsapi",
            "-luserenv",
            "-lbcrypt",
            "-lntdll",
            "-ladvapi32",
            "-lkernel32",
            "-ldbghelp",
        ],
        (Dialect::Unix, "macos") => &[
            "-framework",
            "CoreFoundation",
            "-framework",
            "Security",
            "-liconv",
            "-lm",
            "-Wl,-rpath,@executable_path",
            "-Wl,-rpath,@loader_path",
        ],
        // A static program: the app's `main` owns the process, and there is
        // no HDLL to find beside it, so no rpath.
        (Dialect::Unix, "ios") => &["-framework", "CoreFoundation", "-liconv", "-lm"],
        // Bionic has libc, libm and libdl but no separate libpthread. The page
        // size is the one Android 15 devices require of every library.
        (Dialect::Unix, "android") => &["-ldl", "-lm", "-Wl,-z,max-page-size=16384"],
        (Dialect::Unix, _) => &[
            "-lpthread",
            "-ldl",
            "-lm",
            "-Wl,-rpath,$ORIGIN",
            "-Wl,--export-dynamic",
        ],
    };
    let mut args: Vec<String> = base.iter().map(|s| (*s).to_string()).collect();
    if let Some(extra) = target_setting("ASH_LINK_ARGS", triple) {
        args.extend(
            shlex::split(&extra).ok_or_else(|| anyhow!("invalid quoting in ASH_LINK_ARGS"))?,
        );
    }
    Ok(args)
}

/// How one link input is passed. A static library of a program that links its
/// natives is the program's own, each reached by a weak reference, which pulls
/// no archive member: the whole archive goes in. A phone always links its
/// natives; a desktop program does when `linked_natives` says so.
fn object_args(object: &Path, os: &str, linked_natives: bool) -> Vec<std::ffi::OsString> {
    let archive = object.extension().is_some_and(|e| e == "a");
    let whole = archive && (os == "ios" || os == "android" || linked_natives && os != "windows");
    match (whole, os) {
        (true, "ios" | "macos") => vec![format!("-Wl,-force_load,{}", object.display()).into()],
        (true, _) => vec![
            "-Wl,--whole-archive".into(),
            object.into(),
            "-Wl,--no-whole-archive".into(),
        ],
        _ => vec![object.into()],
    }
}

fn run(command: &mut Command, what: &str) -> Result<()> {
    let output = command
        .output()
        .map_err(|e| anyhow!("could not run {what}: {e}"))?;
    if !output.status.success() {
        // The command line, not just its complaint. A driver's own error
        // names a symbol and not the invocation that failed to resolve it,
        // so without this a link failure on a machine nobody has says which
        // library was missing and never which libraries were offered.
        bail!(
            "{what} failed ({}):\n  {}\n{}{}",
            output.status,
            rendered(command),
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
    }
    Ok(())
}

/// A command as something that could be pasted into a shell.
fn rendered(command: &Command) -> String {
    let mut out = command.get_program().to_string_lossy().into_owned();
    for arg in command.get_args() {
        let arg = arg.to_string_lossy();
        out.push(' ');
        if arg.contains(' ') {
            out.push('"');
            out.push_str(&arg);
            out.push('"');
        } else {
            out.push_str(&arg);
        }
    }
    out
}

/// The names an HDLL may import the runtime by, on this platform.
///
/// Both are needed on Unix: upstream HDLLs link the versioned name, ash's own
/// `sdl.hdll` links the bare one.
///
/// `abi` selects that versioned name, because it tracks the HashLink
/// generation the HDLLs were built against rather than anything about ash:
/// 1.x HDLLs import `libhl.1.dylib`, HashLink 2.x imports `libhl.2.dylib`.
/// The layouts are the same across those releases (see
/// `crates/ash/tests/hl_abi.rs`), so one runtime can answer to either -- but
/// only under the name the loader actually asks for.
fn staged_runtime_names(abi: u32, os: &str) -> Vec<String> {
    match os {
        "macos" => vec!["libhl.dylib".into(), format!("libhl.{abi}.dylib")],
        "windows" => vec!["libhl.dll".into(), format!("libhl.{abi}.dll")],
        _ => vec!["libhl.so".into(), format!("libhl.so.{abi}")],
    }
}

/// Copy the runtime beside the binary under the names an HDLL may import.
///
/// A copy, not a symlink: creating one on Windows needs Developer Mode or
/// administrator rights. Nothing is patched afterwards, because the library
/// was built carrying `@rpath/libhl.dylib` (`libhl.so`) as its own identity,
/// so every copy already answers to the name the loader will ask for, and
/// dyld treats them as the one image they are.
fn stage_runtime(runtime: &Path, beside: &Path, abi: u32, quiet: bool, os: &str) -> Result<()> {
    // On Windows the linker was given an import library; the library to stage
    // is the DLL beside it.
    let source = if os == "windows" {
        let dll = runtime.with_extension("").with_extension("dll");
        if dll.is_file() {
            dll
        } else {
            runtime.to_path_buf()
        }
    } else {
        runtime.to_path_buf()
    };
    let dir = beside.parent().unwrap_or(Path::new("."));
    let names = staged_runtime_names(abi, os);
    for name in &names {
        let dest = dir.join(name);
        if dest == source {
            continue;
        }
        // Replaced, not rewritten in place: macOS caches a signature by
        // inode, so overwriting a staged dylib a process has mapped gets the
        // next one killed for an invalid page.
        let _ = std::fs::remove_file(&dest);
        std::fs::copy(&source, &dest)
            .map_err(|e| anyhow!("stage {} beside the binary: {e}", dest.display()))?;
    }
    if !quiet {
        eprintln!(
            "\n[ash] staged {} beside the binary as {}",
            source.display(),
            names.join(" and ")
        );
    }
    Ok(())
}

/// Link `objects` into the executable `out`.
///
/// With [`Runtime::Shared`] the runtime is also staged beside `out`, so the
/// result runs from its own directory with the HDLLs next to it and nothing
/// else to arrange.

/// Whether this triple wants the wasm linker rather than a C driver.
pub fn is_wasm_triple(triple: &str) -> bool {
    let lower = triple.to_ascii_lowercase();
    lower.starts_with("wasm32") || lower.starts_with("wasm64")
}

/// A wasm link needs three things a native link does not, and each can be
/// missing on its own: a linker that speaks wasm, a libc built for it, and an
/// ash runtime compiled for it. They are looked up separately so the error
/// says which one is absent.
/// The ash runtime built for wasm: one relocatable object holding `ash_std`,
/// a wasi libc and `libsetjmp`, joined when ash was built.
///
/// Same places as the native runtime, plus a subdirectory named for the
/// target, because a machine that builds for both has two files that mean the
/// same thing.
pub fn find_wasm_runtime(triple: &str) -> Result<PathBuf> {
    if let Some(explicit) = std::env::var_os("ASH_RUNTIME") {
        let p = PathBuf::from(explicit);
        if p.is_file() {
            return Ok(p);
        }
        bail!("ASH_RUNTIME points at {}, which is not a file", p.display());
    }
    let mut roots: Vec<PathBuf> = Vec::new();
    if let Ok(exe) = std::env::current_exe() {
        if let Some(dir) = exe.parent() {
            roots.push(dir.join(triple));
            roots.push(dir.to_path_buf());
            roots.push(dir.join("../lib").join(triple));
            roots.push(dir.join("../lib"));
        }
    }
    roots.push(PathBuf::from("/usr/local/lib").join(triple));
    roots.push(PathBuf::from("/usr/lib").join(triple));
    newest(roots.into_iter().map(|r| r.join(RUNTIME_OBJECT))).ok_or_else(|| {
        anyhow!(
            "no {RUNTIME_OBJECT} for {triple} found beside {}, or in the usual library \
             directories. Put it in a directory named {triple} beside ash, or name it \
             with ASH_RUNTIME. To build it:\n\n  \
             cargo rustc -p ash_std --target {triple} --release --crate-type staticlib\n  \
             rust-lld -flavor wasm -r -o {triple}/{RUNTIME_OBJECT} \\\n    \
             --whole-archive target/{triple}/release/libash_std.a --no-whole-archive \\\n    \
             -L<wasi-sysroot>/lib/{triple} -lc -lsetjmp\n\n\
             --no-whole-archive matters: without it libc's crt1 and long-double printf \
             come too, and the module then imports __main_argc_argv and __multc3",
            std::env::current_exe()
                .ok()
                .and_then(|e| e.parent().map(|d| d.display().to_string()))
                .unwrap_or_else(|| ".".to_string())
        )
    })
}

/// What the prelinked wasm runtime is called.
const RUNTIME_OBJECT: &str = "ash_runtime.o";

/// Link a wasm module.
///
/// No linker is spawned and nothing is searched for on the machine: ash
/// carries its own linker (`ash_wasm_link`) and links the program against one
/// runtime object. That is the whole reason the linker exists -- a Haxe
/// developer should not have to install LLVM or a wasi-sdk to build.
///
/// The result is a library rather than a command: it exports `main` and
/// `ash_module_init` and imports what only a host can answer, because a wasm
/// ash program cannot start itself. It has no fibers until a host lends it
/// suspension, and no sockets until a host lends it those.
/// Whether to instrument the module for fibers.
///
/// `ASH_WASM_FIBERS=1` turns it on; off, the linked module is exactly what
/// `emit` produced. Safe to run with: a module that never suspends behaves
/// the same either way. An env var rather than a flag, matching how every
/// other experimental codegen switch here is reached. See
/// `docs/internals/wasm-fibers.md`.
fn fiber_transform_requested() -> bool {
    matches!(
        std::env::var("ASH_WASM_FIBERS").as_deref(),
        Ok("1") | Ok("on") | Ok("yes")
    )
}

/// The wasm HDLLs shipped beside a program.
///
/// A native library for wasm is a `dylink.0` side module and arrives the way
/// an HDLL always has: dropped next to the program. Finding them here rather
/// than being told about them means the ABI this module exports is decided by
/// what is actually there to load -- and a program shipped with none keeps
/// the narrow ABI it had.
///
/// A file that is not a side module, or that cannot be read at all, is
/// skipped: the directory holds the program's own module, and may hold
/// anything else.
/// Read only enough of a file to rule it out, because the program's own
/// module is in the same directory and is megabytes.
fn head_looks_like_side_module(path: &Path) -> bool {
    use std::io::Read;
    let Ok(mut f) = std::fs::File::open(path) else {
        return false;
    };
    let mut head = [0u8; ash_wasm_link::SIDE_MODULE_PREFIX];
    let Ok(n) = f.read(&mut head) else {
        return false;
    };
    ash_wasm_link::looks_like_side_module(&head[..n])
}

fn side_modules_beside(out: &Path) -> Vec<(PathBuf, ash_wasm_link::SideModule)> {
    // `Path::new("f.wasm").parent()` is `Some("")`, not `None`, and reading
    // "" fails -- so a bare output name found no libraries and the program
    // got the narrow ABI without a word said. It then refused every library
    // at run time for want of `__indirect_function_table`, which reads as a
    // build that was never told about them rather than one that was told in
    // the wrong shape.
    let dir = match out.parent() {
        Some(p) if !p.as_os_str().is_empty() => p,
        _ => Path::new("."),
    };
    let Ok(entries) = std::fs::read_dir(dir) else {
        return Vec::new();
    };
    let mut found = Vec::new();
    for entry in entries.flatten() {
        let path = entry.path();
        if path == out || path.extension().and_then(|e| e.to_str()) != Some("wasm") {
            continue;
        }
        if !head_looks_like_side_module(&path) {
            continue;
        }
        let Ok(bytes) = std::fs::read(&path) else {
            continue;
        };
        if let Ok(Some(side)) = ash_wasm_link::read_side_module(&bytes) {
            found.push((path, side));
        }
    }
    found.sort_by(|a, b| a.0.cmp(&b.0));
    found
}

fn link_wasm_module(
    objects: &[PathBuf],
    out: &Path,
    triple: &str,
    kind: Runtime,
    runtime: Option<&Path>,
    fibers: bool,
    quiet: bool,
    library_primitives: &[String],
) -> Result<()> {
    let began = std::time::Instant::now();
    // A program that names an HDLL is not refused. A library shipped as a
    // `.wasm` side module beside the output is loaded at run time; any other
    // library's primitives resolve to the stub that raises when one is
    // REACHED -- the same treatment a native binary gives a primitive whose
    // library is missing, and it lets a program that merely mentions
    // `haxe.Http` run.
    //
    // Saying so is still worth it: the failure, if it comes, arrives at a call
    // deep in a library rather than here.
    let hdlls = side_modules_beside(out);
    if kind == Runtime::Shared && hdlls.is_empty() && !quiet {
        crate::progress::note(&format!(
            "[ash] this program names HDLLs and no .wasm side module is beside {}. \
             It will build and run; a primitive that is actually reached raises there.",
            out.display()
        ));
    }
    let runtime = match runtime {
        Some(p) if p.is_file() => p.to_path_buf(),
        Some(p) => bail!("runtime {} does not exist", p.display()),
        None => find_wasm_runtime(triple)?,
    };

    crate::progress::begin("linking", 0);
    let mut inputs = Vec::with_capacity(objects.len() + 1);
    let mut archives = Vec::new();
    for path in objects.iter().chain(std::iter::once(&runtime)) {
        let bytes = std::fs::read(path).map_err(|e| anyhow!("reading {}: {e}", path.display()))?;
        let name = path
            .file_name()
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_else(|| path.display().to_string());
        if ash_wasm_link::is_archive(&bytes) {
            archives.push(ash_wasm_link::read_archive(&name, &bytes)?);
        } else {
            inputs.push(ash_wasm_link::read(&name, &bytes)?);
        }
    }
    // Whether any archive member joined the link. A link where none did is the link it would
    // have been without the archive.
    let mut linked_members = false;
    if !archives.is_empty() {
        let sizes: Vec<(String, usize)> = archives.iter().map(|a| (a.name.clone(), a.len())).collect();
        let pulled = ash_wasm_link::pull(&inputs, archives)?;
        // A link has one namespace. A primitive the program calls through a library's
        // `hlp_<name>` entry would reach the other definition if one won.
        let clashes = pulled.shadowed_named(library_primitives);
        if !clashes.is_empty() {
            let list: Vec<String> = clashes
                .iter()
                .map(|c| format!("{} (defined in {} and in {})", c.symbol, c.member, c.kept))
                .collect();
            bail!(
                "the program binds primitives to a library whose entries are also defined elsewhere in the link, so each call would reach the other definition: {}. Rename the primitives in the library.",
                list.join(", ")
            );
        }
        linked_members = !pulled.objects.is_empty();
        if !quiet {
            for ((name, total), taken) in sizes.iter().zip(&pulled.taken) {
                crate::progress::note(&format!("[ash] {name}: {taken} of {total} members linked"));
            }
            if !pulled.shadowed.is_empty() {
                let mut names: Vec<&str> = pulled.shadowed.iter().map(|s| s.symbol.as_str()).collect();
                names.sort_unstable();
                names.dedup();
                let more = names.len().saturating_sub(8);
                names.truncate(8);
                crate::progress::note(&format!(
                    "[ash] {} definitions in those members were dropped for ones already in the link: {}{}",
                    pulled.shadowed.len(),
                    names.join(", "),
                    if more > 0 { format!(" and {more} more") } else { String::new() },
                ));
            }
        }
        if !quiet && !pulled.stubbed.is_empty() {
            let mut names: Vec<&str> = pulled.stubbed.iter().map(String::as_str).collect();
            let more = names.len().saturating_sub(8);
            names.truncate(8);
            crate::progress::note(&format!(
                "[ash] {} functions those members name are defined nowhere; calling one traps: {}{}",
                pulled.stubbed.len(),
                names.join(", "),
                if more > 0 { format!(" and {more} more") } else { String::new() },
            ));
        }
        // The runtime stays last, as it is without archives.
        let runtime_object = inputs.pop().expect("the runtime is an input");
        inputs.extend(pulled.objects);
        inputs.push(runtime_object);
    }
    crate::air_disk_cache::stage("wasm_inputs", began.elapsed());
    // Fibers are opt-in and off by default, so a normal build gets a module
    // byte-identical to the one it got before the transform existed. Turning
    // them on refuses loudly if the program has no suspend point rather than
    // paying for the rewrite to produce something that can never suspend --
    // which is what a module that never imports `env.ash_host_fiber_yield`
    // would be.
    if !hdlls.is_empty() && !quiet {
        crate::progress::note(&format!(
            "[ash] {} native {} beside the output will be loaded at run time, so this \
             module exports the memory, table and {} runtime {} they import.",
            hdlls.len(),
            if hdlls.len() == 1 {
                "library"
            } else {
                "libraries"
            },
            hdlls.iter().map(|(_, s)| s.functions.len()).sum::<usize>(),
            if hdlls.iter().map(|(_, s)| s.functions.len()).sum::<usize>() == 1 {
                "function"
            } else {
                "functions"
            },
        ));
    }
    let mut hdll_data: Vec<String> = hdlls
        .iter()
        .flat_map(|(_, side)| side.data.clone())
        .collect();
    hdll_data.sort();
    hdll_data.dedup();
    let mut hdll_host_imports: Vec<String> = hdlls
        .iter()
        .flat_map(|(_, side)| side.host_functions.clone())
        .collect();
    hdll_host_imports.sort();
    hdll_host_imports.dedup();
    let mut hdll_imports: Vec<String> = hdlls
        .into_iter()
        .flat_map(|(_, side)| side.functions)
        .collect();
    if !hdll_imports.is_empty() {
        // Not imported by any library, but needed to load one: a side module
        // is position-independent and its static data has to be placed
        // somewhere, and it must come from the program's own allocator so
        // that one allocator owns the whole heap.
        hdll_imports.push("malloc".to_string());
    }
    hdll_imports.sort();
    hdll_imports.dedup();
    let opts = ash_wasm_link::LinkOptions {
        fibers: fibers || fiber_transform_requested(),
        // What the threads target is for: every thread instantiates this same
        // module, so the memory has to be one the host makes and they all
        // share, and the data has to be written into it once rather than once
        // per instance.
        shared_memory: triple.ends_with("-threads"),
        // A library holds functions the program never calls, and they name things no host
        // supplies; only what is reached is imported.
        prune_imports: linked_members,
        hdll_imports,
        hdll_data,
        hdll_host_imports,
        ..Default::default()
    };
    if opts.fibers && !quiet {
        crate::progress::note(
            "[ash] fibers are on: instrumenting so a fiber can suspend inside this \
             module. It gets bigger and every call in the suspend set pays a check.",
        );
    }
    let (module, times) = ash_wasm_link::link_with_timings(inputs, &opts)?;
    for (name, elapsed) in [
        ("wasm_resolve", times.resolve), ("wasm_layout", times.layout),
        ("wasm_relocations", times.relocations), ("wasm_emit", times.emit),
        ("wasm_fibers", times.fibers),
    ] { crate::air_disk_cache::stage(name, elapsed); }
    std::fs::write(out, &module).map_err(|e| anyhow!("writing {}: {e}", out.display()))?;

    if !quiet {
        eprintln!(
            "[ash] linked {} ({} bytes) against {}",
            out.display(),
            module.len(),
            runtime.display()
        );
        crate::progress::note(
            "[ash] this is a wasm module, not a command: it exports `main` and \
             `ash_module_init`, and imports WASI plus what a sandbox cannot do \
             for itself: suspending a fiber, and sockets. Whatever embeds it \
             supplies those.",
        );
    }
    Ok(())
}

/// The window host's loop entry points an iOS program references weakly, so
/// that a program without the host still links.
const HOST_LOOP_SYMBOLS: [&str; 2] = ["xwindow_run_turns", "xwindow_set_turn_yield"];

/// What Android looks up by name in an app's shared library: the entry a
/// NativeActivity calls, and the functions Java binds through JNI.
const ANDROID_EXPORTS: [&str; 3] = ["ANativeActivity_*", "JNI_On*", "Java_*"];

/// Whether `out` is the shared library an Android app loads: an Android output
/// named `.so`.
fn android_library(os: &str, out: &Path) -> bool {
    os == "android" && out.extension().is_some_and(|e| e == "so")
}

/// The arguments that make an Android link a shared library exporting only
/// [`ANDROID_EXPORTS`], as the version script written to `script` lists them.
/// Every other reference resolves at link time, not on the device.
fn android_library_args(out: &Path, script: &Path) -> Result<Vec<String>> {
    let name = out
        .file_name()
        .ok_or_else(|| anyhow!("{} names no file", out.display()))?
        .to_string_lossy();
    // Patterns, not names: a library need not define every one of them.
    let exports: String = ANDROID_EXPORTS.iter().map(|p| format!("{p}; ")).collect();
    std::fs::write(script, format!("{{ global: {exports}local: *; }};\n"))?;
    Ok(vec![
        "-shared".into(),
        format!("-Wl,-soname,{name}"),
        format!("-Wl,--version-script={}", script.display()),
        "-Wl,--no-undefined".into(),
        // The log and the activity, window and asset calls of the platform.
        "-llog".into(),
        "-landroid".into(),
    ])
}

/// Fail when `library` exports nothing Android can call, which is what a link
/// without the window host produces.
fn require_android_entry(library: &Path) -> Result<()> {
    use object::{Object, ObjectSymbol};

    let data =
        std::fs::read(library).map_err(|e| anyhow!("could not read {}: {e}", library.display()))?;
    let file = object::File::parse(&*data)
        .map_err(|e| anyhow!("{} is not an object file: {e}", library.display()))?;
    let callable = file.dynamic_symbols().any(|s| {
        s.is_definition()
            && s.name().is_ok_and(|name| {
                ANDROID_EXPORTS
                    .iter()
                    .any(|p| name.starts_with(p.trim_end_matches('*')))
            })
    });
    if !callable {
        bail!(
            "{} exports nothing Android can call, so no app could start it. Pass the \
             window host that defines ANativeActivity_onCreate as --native-lib",
            library.display()
        );
    }
    Ok(())
}

/// `android_api` is the level an Android link is for when `ASH_ANDROID_API`
/// names none.
#[allow(clippy::too_many_arguments)]
pub fn link_executable(
    objects: &[PathBuf],
    out: &Path,
    triple: &str,
    kind: Runtime,
    runtime: Option<&Path>,
    abi: u32,
    wasm_fibers: bool,
    quiet: bool,
    native_symbols: &[String],
    android_api: Option<u32>,
) -> Result<()> {
    if objects.is_empty() {
        bail!("nothing to link");
    }
    if is_wasm_triple(triple) {
        return link_wasm_module(
            objects,
            out,
            triple,
            kind,
            runtime,
            wasm_fibers,
            quiet,
            native_symbols,
        );
    }
    let os = target_os(triple)?;
    let cross = cross_target(triple);
    // A mobile program is one static image the app loads: there is no library
    // to open beside it, and a second runtime is what the shared kind avoids.
    let kind = if super::mobile_sdk::os(triple).is_some() {
        Runtime::Static
    } else {
        kind
    };
    let runtime = match runtime {
        Some(p) if p.is_file() => p.to_path_buf(),
        Some(p) => bail!("runtime {} does not exist", p.display()),
        None => match find_target_runtime(kind, triple, os) {
            Ok(found) => found,
            Err(_)
                if !cross
                    && kind == Runtime::Shared
                    && target_setting("ASH_RUNTIME", triple).is_none() =>
            {
                let dest = embedded_runtime_path(out);
                crate::native_lib::write_embedded_runtime(&dest)?;
                dest
            }
            Err(e) => return Err(e),
        },
    };
    let driver = driver_for(triple, os, android_api)?;

    // On Windows an executable names the DLL it imports from, and that name
    // comes from the import library it was linked against. An HDLL's imports
    // name `libhl.dll`, so linking against `ash_std.dll.lib` would put two
    // runtimes in the process -- the very thing the shared runtime exists to
    // prevent. Say so rather than produce it.
    if kind == Runtime::Shared
        && os == "windows"
        && !runtime
            .file_name()
            .map(|n| n.to_string_lossy().starts_with("libhl"))
            .unwrap_or(false)
    {
        bail!(
            "on Windows an HDLL program must link an import library for libhl.dll, \
             not {}: the executable would import the runtime under a second name and \
             the process would hold two collectors. Stage the runtime as libhl.dll, \
             generate its import library, and point ASH_RUNTIME at it.",
            runtime.display()
        );
    }

    // A program whose natives come from archives names them for the link.
    let linked_natives = !native_symbols.is_empty();
    // Rust libraries beside the runtime each carry their own standard library.
    let isolated = if super::mobile_sdk::os(triple).is_some() || linked_natives {
        Some(super::rust_isolate::prepare(
            objects,
            &runtime,
            &super::rust_isolate::Tools {
                program: &driver.program,
                args: &driver.args,
                os,
            },
        )?)
    } else {
        None
    };
    let (objects, runtime): (&[PathBuf], &Path) = match &isolated {
        Some(prepared) => (&prepared.objects, &prepared.runtime),
        None => (objects, &runtime),
    };

    crate::progress::begin("linking", 0);
    let mut cmd = Command::new(&driver.program);
    cmd.args(&driver.args);
    for object in objects {
        cmd.args(object_args(object, os, linked_natives));
    }
    cmd.arg(&runtime);
    // The program weakly references these resolvers, and the window host's
    // loop entry points; Mach-O's linker only accepts an undefined weak
    // reference when it is told which ones.
    if os == "ios" {
        for symbol in native_symbols
            .iter()
            .map(String::as_str)
            .chain(HOST_LOOP_SYMBOLS)
        {
            cmd.arg(format!("-Wl,-U,_{symbol}"));
        }
    } else if os == "macos" {
        for symbol in native_symbols {
            cmd.arg(format!("-Wl,-U,_{symbol}"));
        }
    }
    match driver.dialect {
        Dialect::Unix => {
            cmd.arg("-o").arg(out);
        }
        Dialect::Msvc => {
            cmd.arg(format!("/Fe:{}", out.display()));
        }
    }
    cmd.args(platform_args(driver.dialect, os, triple)?);
    // The version script stays on disk until the linker has run.
    let library = android_library(os, out)
        .then(tempfile::tempdir)
        .transpose()?;
    if let Some(dir) = &library {
        cmd.args(android_library_args(out, &dir.path().join("exports.map"))?);
    }
    run(&mut cmd, &format!("{} (link)", driver.program))?;
    if library.is_some()
        && let Err(unusable) = require_android_entry(out)
    {
        let _ = std::fs::remove_file(out);
        return Err(unusable);
    }

    if kind == Runtime::Shared {
        stage_runtime(&runtime, out, abi, quiet, os)?;
    }
    if !quiet {
        let bytes = std::fs::metadata(out).map(|m| m.len()).unwrap_or(0);
        eprintln!(
            "[ash] linked {} ({bytes} bytes) against {}",
            out.display(),
            runtime.display()
        );
    }
    Ok(())
}

#[cfg(test)]
mod cross_link_tests {
    use super::*;

    #[test]
    fn runtime_names_and_loader_paths_follow_the_output_platform() {
        assert_eq!(
            runtime_file_names_for(Runtime::Shared, "macos"),
            ["libash_std.dylib"]
        );
        assert_eq!(
            runtime_file_names_for(Runtime::Shared, "linux"),
            ["libash_std.so"]
        );
        assert!(runtime_file_names_for(Runtime::Shared, "windows").contains(&"libhl.dll.lib"));
        assert_eq!(
            staged_runtime_names(2, "windows"),
            ["libhl.dll", "libhl.2.dll"]
        );
        let linux = platform_args(Dialect::Unix, "linux", "x86_64-unknown-linux-gnu").unwrap();
        assert!(linux.contains(&"-Wl,-rpath,$ORIGIN".into()));
        assert!(!linux.contains(&"-framework".into()));
        let mac = platform_args(Dialect::Unix, "macos", "aarch64-apple-darwin").unwrap();
        assert!(mac.contains(&"CoreFoundation".into()));
        assert!(!mac.contains(&"-ldl".into()));
    }

    #[test]
    fn a_phone_target_links_a_static_program_with_its_platform_libraries() {
        assert_eq!(target_os("aarch64-linux-android").unwrap(), "android");
        assert_eq!(target_os("aarch64-apple-ios-sim").unwrap(), "ios");
        let ios = platform_args(Dialect::Unix, "ios", "aarch64-apple-ios-sim").unwrap();
        assert!(ios.contains(&"CoreFoundation".into()));
        assert!(!ios.iter().any(|a| a.contains("rpath")));
        let android = platform_args(Dialect::Unix, "android", "aarch64-linux-android").unwrap();
        assert!(android.contains(&"-ldl".into()));
        assert!(!android.contains(&"-lpthread".into()));
    }

    #[test]
    fn only_an_android_output_named_so_is_a_library() {
        assert!(android_library("android", Path::new("out/libmain.so")));
        assert!(!android_library("android", Path::new("out/app")));
        assert!(!android_library("linux", Path::new("libmain.so")));
        assert!(!android_library("ios", Path::new("libmain.so")));
    }

    #[test]
    fn an_android_library_exports_only_what_android_looks_up() {
        let dir = tempfile::tempdir().unwrap();
        let script = dir.path().join("exports.map");
        let args = android_library_args(Path::new("build/libmain.so"), &script).unwrap();
        assert!(args.contains(&"-shared".into()));
        assert!(args.contains(&"-Wl,-soname,libmain.so".into()));
        assert_eq!(
            std::fs::read_to_string(&script).unwrap(),
            "{ global: ANativeActivity_*; JNI_On*; Java_*; local: *; };\n"
        );
    }

    #[test]
    fn a_host_driver_is_not_a_cross_linker() {
        assert!(!compatible_driver(
            "aarch64-apple-darwin",
            "x86_64-unknown-linux-gnu"
        ));
        assert!(!compatible_driver(
            "x86_64-linux-gnu",
            "x86_64-unknown-linux-musl"
        ));
        assert!(!compatible_driver(
            "x86_64-w64-mingw32",
            "x86_64-pc-windows-msvc"
        ));
        assert!(compatible_driver(
            "x86_64-linux-gnu",
            "x86_64-unknown-linux-gnu"
        ));
        assert!(target_os("riscv64-unknown-elf").is_err());
    }

    #[test]
    fn foreign_runtime_search_stays_inside_target_directories() {
        let triple = "x86_64-unknown-linux-gnu";
        let paths = target_runtime_candidates(Runtime::Static, triple, "linux");
        assert!(!paths.is_empty());
        assert!(paths.iter().all(|p| p.parent().unwrap().ends_with(triple)));
    }
}
