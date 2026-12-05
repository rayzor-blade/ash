use std::env;
use std::fs;
use std::path::{Path, PathBuf};

/// See `std/build.rs::pin_libclang` — a libclang newer than the pinned bindgen
/// silently degrades every struct to an opaque blob rather than erroring, so
/// tie bindgen to the same LLVM 21 inkwell already requires.
fn pin_libclang() {
    println!("cargo:rerun-if-env-changed=LIBCLANG_PATH");
    println!("cargo:rerun-if-env-changed=LLVM_SYS_211_PREFIX");

    if env::var_os("LIBCLANG_PATH").is_some() {
        return;
    }
    let Some(prefix) = env::var_os("LLVM_SYS_211_PREFIX") else {
        return;
    };
    let prefix = PathBuf::from(prefix);
    // Windows LLVM ships libclang.dll in bin\, everything else uses lib/.
    let libdir = if cfg!(windows) && prefix.join("bin").join("libclang.dll").exists() {
        prefix.join("bin")
    } else {
        prefix.join("lib")
    };
    let has_libclang = ["libclang.so", "libclang.dylib", "libclang.dll"]
        .iter()
        .any(|n| libdir.join(n).exists())
        || fs::read_dir(&libdir).is_ok_and(|entries| {
            entries.flatten().any(|e| {
                e.file_name()
                    .to_string_lossy()
                    .starts_with("libclang-21.so")
            })
        });
    if has_libclang {
        #[allow(unused_unsafe)]
        unsafe {
            env::set_var("LIBCLANG_PATH", &libdir);
        }
    }
}

/// An Android target's headers are the NDK's.
#[allow(dead_code)]
#[path = "../../std/build_ndk.rs"]
mod ndk;

/// An iOS target's headers are Xcode's.
#[allow(dead_code)]
#[path = "../../std/build_apple.rs"]
mod apple;

fn generate_hl_bindings(out_dir: &Path) {
    let manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").expect("CARGO_MANIFEST_DIR"));
    let wrapper = manifest_dir.join("../../std/wrapper.h");
    let hl_header = manifest_dir.join("../../std/hl.h");

    println!("cargo:rerun-if-changed={}", wrapper.display());
    println!("cargo:rerun-if-changed={}", hl_header.display());

    // Same gate as std/build.rs: layout tests only when the headers being
    // parsed are the target's own. The macOS->Windows cross-check borrows
    // darwin headers, and asserting darwin struct sizes under MSVC layout
    // rules yields guaranteed E0080s that assert nothing about ash.
    let cross = env::var("HOST").unwrap_or_default() != env::var("TARGET").unwrap_or_default();

    let mut builder = bindgen::Builder::default()
        .header(wrapper.to_string_lossy().into_owned())
        .layout_tests(!cross)
        .parse_callbacks(Box::new(bindgen::CargoCallbacks::new()));
    // Unless the operator already told bindgen where the headers are.
    let target = env::var("TARGET").unwrap_or_default();
    let named = [
        format!("BINDGEN_EXTRA_CLANG_ARGS_{target}"),
        format!("BINDGEN_EXTRA_CLANG_ARGS_{}", target.replace('-', "_")),
        "BINDGEN_EXTRA_CLANG_ARGS".to_string(),
    ]
    .iter()
    .any(|name| env::var_os(name).is_some());
    if target.contains("android") && !named {
        builder = builder.clang_args(ndk::android_clang_args(&target));
    }
    if target.contains("apple-ios") && !named {
        builder = builder.clang_args(apple::ios_clang_args(&target));
    }

    let bindings = builder
        .generate()
        .expect("Unable to generate HL bindings");

    // Whitespace removed: without rustfmt on the machine, bindgen leaves raw
    // token spacing (`pub kind : hl_type_kind`).
    let squashed: String = bindings
        .to_string()
        .chars()
        .filter(|c| !c.is_whitespace())
        .collect();
    if !squashed.contains("pubkind:hl_type_kind") {
        panic!(
            "bindgen produced an opaque `hl_type` (no `kind` field) — the loaded \
             libclang is incompatible with the pinned bindgen release. Set \
             LIBCLANG_PATH to an LLVM 21 lib directory."
        );
    }

    // This bindgen predates the 2024 edition, whose extern blocks are
    // `unsafe extern`.
    let text = bindings
        .to_string()
        // Token-wise, not line-wise: without rustfmt on the machine bindgen
        // emits the whole file on one line.
        .replace("unsafe extern \"C\" {", "\u{1}")
        .replace("extern \"C\" {", "unsafe extern \"C\" {")
        .replace("\u{1}", "unsafe extern \"C\" {")
        .replace(
            "::std::slice::from_raw_parts(self.as_ptr(), len)",
            "unsafe { ::std::slice::from_raw_parts(self.as_ptr(), len) }",
        )
        .replace(
            "::std::slice::from_raw_parts_mut(self.as_mut_ptr(), len)",
            "unsafe { ::std::slice::from_raw_parts_mut(self.as_mut_ptr(), len) }",
        );
    fs::write(out_dir.join("hl_bindings.rs"), text).expect("Couldn't write HL bindings");
}

/// Emit a name -> address table for every native ash_std exports.
///
/// ash_std is linked into this binary as an rlib, but an rlib is an archive:
/// the linker pulls in only the members that satisfy an undefined symbol, so
/// 380-odd `#[no_mangle]` functions nothing references would simply not be
/// linked. Declaring each one in an `extern "C"` block and taking its address
/// creates that reference, which is what puts the object in the binary and
/// lets `std@` natives resolve without a dlopen.
///
/// The placeholder `fn hlp_x();` signatures are deliberate — the table only
/// ever takes addresses, never calls through them, and the real signature is
/// applied by the caller that already knows it from the bytecode.
fn generate_std_symbol_table(out_dir: &Path) {
    let std_src = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap()).join("../../std/src");

    // build.rs cannot ask rustc whether a cfg holds, but the five predicates
    // that actually guard an export are all decidable from the target.
    let target_os = env::var("CARGO_CFG_TARGET_OS").unwrap_or_default();
    let target_family = env::var("CARGO_CFG_TARGET_FAMILY").unwrap_or_default();
    let target_arch = env::var("CARGO_CFG_TARGET_ARCH").unwrap_or_default();
    let cfg_holds = |pred: &str| -> bool {
        let p = pred.trim();
        if p == "unix" {
            return target_family.split(',').any(|f| f == "unix") || target_os != "windows";
        }
        if p == "windows" {
            return target_os == "windows";
        }
        if let Some(v) = p.strip_prefix("target_arch") {
            return v.trim_start_matches([' ', '=']).trim().trim_matches('"') == target_arch;
        }
        if let Some(v) = p.strip_prefix("target_os") {
            return v.trim_start_matches([' ', '=']).trim().trim_matches('"') == target_os;
        }
        // The wasm module's shadow call stack exports exist only there.
        if let Some(v) = p.strip_prefix("target_family") {
            let want = v.trim_start_matches([' ', '=']).trim().trim_matches('"');
            return target_family.split(',').any(|f| f == want);
        }
        // An unrecognized guard is not silently dropped: including the symbol
        // makes the link fail loudly, which is the outcome that gets noticed.
        true
    };

    let mut names: Vec<String> = Vec::new();
    let mut files: Vec<PathBuf> = fs::read_dir(&std_src)
        .expect("ash_std source directory not found")
        .filter_map(|e| e.ok().map(|e| e.path()))
        .filter(|p| p.extension().is_some_and(|e| e == "rs"))
        .collect();
    files.sort();

    for f in &files {
        println!("cargo:rerun-if-changed={}", f.display());
        let text = fs::read_to_string(f).unwrap_or_default();
        let lines: Vec<&str> = text.lines().collect();
        for (i, line) in lines.iter().enumerate() {
            if !matches!(line.trim(), "#[no_mangle]" | "#[unsafe(no_mangle)]") {
                continue;
            }
            // Find the signature line. Other attributes may sit between —
            // #[inline(never)], #[cold] — and those contain parentheses, so
            // the scan skips attribute lines rather than stopping at the
            // first '('. Not every export is `extern "C"` either: a few are
            // plain `pub unsafe fn` carrying #[no_mangle], and they are just
            // as much part of the symbol table.
            let mut sig = String::new();
            for l in lines.iter().skip(i + 1).take(8) {
                let t = l.trim();
                if t.starts_with("#[") || t.starts_with("//") || t.is_empty() {
                    continue;
                }
                sig.push_str(t);
                sig.push(' ');
                if t.contains('(') {
                    break;
                }
            }
            let Some(rest) = sig.split(" fn ").nth(1) else {
                continue; // a #[no_mangle] static, not a function
            };
            let name: String = rest
                .chars()
                .take_while(|c| c.is_alphanumeric() || *c == '_')
                .collect();
            if name.is_empty() {
                continue;
            }
            // Walk back over the attributes attached to this item.
            let mut ok = true;
            for back in lines[..i].iter().rev().take(6) {
                let b = back.trim();
                if let Some(inner) = b.strip_prefix("#[cfg(").and_then(|x| x.strip_suffix(")]")) {
                    if !cfg_holds(inner) {
                        ok = false;
                    }
                } else if !b.starts_with("#[") && !b.starts_with("///") && !b.starts_with("//") {
                    break;
                }
            }
            if ok {
                names.push(name);
            }
        }
    }
    // The `simd` natives are exported by std/src/simd.rs from ash_simd's
    // primitive table, one `(body, hlp_<name>, shape)` tuple per line.
    let prims =
        PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap()).join("../ash_simd/src/prims.rs");
    println!("cargo:rerun-if-changed={}", prims.display());
    let text = fs::read_to_string(&prims).expect("ash_simd primitive table not found");
    for line in text.lines() {
        let Some(rest) = line.trim().strip_prefix('(') else {
            continue;
        };
        let mut fields = rest.split(',').map(str::trim);
        let (Some(_body), Some(export)) = (fields.next(), fields.next()) else {
            continue;
        };
        if export.starts_with("hlp_") {
            names.push(export.to_string());
        }
    }

    names.sort();
    names.dedup();

    let mut out = String::from("// @generated by build.rs from std/src/*.rs — do not edit.\n");
    out.push_str("unsafe extern \"C\" {\n");
    for n in &names {
        out.push_str(&format!("    fn {n}();\n"));
    }
    out.push_str("}\n\n");
    out.push_str(&format!(
        "/// The {} natives ash_std exports, resolvable without a dlopen.\n",
        names.len()
    ));
    out.push_str(
        "pub fn std_symbol_table() -> &'static std::collections::HashMap<&'static str, usize> {\n",
    );
    out.push_str(
        "    static T: std::sync::OnceLock<std::collections::HashMap<&'static str, usize>> =\n",
    );
    out.push_str("        std::sync::OnceLock::new();\n");
    out.push_str("    T.get_or_init(|| {\n");
    out.push_str(&format!(
        "        let mut m = std::collections::HashMap::with_capacity({});\n",
        names.len()
    ));
    for n in &names {
        out.push_str(&format!(
            "        m.insert(\"{n}\", {n} as *const () as usize);\n"
        ));
    }
    out.push_str("        m\n    })\n}\n");

    // An empty table would mean every `std@` native silently failing to
    // resolve, which is worth a hard stop rather than a warning nobody reads.
    assert!(
        names.len() > 100,
        "only {} ash_std natives found — the scanner in build.rs has stopped \
         matching how std/src declares its exports",
        names.len()
    );
    fs::write(out_dir.join("std_symbols.rs"), out).expect("write std_symbols.rs");
}

/// Ask an `llvm-config` for something, preferring the LLVM inkwell is bound
/// to. Returns `None` when no usable one is on this machine.
fn llvm_config(args: &[&str]) -> Option<String> {
    let mut candidates: Vec<PathBuf> = Vec::new();
    if let Some(prefix) = env::var_os("LLVM_SYS_211_PREFIX") {
        candidates.push(PathBuf::from(prefix).join("bin").join("llvm-config"));
    }
    candidates.push(PathBuf::from("llvm-config-21"));
    candidates.push(PathBuf::from("llvm-config"));
    for candidate in candidates {
        let Ok(out) = std::process::Command::new(&candidate).args(args).output() else {
            continue;
        };
        if out.status.success() {
            return Some(String::from_utf8_lossy(&out.stdout).trim().to_string());
        }
    }
    None
}

/// Compile the C++ the LLVM C API cannot express: a target machine's
/// exception model (`cpp/wasm_exception_model.cpp`), a call turned into an
/// invoke (`cpp/call_to_invoke.cpp`) and where MCJIT loaded an object's
/// sections (`cpp/jit_sections.cpp`), and reading one function body of a lazily
/// read module (`cpp/lazy_bodies.cpp`). Without it, a wasm build
/// is refused rather than emitted wrong and a compiled frame reports its
/// function's entry line, which is what the cfg carries.
fn build_wasm_exception_shim() {
    let cpp =
        PathBuf::from(env::var("CARGO_MANIFEST_DIR").expect("CARGO_MANIFEST_DIR")).join("cpp");
    let src = cpp.join("wasm_exception_model.cpp");
    let sections = cpp.join("jit_sections.cpp");
    let invoke = cpp.join("call_to_invoke.cpp");
    let lazy = cpp.join("lazy_bodies.cpp");
    println!("cargo:rerun-if-changed={}", lazy.display());
    println!("cargo:rerun-if-changed={}", src.display());
    println!("cargo:rerun-if-changed={}", invoke.display());
    println!("cargo:rerun-if-changed={}", sections.display());
    println!("cargo:rerun-if-env-changed=LLVM_SYS_211_PREFIX");
    println!("cargo:rustc-check-cfg=cfg(no_wasm_exception_shim)");

    let Some(cxxflags) = llvm_config(&["--cxxflags"]) else {
        println!(
            "cargo:warning=no llvm-config found, so ash is being built without the \
             wasm exception-model shim; --target wasm32-* will refuse to emit"
        );
        println!("cargo:rustc-cfg=no_wasm_exception_shim");
        return;
    };

    let mut build = cc::Build::new();
    // The warnings would all be LLVM's headers', reported on every build of a
    // file that is fifteen lines long.
    build
        .cpp(true)
        .warnings(false)
        .file(&src)
        .file(&sections)
        .file(&invoke)
        .file(&lazy);
    // Include paths, language level and the defines that decide LLVM's own
    // ABI, all of which must match the library being linked. Warning and
    // debug flags are dropped: they say nothing about compatibility and are
    // the ones a different host compiler is most likely to reject.
    for flag in cxxflags.split_whitespace() {
        let keep = flag.starts_with("-I")
            || flag.starts_with("/I")
            || flag.starts_with("-D")
            || flag.starts_with("/D")
            || flag.starts_with("-std")
            || flag.starts_with("/std")
            || flag.starts_with("-stdlib")
            || flag.starts_with("-f")
            || flag.starts_with("/EH");
        if keep {
            build.flag(flag);
        }
    }
    build.compile("ash_wasm_exception_model");
}

fn main() {
    air_cache_revision();
    pin_libclang();
    // The shim is LLVM C++; without the feature nothing links LLVM.
    if env::var_os("CARGO_FEATURE_LLVM").is_some() {
        build_wasm_exception_shim();
    } else {
        println!("cargo:rustc-check-cfg=cfg(no_wasm_exception_shim)");
    }
    let out_dir = PathBuf::from(env::var("OUT_DIR").unwrap());
    let target = env::var("TARGET").unwrap();

    // Generate target-specific HL C bindings in this crate's OUT_DIR.
    generate_hl_bindings(&out_dir);

    // Static resolution for std@ natives; see the function's own comment.
    generate_std_symbol_table(&out_dir);

    if env::var_os("CARGO_FEATURE_EMBEDDED_RUNTIME").is_some() {
        embed_runtime(&out_dir, &target);
    }
}

fn air_cache_revision() {
    use sha2::{Digest, Sha256};
    let root = PathBuf::from(env::var_os("CARGO_MANIFEST_DIR").unwrap()).join("../..");
    let mut files = Vec::new();
    fn collect(path: PathBuf, files: &mut Vec<PathBuf>) {
        if path.is_dir() {
            for entry in fs::read_dir(path).unwrap() {
                collect(entry.unwrap().path(), files);
            }
        } else if path.is_file() {
            files.push(path);
        }
    }
    for dir in ["crates/air", "crates/ash/src", "crates/ash/cpp", "std/src", "crates/hl_abi/src", "crates/ash_macro/src"] {
        let path = root.join(dir);
        println!("cargo:rerun-if-changed={}", path.display());
        collect(path, &mut files);
    }
    for name in ["Cargo.toml", "Cargo.lock", "crates/ash/build.rs", "crates/ash/Cargo.toml", "std/hl.h", "std/ash_future.h"] {
        let path = root.join(name);
        println!("cargo:rerun-if-changed={}", path.display());
        files.push(path);
    }
    files.sort();
    let mut hash = Sha256::new();
    for file in files {
        let name = file.strip_prefix(&root).unwrap().to_string_lossy();
        let bytes = fs::read(&file).unwrap();
        hash.update((name.len() as u64).to_le_bytes());
        hash.update(name.as_bytes());
        hash.update((bytes.len() as u64).to_le_bytes());
        hash.update(bytes);
    }
    let mut options: Vec<_> = env::vars().filter(|(k, _)| k.starts_with("CARGO_FEATURE_") || k == "TARGET").collect();
    options.sort();
    hash.update(format!("{options:?}"));
    println!("cargo:rustc-env=ASH_AIR_REVISION={:x}", hash.finalize());
}

/// Copy the ash_std cdylib into `OUT_DIR` for `include_bytes!`.
fn embed_runtime(out_dir: &Path, target: &str) {
    // MSVC drops the `lib` prefix on cdylibs: ash_std.dll, not libash_std.dll.
    let lib_filename = if target.contains("windows") {
        "ash_std.dll".to_string()
    } else if target.contains("apple") {
        "libash_std.dylib".to_string()
    } else {
        "libash_std.so".to_string()
    };

    // Where cargo puts the ash_std cdylib depends on whether a target triple
    // was requested. `cargo build` writes <target-dir>/debug/, while
    // `--target <triple>` (or a build.target in .cargo/config.toml) writes
    // <target-dir>/<triple>/debug/. The repo config is platform-neutral and
    // sets no target, so the triple-qualified path only exists when the
    // operator asks for it explicitly. Try both rather than assuming one.
    let target_dir = match env::var_os("CARGO_TARGET_DIR") {
        Some(dir) => PathBuf::from(dir),
        None => env::current_dir().unwrap().join("../../target"),
    };
    // PROFILE is "debug" or "release"; ash_std may only have been built in
    // debug, so fall back to it.
    let profile = env::var("PROFILE").unwrap_or_else(|_| "debug".to_string());
    // Two directories per profile because both spellings are real: `cargo
    // build` writes <target-dir>/<profile>/, `--target <triple>` writes
    // <target-dir>/<triple>/<profile>/, and which one a toolchain picks is not
    // ours to decide. Within a profile take the NEWEST rather than the first
    // that exists -- a leftover in the other directory is otherwise preferred
    // forever, and embedding a runtime older than the compiler that calls into
    // it is how a promotion ends up naming a helper no symbol answers to.
    let for_profile = |prof: &str| {
        vec![
            target_dir.join(target).join(prof).join(&lib_filename),
            target_dir.join(prof).join(&lib_filename),
        ]
    };
    let preferred = for_profile(&profile);
    let mut candidates = preferred.clone();
    if profile != "debug" {
        candidates.extend(for_profile("debug"));
    }

    for c in &candidates {
        println!("cargo:rerun-if-changed={}", c.display());
    }

    let newest_of = |paths: &[PathBuf]| -> Option<PathBuf> {
        paths
            .iter()
            .filter(|p| p.exists())
            .max_by_key(|p| fs::metadata(p).and_then(|m| m.modified()).ok())
            .cloned()
    };
    // The requested profile wins even when a debug build is newer: silently
    // running an unoptimized runtime under a release binary is its own trap,
    // and the profile mismatch below reports it when there is no alternative.
    let lib_path = newest_of(&preferred)
        .or_else(|| newest_of(&candidates))
        .unwrap_or_else(|| {
            panic!(
                "Could not find the ash_std cdylib to embed. Build it first:\n\
                 \x20   cargo build -p ash_std\n\
                 or build ash_core with default-features = false, which leaves \
                 the `embedded-runtime` feature off.\n\
                 Tried:\n{}",
                candidates
                    .iter()
                    .map(|p| format!("  {}\n", p.display()))
                    .collect::<String>()
            )
        });
    let lib_path = &lib_path;

    // The cdylib is embedded as-is; nothing here rebuilds it. So a runtime
    // older than the sources it was built from gets embedded silently, and the
    // mismatch only shows where the JIT emits a call to a helper that runtime
    // does not export -- a compile refusal at best, and on a program that
    // stages its own runtime beside it, at the point of use.
    let std_src_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR").expect("CARGO_MANIFEST_DIR"))
        .join("../../std/src");
    if let Some(newest) = newest_mtime(&std_src_dir) {
        let embedded = fs::metadata(lib_path).and_then(|m| m.modified()).ok();
        if embedded.is_some_and(|e| e < newest) {
            println!(
                "cargo:warning=the ash_std cdylib at {} is OLDER than std/src. \
                 It is embedded as-is, so ash may emit calls to runtime helpers \
                 it does not export. Rebuild it: cargo build -p ash_std",
                lib_path.display()
            );
        }
    }

    // Falling back to a debug cdylib in a release build is legal but almost
    // never intended: the embedded runtime is everything the JIT calls into —
    // the GC, hlp_get_obj_rt, string handling — so a "release" binary built
    // this way runs its whole runtime at the dev profile's opt-level while
    // looking like an optimized build. It has to say so.
    let embedded_profile = if lib_path.components().any(|c| c.as_os_str() == "release") {
        "release"
    } else {
        "debug"
    };
    if profile == "release" && embedded_profile != "release" {
        println!(
            "cargo:warning=embedding a DEBUG ash_std into a release build of ash ({}). \
             The runtime the JIT calls into will not be optimized. Build the runtime \
             first: cargo build --release -p ash_std",
            lib_path.display()
        );
    }

    println!("lib_path {:?}", lib_path);

    // Read the library file into a byte array
    let lib_bytes = fs::read(lib_path).expect("Failed to read cdylib file");

    // Write the byte array to a file in OUT_DIR. The name is FIXED:
    // native_lib.rs does include_bytes!(concat!(env!("OUT_DIR"),
    // "/libash_std.a")), and deriving the name from the platform's dylib
    // filename broke Windows — MSVC's cdylib is ash_std.dll (no lib prefix),
    // so this wrote ash_std.a and the include failed to resolve.
    let output_path = out_dir.join("libash_std.a");

    fs::write(&output_path, &lib_bytes).expect("Failed to write cdylib binary file");
}

/// Newest modification time anywhere under `dir`, or `None` if it cannot be
/// read. Used to tell a stale embedded runtime from a current one.
fn newest_mtime(dir: &Path) -> Option<std::time::SystemTime> {
    let mut newest: Option<std::time::SystemTime> = None;
    let mut stack = vec![dir.to_path_buf()];
    while let Some(d) = stack.pop() {
        for entry in fs::read_dir(&d).ok()?.flatten() {
            let path = entry.path();
            if path.is_dir() {
                stack.push(path);
                continue;
            }
            if let Ok(t) = entry.metadata().and_then(|m| m.modified())
                && newest.is_none_or(|n| t > n)
            {
                newest = Some(t);
            }
        }
    }
    newest
}
