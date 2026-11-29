use crate::types::HLNative;
use anyhow::{Result, anyhow};
use libloading::{Library, Symbol};
use std::collections::HashMap;
use std::collections::HashSet;
use std::ffi::c_void;
use std::path::Path;
use std::sync::{Arc, Mutex, Once, OnceLock};
use tempfile::TempDir;

mod linked;
pub use linked::register_linked_natives;

/// Whether to suppress ash's own startup diagnostics.
///
/// These lines go to stderr, and stderr is compared against an oracle's by the
/// parity harness -- which no oracle will ever match, because they are ash
/// talking about itself. Thirty-one cases failed on nothing else. `--quiet`
/// already means "do not narrate"; it just was not reaching here.
static QUIET: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Silence the startup diagnostics. Called by the CLI when `--quiet` is given.
pub fn set_quiet(on: bool) {
    QUIET.store(on, std::sync::atomic::Ordering::Relaxed);
}

/// Whether `--quiet` silenced the startup diagnostics.
pub fn quiet() -> bool {
    QUIET.load(std::sync::atomic::Ordering::Relaxed)
}

/// ash_std's exports, addressed directly rather than through a dynamic loader.
///
/// build.rs writes this from `std/src/*.rs`: an `extern "C"` declaration per
/// `#[no_mangle]` native plus a name -> address map. The declarations are what
/// make the linker pull each one out of the rlib archive — without a reference
/// nothing would be linked, since an archive contributes only the members that
/// satisfy an undefined symbol.
mod std_symbols {
    include!(concat!(env!("OUT_DIR"), "/std_symbols.rs"));
}

/// Whether `std@` natives resolve against the linked-in copy of ash_std.
///
/// The two copies must never both be live. ash_std owns the GC, so a program
/// running half its natives from the binary and half from a dlopened dylib has
/// two heaps, and an object allocated in one is invisible to the other's
/// collector. The choice is therefore made once, before anything allocates,
/// and never revisited.
static STATIC_STD: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// True when `std@` resolution is going through the linked-in runtime.
pub fn std_is_static() -> bool {
    STATIC_STD.load(std::sync::atomic::Ordering::Relaxed)
}

#[cfg(any(target_os = "macos", windows))]
fn program_directory(program: &Path) -> &Path {
    program
        .parent()
        .filter(|dir| !dir.as_os_str().is_empty())
        .unwrap_or_else(|| Path::new("."))
}

/// Decide how ash_std will be reached, before anything touches it.
///
/// ELF uses the linked-in copy: executable exports preempt the same symbols in
/// an HDLL's `libhl.so` dependency, so both callers reach one GC. Mach-O's
/// two-level namespace instead pins each HDLL import to `libhl.dylib`; when an
/// HDLL is beside the bytecode, ash selects that compatibility-named copy for
/// its own std@ resolution as well. PE behaves like Mach-O here for the same
/// reason: an HDLL's imports name `libhl.dll` and the loader binds them to
/// that module, never to the executable, so ash loads the same file rather
/// than leaving the hdlls talking to a runtime whose GC nobody started. The
/// platform mechanisms differ, but the invariant is the same: exactly one
/// active stdlib state.
///
/// `ASH_STD_LINKAGE=dynamic` remains available for A/B diagnosis on programs
/// without HDLLs.
pub fn choose_std_linkage(program: &Path) -> bool {
    let forced_dynamic = std::env::var("ASH_STD_LINKAGE").as_deref() == Ok("dynamic");
    // Mach-O keeps the dylib ordinal on every undefined symbol. An HDLL that
    // imports `hl_gc_alloc_gen` from `libhl.dylib` therefore does not use the
    // identically named export in the main executable (ELF/Linux does). When
    // native extensions are present, route ash's own std@ calls through that
    // same compatibility image so there is exactly one GC and one set of HL
    // type singletons in active use.
    // A bare filename such as `game.hl` has `Path::new("")` as its parent.
    // `read_dir("")` fails even though later HDLL discovery correctly treats
    // `"".join("sdl.hdll")` as a file in the cwd. Make both decisions use the
    // same directory, or macOS commits to the static runtime and then loads
    // HDLLs bound to a second GC.
    #[cfg(any(target_os = "macos", windows))]
    let has_hdll = std::fs::read_dir(program_directory(program)).is_ok_and(|entries| {
        entries
            .filter_map(Result::ok)
            .any(|entry| is_external_hdll(&entry.path()))
    });
    #[cfg(not(any(target_os = "macos", windows)))]
    let has_hdll = false;

    let static_ok = !forced_dynamic && !has_hdll;
    STATIC_STD.store(static_ok, std::sync::atomic::Ordering::Relaxed);
    static_ok
}

/// Whether `lib` is one the runtime itself exports, resolved by the
/// `hlp_<name>` symbol rather than through a library file: `std`, and `simd`
/// (the ash-simd primitives, `std/src/simd.rs`).
pub fn is_runtime_lib(lib: &str) -> bool {
    matches!(lib.strip_prefix('?').unwrap_or(lib), "std" | "simd")
}

/// A built-in library's HDLL may be staged for stock HashLink beside the
/// bytecode, but ash resolves its primitives from ash_std and need not switch
/// to the shared runtime just because that file exists.
pub fn is_external_hdll(path: &Path) -> bool {
    path.extension().and_then(|ext| ext.to_str()) == Some("hdll")
        && !path
            .file_stem()
            .and_then(|stem| stem.to_str())
            .is_some_and(is_runtime_lib)
}

/// A `std@` native's address, from whichever copy of ash_std is in use.
///
/// This is the single resolution point: the `#[load_symbol]` macro, the
/// bytecode decoder's `hlp_hash_gen`, and the native resolver all come
/// through here, so they cannot end up bound to different copies.
pub fn std_symbol_addr(name: &str) -> Option<usize> {
    if std_is_static() {
        return std_symbols::std_symbol_table().get(name).copied();
    }
    let lib = STD_LIBRARY.get()?;
    unsafe {
        let sym: Symbol<*mut c_void> = lib.get(name.as_bytes()).ok()?;
        Some(*sym as usize)
    }
}

/// `lib@name` from ash_std's own copy of a library HashLink ships as an HDLL
/// (`fmt`'s digests and zlib streams), or `None`. `name` may carry its
/// `hlp_` prefix. Asked only when no such HDLL was found.
fn builtin_primitive(lib: &str, name: &str) -> Option<usize> {
    type Lookup =
        unsafe extern "C" fn(*const std::ffi::c_char, *const std::ffi::c_char) -> *mut c_void;
    let lookup = std_symbol_addr("hlp_builtin_primitive")?;
    let lookup: Lookup = unsafe { std::mem::transmute(lookup) };
    let lib = std::ffi::CString::new(lib).ok()?;
    let name = std::ffi::CString::new(name.strip_prefix("hlp_").unwrap_or(name)).ok()?;
    let addr = unsafe { lookup(lib.as_ptr(), name.as_ptr()) };
    (!addr.is_null()).then_some(addr as usize)
}

/// Libraries no HDLL was found for, answered from ash_std's own copy.
fn builtin_libraries() -> &'static Mutex<HashSet<String>> {
    static LIBS: OnceLock<Mutex<HashSet<String>>> = OnceLock::new();
    LIBS.get_or_init(|| Mutex::new(HashSet::new()))
}

static STD_INIT: Once = Once::new();
pub static STD_LIBRARY: std::sync::OnceLock<Library> = std::sync::OnceLock::new();

/// A symbol ash's runtime exports and upstream HashLink does not.
///
/// The `hlp_` prefix alone proves nothing -- stock HashLink exports over three
/// hundred of them.
const CANARY_SYMBOL: &[u8] = b"hlp_pump_and_sleep\0";

/// Whether `path` is ash's runtime rather than someone else's libhl.
///
/// Only the platforms that adopt a sibling libhl need it.
#[cfg(any(target_os = "macos", windows))]
fn is_ash_runtime(path: &std::path::Path) -> bool {
    // Probed in its own scope so the handle is closed before the real load.
    match unsafe { libloading::Library::new(path) } {
        Ok(lib) => unsafe { lib.get::<unsafe extern "C" fn()>(CANARY_SYMBOL).is_ok() },
        Err(_) => false,
    }
}

/// A system-wide libhl that is safe to prefer over the embedded ash_std, or
/// `None` to take the embedded/on-disk path.
///
/// Preferring the system libhl makes HDLLs and the interpreter share the SAME
/// library instance (and thus the same GC static) — C hdlls resolve their
/// libhl.dylib install-name dependency to this path regardless of what we
/// dlopen. BUT only if it is not stale: a system libhl missing the canary
/// symbol predates the current stdlib ABI and silently shadows every freshly
/// built ash_std (this cost months: all EventLoop debugging since March ran
/// against a stale root-owned build).
/// Override with ASH_LIBHL=system|embedded.
/// Bump the canary when the stdlib ABI changes materially.
#[cfg(unix)]
fn usable_system_libhl(ext: &str) -> Option<std::path::PathBuf> {
    let force = std::env::var("ASH_LIBHL").unwrap_or_default();
    if force == "embedded" {
        return None;
    }
    let system_libhl = std::path::Path::new("/usr/local/lib").join(format!("libhl.{}", ext));
    if !system_libhl.exists() {
        return None;
    }
    let system_ok = force == "system"
        || unsafe {
            let path_cstr = std::ffi::CString::new(system_libhl.to_str().unwrap()).unwrap();
            let probe = libc::dlopen(path_cstr.as_ptr(), libc::RTLD_NOW | libc::RTLD_LOCAL);
            if probe.is_null() {
                false
            } else {
                let has_canary =
                    !libc::dlsym(probe, CANARY_SYMBOL.as_ptr() as *const libc::c_char).is_null();
                libc::dlclose(probe);
                has_canary
            }
        };
    if system_ok {
        Some(system_libhl)
    } else {
        if !quiet() {
            eprintln!(
                "[ash] WARNING: {} exists but is STALE (missing canary symbol) — \
                 using embedded ash_std instead. C hdlls may still bind the stale \
                 copy; refresh it with: sudo cp <target>/libash_std.dylib {}",
                system_libhl.display(),
                system_libhl.display()
            );
        }
        None
    }
}

/// Windows has no system libhl to defer to: there is no /usr/local/lib install
/// convention, and DLL imports bind at load time rather than through a global
/// symbol search order, so the sharing argument above cannot arise. The
/// embedded/on-disk path is taken unconditionally; sharing one runtime with
/// the hdlls is instead `choose_std_linkage`'s job, by loading the very
/// `libhl.dll` their import tables name.
#[cfg(not(unix))]
fn usable_system_libhl(_ext: &str) -> Option<std::path::PathBuf> {
    None
}

/// Write the shared runtime this binary carries to `dest`, and return it.
///
/// The emitter embeds the runtime so that `ash` needs nothing beside it to
/// run a program; the same copy is what an AOT binary links against, so
/// nobody has to have built the workspace to compile one. The bytes are the
/// library, whatever the file they are stored under is called.
pub fn write_embedded_runtime(dest: &Path) -> Result<()> {
    let Some(runtime) = embedded_runtime() else {
        anyhow::bail!(
            "this build of ash_core carries no runtime (the `embedded-runtime` feature is off)"
        );
    };
    if let Some(dir) = dest.parent() {
        std::fs::create_dir_all(dir)?;
    }
    std::fs::write(dest, runtime)?;
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(dest, std::fs::Permissions::from_mode(0o755))?;
    }
    Ok(())
}

/// The ash_std cdylib this crate was built with, when the
/// `embedded-runtime` feature carried one.
fn embedded_runtime() -> Option<&'static [u8]> {
    #[cfg(feature = "embedded-runtime")]
    {
        Some(include_bytes!(concat!(env!("OUT_DIR"), "/libash_std.a")))
    }
    #[cfg(not(feature = "embedded-runtime"))]
    {
        None
    }
}

pub fn init_std_library() -> Result<()> {
    if std_is_static() {
        // No loader, no temp file, no codesign, no signature registration —
        // the runtime is already in this address space. Just start its GC,
        // once, the same way the dlopened path does.
        STD_INIT.call_once(|| unsafe {
            ash_std::gc::hlp_gc_init();
        });
        return Ok(());
    }
    STD_INIT.call_once(|| {
        unsafe {
            let ext = if cfg!(target_os = "windows") {
                "dll"
            } else if cfg!(any(target_os = "macos", target_os = "ios")) {
                "dylib"
            } else {
                "so"
            };

            // The system-libhl preference (and its staleness probe) is a unix
            // concern; see usable_system_libhl for the reasoning and the
            // ASH_LIBHL override. On Windows it always answers None.
            #[cfg(any(target_os = "macos", windows))]
            let sibling_libhl = {
                let compat = if cfg!(windows) {
                    "libhl.dll"
                } else {
                    "libhl.dylib"
                };
                std::env::current_exe()
                    .ok()
                    .and_then(|exe| exe.parent().map(|dir| dir.join(compat)))
                    .filter(|path| path.exists())
                    .inspect(|path| {
                        // Existing beside ash is not the same as BEING ash's
                        // runtime. A HashLink install leaves its own libhl
                        // under this exact name, and a user who declines the
                        // "overwrite libhl?" prompt keeps it -- after which
                        // ash adopts a foreign VM and the HDLLs bind to a GC
                        // ash never initialised. Refuse instead: the HDLLs
                        // import this file by name, so falling back to ash's
                        // own copy would only split the runtime in two.
                        if !is_ash_runtime(path) {
                            // A misconfigured directory, not a bug in ash, so
                            // it gets a message rather than a panic.
                            eprintln!(
                                "error: {} is not ash's runtime.\n\n\
                                 It exports no {}, so it is almost certainly a stock\n\
                                 HashLink libhl. ash and every HDLL in this directory must\n\
                                 share one runtime, and the HDLLs import this file by name.\n\n\
                                 Replace it with the libhl shipped beside the ash executable.",
                                path.display(),
                                String::from_utf8_lossy(&CANARY_SYMBOL[..CANARY_SYMBOL.len() - 1]),
                            );
                            std::process::exit(1);
                        }
                    })
            };
            #[cfg(not(any(target_os = "macos", windows)))]
            let sibling_libhl: Option<std::path::PathBuf> = None;

            let lib_path = if let Some(sibling) = sibling_libhl {
                if !quiet() {
                    eprintln!(
                        "[ash] Loading HDLL-compatible ash_std at {}",
                        sibling.display()
                    );
                }
                sibling
            } else if let Some(system_libhl) = usable_system_libhl(ext) {
                eprintln!("[ash] Using system libhl at {}", system_libhl.display());
                system_libhl
            } else {
                // Fallback 1: dlopen a real on-disk build artifact directly.
                // Extracting a fresh temp copy every run forces the kernel to
                // register a new code signature on each dlopen (fcntl
                // F_ADDFILESIGS), which can stall indefinitely once many leaked
                // temp copies have accumulated. A stable on-disk path avoids
                // that entirely. Candidates are resolved relative to the
                // executable (NOT the cwd).
                // MSVC drops the `lib` prefix on a cdylib: ash_std.dll, not
                // libash_std.dll (crates/ash/build.rs names it the same way).
                let lib_name = if cfg!(windows) {
                    "ash_std.dll".to_string()
                } else {
                    format!("libash_std.{}", ext)
                };
                let mut candidates: Vec<std::path::PathBuf> = Vec::new();
                if let Ok(exe) = std::env::current_exe() {
                    if let Some(exe_dir) = exe.parent() {
                        // macOS HDLL imports name libhl.dylib explicitly. The
                        // release bundle and conformance runner stage the
                        // current ash_std under that compatibility name; load
                        // that exact image first so both sides share state.
                        #[cfg(target_os = "macos")]
                        candidates.push(exe_dir.join("libhl.dylib"));
                        // Sibling next to the executable
                        candidates.push(exe_dir.join(&lib_name));
                        // exe in target/debug/ -> dylib in target/<triple>/debug/
                        candidates.push(
                            exe_dir
                                .join("../aarch64-apple-darwin/debug")
                                .join(&lib_name),
                        );
                        // exe in target/<triple>/debug/ -> dylib in target/debug/
                        candidates.push(exe_dir.join("../../debug").join(&lib_name));
                    }
                }
                if let Some(found) = candidates.iter().find(|c| c.exists()) {
                    let canonical = found.canonicalize().unwrap_or_else(|_| found.clone());
                    if !quiet() {
                        eprintln!("[ash] Loading on-disk ash_std at {}", canonical.display());
                    }
                    canonical
                } else {
                    // Last resort: extract the embedded library to a temp file
                    let temp_dir = TempDir::new().expect("Failed to create temp dir");
                    let mut path = temp_dir.path().join("libash_std");
                    path.set_extension(ext);
                    let Some(std_lib_bytes) = embedded_runtime() else {
                        eprintln!(
                            "[ash] no ash_std to load: none is staged beside the program or \
                             the executable, and this build carries none (the \
                             `embedded-runtime` feature is off)"
                        );
                        std::process::exit(1);
                    };
                    std::fs::write(&path, std_lib_bytes).expect("Failed to write std library");
                    #[cfg(unix)]
                    {
                        use std::os::unix::fs::PermissionsExt;
                        let _ =
                            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755));
                    }
                    // Ad-hoc sign the fresh copy so dlopen's code-signature
                    // registration doesn't stall in the kernel (ignore failure).
                    #[cfg(target_os = "macos")]
                    {
                        let _ = std::process::Command::new("codesign")
                            .args(["-s", "-", "-f"])
                            .arg(&path)
                            .status();
                    }
                    eprintln!(
                        "[ash] Extracted embedded ash_std to {} (last resort)",
                        path.display()
                    );
                    // Leak temp_dir so the file isn't deleted
                    std::mem::forget(temp_dir);
                    path
                }
            };

            // Load the library with RTLD_GLOBAL so hl_ symbols are visible
            // to subsequently loaded HDLLs (they link against libhl.dylib symbols).
            #[cfg(unix)]
            let lib = {
                use std::ffi::CString;
                let path_cstr = CString::new(lib_path.to_str().unwrap()).expect("invalid path");
                let handle = libc::dlopen(path_cstr.as_ptr(), libc::RTLD_NOW | libc::RTLD_GLOBAL);
                if handle.is_null() {
                    let err = std::ffi::CStr::from_ptr(libc::dlerror());
                    panic!("Failed to load std library: {:?}", err);
                }
                // Wrap in libloading::Library for consistent API
                Library::from(libloading::os::unix::Library::from_raw(handle))
            };
            #[cfg(not(unix))]
            let lib = Library::new(&lib_path).expect("Failed to load std library");

            // Initialize the GC before any native calls
            let gc_init: Symbol<unsafe extern "C" fn()> = lib
                .get(b"hlp_gc_init")
                .expect("Failed to find hlp_gc_init in std library");
            gc_init();

            let _ = STD_LIBRARY.set(lib);
        }
    });

    Ok(())
}

/// Process-global registry of loaded HDLL handles, keyed by clean library
/// name. Shared across ALL NativeLibraryManager instances so the
/// interpreter's resolver and the pre-warmed tiered JIT's resolver reuse the
/// same dlopen handle: each HDLL is loaded (and logged) exactly once per
/// process instead of once per resolver instance. dlopen refcounts, so the
/// per-instance registries "worked", but every hdll (uv/fmt/ui/sdl/...) was
/// dlopen'd and logged twice in hybrid mode.
static LOADED_LIBRARIES: OnceLock<Mutex<HashMap<String, Arc<Library>>>> = OnceLock::new();

fn loaded_libraries() -> &'static Mutex<HashMap<String, Arc<Library>>> {
    LOADED_LIBRARIES.get_or_init(|| Mutex::new(HashMap::new()))
}

/// Canonical process-global symbol table: `"lib@symbol"` (clean lib name,
/// resolved symbol name like `hlp_alloc_bytes`) -> implementation address.
///
/// Built once at startup after HDLL loading (see `build_symbol_table`) from
/// the bytecode natives list — STD_LIBRARY direct exports plus every loaded
/// hdll's DEFINE_PRIM resolution — then extended lazily as new symbols are
/// resolved. Consumers:
///   - interpreter `call_native` (table hit + per-findex cache instead of a
///     per-call format!/dlsym)
///   - tiered JIT `init_native_func` via `resolve_function`
///   - a future cranelift `JITBuilder` can ingest `symbol_table_entries()`
///     wholesale at build time (addresses are final impl pointers, already
///     past the DEFINE_PRIM resolver indirection).
static SYMBOL_TABLE: OnceLock<Mutex<HashMap<String, usize>>> = OnceLock::new();

fn symbol_table() -> &'static Mutex<HashMap<String, usize>> {
    SYMBOL_TABLE.get_or_init(|| Mutex::new(HashMap::new()))
}

/// What HashLink binds a primitive to when its library is optional (`?lib`)
/// and the primitive, or the library, is missing: a stub that raises
/// "Primitive or library is missing" when called. `None` for a required
/// library, where a missing primitive stays an error. In a program whose
/// primitives are linked in, every library is bound this way.
fn optional_stub(library_name: &str) -> Option<*mut c_void> {
    if !library_name.starts_with('?') && !linked::active() {
        return None;
    }
    std_symbol_addr("hlp_prim_not_loaded").map(|a| a as *mut c_void)
}

fn symbol_key(library_name: &str, function_name: &str) -> String {
    let clean = library_name.strip_prefix('?').unwrap_or(library_name);
    format!("{}@{}", clean, function_name)
}

/// Natives a host registered into the program (`register_host_module`):
/// `"lib@name"` -> the C entry's address, the primitive itself.
///
/// Process-global like the symbol table, because the tiers build their own
/// resolver instances (`prepare_process_globals`, the LLVM module) and each
/// must skip the same libraries and reach the same entries.
static HOST_NATIVES: OnceLock<Mutex<HashMap<String, HostNative>>> = OnceLock::new();

fn host_natives() -> &'static Mutex<HashMap<String, HostNative>> {
    HOST_NATIVES.get_or_init(|| Mutex::new(HashMap::new()))
}

/// A host's entry for a native: its C function, and a context word. When
/// the context is non-zero every tier passes it as the function's leading
/// argument, before the arguments the program's signature declares, so one
/// C function can stand behind many natives and be told which. The
/// declared arguments then number at most `ash_native_call`'s limit less
/// one.
///
/// A native marked `record` is called as `addr(context, args) -> word`
/// whatever its signature: `args` points at one word per declared
/// argument, packed as the stub bridge packs a call, and the result comes
/// back as one word the caller reads by the declared return kind. So one
/// C function can stand behind natives of every signature and unpack by
/// the kinds it knows. The packing, in every word:
///
/// - `HF32` and `HF64`: the value as an `f64`, its bits;
/// - `HUI8`, `HUI16`, `HI32` and `HBOOL`: the value in the low 32 bits,
///   the rest unspecified;
/// - `HI64`: the value;
/// - `HVOID`: zero;
/// - every other kind: the pointer.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HostNative {
    pub addr: usize,
    pub context: usize,
    pub record: bool,
}

/// The closure form of a native by record: a closure whose `fun` is
/// `fun_record` and whose bound value is one of these. Compiled code calls
/// it as the closure's own signature; the runtime places the arguments as
/// the packing above and calls the entry. See `hlp_alloc_record_closure`.
pub use ash_std::fun::RecordClosure;

impl HostNative {
    pub fn plain(addr: usize) -> Self {
        HostNative {
            addr,
            context: 0,
            record: false,
        }
    }
}

/// The bare native name behind the `hlp_` spelling consumers ask for.
fn bare_native_name(function_name: &str) -> &str {
    function_name.strip_prefix("hlp_").unwrap_or(function_name)
}

/// Make host-registered natives resolvable process-wide: both the bare name
/// and the `hlp_`-prefixed spelling the interpreter and tiers ask for land
/// in the symbol table, so every consumer that reads it gets the C entry.
pub fn publish_host_natives(natives: &HashMap<(String, String), HostNative>) {
    let mut registry = host_natives().lock().expect("host registry poisoned");
    let mut table = symbol_table().lock().expect("symbol table poisoned");
    for ((lib, name), &entry) in natives {
        registry.insert(symbol_key(lib, name), entry);
        table.insert(symbol_key(lib, name), entry.addr);
        table.insert(symbol_key(lib, &format!("hlp_{name}")), entry.addr);
    }
}

/// The host's entry for `(lib, name)`, under either spelling.
pub fn host_native(library_name: &str, function_name: &str) -> Option<HostNative> {
    let clean_lib = library_name.strip_prefix('?').unwrap_or(library_name);
    host_natives()
        .lock()
        .expect("host registry poisoned")
        .get(&symbol_key(clean_lib, bare_native_name(function_name)))
        .copied()
}

/// A machine type at a linked call: what a value is to the callee once the
/// source types are erased.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Word {
    /// One byte, zero or one.
    Bool,
    I32,
    I64,
    F32,
    F64,
    Ptr,
}

/// A host's native linked ahead of time: the AOT calls `symbol` directly,
/// with the callee's own machine signature, and casts at the boundary.
/// `arg_casts[i]` names a function taking the program's argument `i` as it
/// holds it, and the program's `hl_type` for it, and returning it as the
/// callee's parameter `i`; `None` passes it as it is, which the two
/// machine types must then agree on. `ret_cast` does the same for the
/// result, callee to program: the value, then the program's type for it,
/// which is what a cast producing one of the program's objects allocates. Between two
/// integer or boolean words of different widths no cast is named: the
/// value is widened or narrowed where it is passed. `after`, when set, is
/// called with nothing once the callee returns, before the result is cast:
/// where a host raises what its callee left pending; with `after_flag`, only
/// when that word says something is. `init`, when set, makes
/// the native an initialiser: its first argument, the object the program
/// just allocated, is not passed, and `init` is called with it, the
/// callee's result and the object's `hl_type`, to bind the two; the
/// native returns nothing, and `arg_casts` covers the passed arguments.
/// `library`, when set, names the side module (a native library, on wasm)
/// the callee is in: it is found there by `symbol` at startup rather than
/// linked, and a callee that is not found raises when called.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HostLink {
    pub symbol: String,
    pub params: Vec<Word>,
    /// `None` for a callee that returns nothing.
    pub ret: Option<Word>,
    pub arg_casts: Vec<Option<String>>,
    pub ret_cast: Option<String>,
    pub after: Option<String>,
    /// A 32-bit data word the host sets while an error is pending: `after`
    /// is then called only when the word is not zero, tested inline. Not for
    /// a callee in a side module, whose data a program cannot name.
    pub after_flag: Option<String>,
    pub init: Option<String>,
    pub library: Option<String>,
}

static HOST_LINKS: OnceLock<Mutex<HashMap<String, HostLink>>> = OnceLock::new();

fn host_links() -> &'static Mutex<HashMap<String, HostLink>> {
    HOST_LINKS.get_or_init(|| Mutex::new(HashMap::new()))
}

/// Replace the host's links, by `(lib, name)`, for the next AOT build.
pub fn set_host_links(links: &HashMap<(String, String), HostLink>) {
    let mut table = host_links().lock().expect("link registry poisoned");
    table.clear();
    for ((lib, name), link) in links {
        let clean_lib = lib.strip_prefix('?').unwrap_or(lib);
        table.insert(symbol_key(clean_lib, bare_native_name(name)), link.clone());
    }
}

/// The host's link for `(lib, name)`, under either spelling.
pub fn host_link(library_name: &str, function_name: &str) -> Option<HostLink> {
    let clean_lib = library_name.strip_prefix('?').unwrap_or(library_name);
    host_links()
        .lock()
        .expect("link registry poisoned")
        .get(&symbol_key(clean_lib, bare_native_name(function_name)))
        .cloned()
}

/// The context word a tier passes first when calling `(lib, name)`, or
/// zero for a native that takes none.
pub fn host_native_context(library_name: &str, function_name: &str) -> usize {
    host_native(library_name, function_name).map_or(0, |n| n.context)
}

/// Whether `(lib, name)` takes its arguments as a record
/// ([`HostNative::record`]).
pub fn host_native_record(library_name: &str, function_name: &str) -> bool {
    host_native(library_name, function_name).is_some_and(|n| n.record)
}

fn host_native_addr(library_name: &str, function_name: &str) -> Option<usize> {
    host_native(library_name, function_name).map(|n| n.addr)
}

/// Whether a host registered every native the program declares from `lib`,
/// in which case there is no library to look for.
fn host_covers_library(lib: &str, natives: &[HLNative]) -> bool {
    let registry = host_natives().lock().expect("host registry poisoned");
    if registry.is_empty() {
        return false;
    }
    natives
        .iter()
        .filter(|n| n.lib.strip_prefix('?').unwrap_or(&n.lib) == lib)
        .all(|n| registry.contains_key(&symbol_key(lib, &n.name)))
}

#[derive(Debug)]
pub struct NativeLibraryManager;

/// Read a file's magic bytes and say what it is.
///
/// An HDLL is native code, so it has to match the platform and architecture of
/// the runtime loading it. When it does not, the loader's own message says so
/// only obliquely — Windows reports "%1 is not a valid Win32 application" and
/// dyld prints every path it tried — naming neither the file's real format nor
/// the mismatch.
fn describe_object_file(path: &Path) -> Option<(&'static str, &'static str, String)> {
    let mut head = [0u8; 64];
    let read = {
        use std::io::Read;
        let mut f = std::fs::File::open(path).ok()?;
        f.read(&mut head).ok()?
    };
    if read < 4 {
        return None;
    }
    let le32 =
        |o: usize| -> u32 { u32::from_le_bytes([head[o], head[o + 1], head[o + 2], head[o + 3]]) };
    let le16 = |o: usize| -> u16 { u16::from_le_bytes([head[o], head[o + 1]]) };

    // Architectures are named the way `std::env::consts::ARCH` names them, so
    // the file's own claim can be compared with the running build's.
    let mach_arch = |cpu: u32| match cpu {
        0x0100_000C => "aarch64",
        0x0000_000C => "arm",
        0x0100_0007 => "x86_64",
        0x0000_0007 => "x86",
        _ => "an unknown architecture",
    };
    match le32(0) {
        0xFEED_FACF if read >= 8 => {
            let a = mach_arch(le32(4));
            Some(("Mach-O", a, format!("a macOS Mach-O 64-bit {a} library")))
        }
        0xFEED_FACE if read >= 8 => {
            let a = mach_arch(le32(4));
            Some(("Mach-O", a, format!("a macOS Mach-O 32-bit {a} library")))
        }
        // Universal ("fat") archives store their magic big-endian and carry
        // several architectures, so none is singled out here.
        0xBEBA_FECA | 0xCAFE_BABE => Some((
            "Mach-O",
            "several architectures",
            "a macOS universal (fat) library".to_string(),
        )),
        0x464C_457F => {
            let a = match le16(18) {
                0x3E => "x86_64",
                0xB7 => "aarch64",
                0x28 => "arm",
                0x03 => "x86",
                _ => "an unknown architecture",
            };
            Some(("ELF", a, format!("a Linux/BSD ELF {a} shared object")))
        }
        _ => {
            // PE keeps its real header behind the DOS stub.
            if head[0] == b'M' && head[1] == b'Z' && read >= 0x40 {
                let off = le32(0x3C) as usize;
                if off + 6 <= read && &head[off..off + 4] == b"PE\0\0" {
                    let a = match le16(off + 4) {
                        0x8664 => "x86_64",
                        0xAA64 => "aarch64",
                        0x014C => "x86",
                        _ => "an unknown architecture",
                    };
                    return Some(("PE", a, format!("a Windows PE {a} DLL")));
                }
                return Some((
                    "PE",
                    "an unknown architecture",
                    "a Windows PE DLL".to_string(),
                ));
            }
            None
        }
    }
}

/// The object family this build can load.
fn host_object_family() -> &'static str {
    if cfg!(target_os = "macos") || cfg!(target_os = "ios") {
        "Mach-O"
    } else if cfg!(windows) {
        "PE"
    } else {
        "ELF"
    }
}

/// Explain a failed HDLL load in terms of what the file actually is.
///
/// The loader's own text goes last: dyld in particular prints every path it
/// tried, which buries the one line that matters.
fn hdll_load_error(name: &str, path: &Path, cause: &str) -> anyhow::Error {
    let host_os = std::env::consts::OS;
    let host_arch = std::env::consts::ARCH;
    let display = path.display();
    match describe_object_file(path) {
        Some((family, arch, kind)) if family != host_object_family() || arch != host_arch => {
            anyhow!(
                "cannot load HDLL \"{name}\" from {display}\n\
                 It is {kind}, but this ash build runs on {host_os} {host_arch}.\n\
                 An HDLL is native code and has to be built for the same platform and \
                 architecture as the runtime loading it. Rebuild it for {host_os} \
                 {host_arch}, or run an ash build matching the HDLL.\n\
                 Loader said: {cause}"
            )
        }
        Some((_, _, kind)) => anyhow!(
            "cannot load HDLL \"{name}\" from {display}\n\
             It is {kind}, which suits this build ({host_os} {host_arch}), so the \
             refusal is not a platform mismatch — a library it depends on is the \
             usual cause.\n\
             Loader said: {cause}"
        ),
        None => anyhow!(
            "cannot load HDLL \"{name}\" from {display}\n\
             The file is not a native library this ash build ({host_os} {host_arch}) \
             recognises; it may be a text file, an archive, or truncated.\n\
             Loader said: {cause}"
        ),
    }
}

impl NativeLibraryManager {
    pub fn new() -> Self {
        NativeLibraryManager
    }

    /// True if a library with this (clean) name is already registered
    /// process-wide (loaded earlier by any resolver instance).
    fn is_loaded(name: &str) -> bool {
        let clean = name.strip_prefix('?').unwrap_or(name);
        loaded_libraries()
            .lock()
            .expect("HDLL registry poisoned")
            .contains_key(clean)
    }

    /// Fetch a registered library handle by (clean) name.
    fn get_registered(name: &str) -> Option<Arc<Library>> {
        let clean = name.strip_prefix('?').unwrap_or(name);
        loaded_libraries()
            .lock()
            .expect("HDLL registry poisoned")
            .get(clean)
            .cloned()
    }

    fn load_library(&mut self, name: &str, path: &Path) -> Result<()> {
        let clean = name.strip_prefix('?').unwrap_or(name).to_string();
        // Hold the registry lock across dlopen so two resolvers racing on the
        // same library cannot both load it.
        let mut registry = loaded_libraries().lock().expect("HDLL registry poisoned");
        if registry.contains_key(&clean) {
            // Already loaded by another resolver instance — share the handle.
            return Ok(());
        }
        // Load HDLLs with RTLD_GLOBAL so they can see ash_std's hl_ symbols.
        // On macOS, also use flat namespace to override libhl.dylib bindings.
        #[cfg(unix)]
        let library = {
            use std::ffi::CString;
            // Absolute, always. `dlopen` treats a name with NO SLASH in it as
            // a SONAME and looks only in the cache and the library paths --
            // never in the working directory. A program named on the command
            // line as a bare `game.hl` has "" for its parent, so the candidate
            // built from it is a bare `sdl.hdll`, which `Path::exists` happily
            // resolves against the cwd and `dlopen` then refuses to find:
            // "cannot open shared object file: No such file or directory",
            // naming a file sitting right there. macOS resolves a relative
            // path against the cwd and so never showed it; on Linux every
            // HDLL beside a bytecode file failed to load.
            let absolute = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
            let path_cstr = CString::new(absolute.to_str().unwrap_or(""))
                .map_err(|e| anyhow!("Invalid path: {}", e))?;
            let handle =
                unsafe { libc::dlopen(path_cstr.as_ptr(), libc::RTLD_NOW | libc::RTLD_GLOBAL) };
            if handle.is_null() {
                let err = unsafe { std::ffi::CStr::from_ptr(libc::dlerror()) };
                return Err(hdll_load_error(name, path, &err.to_string_lossy()));
            }
            unsafe { Library::from(libloading::os::unix::Library::from_raw(handle)) }
        };
        // A Windows loader resolves an HDLL's own imports -- SDL3.dll for
        // sdl.hdll, OpenAL32.dll for openal.hdll -- against the standard
        // search order, which begins at the *executable's* directory and never
        // includes the directory the HDLL itself came from. HashLink's hl.exe
        // ships inside that directory, so upstream never meets this; ash is
        // installed elsewhere, so a game's bin folder would have to copy its
        // DLLs next to ash.exe instead. LOAD_WITH_ALTERED_SEARCH_PATH puts the
        // HDLL's own directory at the head of the search, which is what lets a
        // game directory stay self-contained. It applies only to an absolute
        // path, hence the join.
        #[cfg(not(unix))]
        let library = {
            use libloading::os::windows::{LOAD_WITH_ALTERED_SEARCH_PATH, Library as WinLibrary};
            let absolute = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
            let loaded =
                unsafe { WinLibrary::load_with_flags(&absolute, LOAD_WITH_ALTERED_SEARCH_PATH) }
                    .map_err(|e| hdll_load_error(name, path, &e.to_string()))?;
            Library::from(loaded)
        };
        let barrier_aware = unsafe { library.get::<*const u8>(b"ash_hdll_barrier_aware\0") }.is_ok();
        note_native_library(&clean, barrier_aware);
        registry.insert(clean, Arc::new(library));
        Ok(())
    }
}

/// Tell the collector a native library loaded, and whether it declares the
/// write barrier (`hlp_gc_native_library_loaded`).
pub fn note_native_library(name: &str, barrier_aware: bool) {
    type Loaded = unsafe extern "C" fn(*const u8, usize, bool);
    if let Some(addr) = std_symbol_addr("hlp_gc_native_library_loaded") {
        unsafe { std::mem::transmute::<usize, Loaded>(addr)(name.as_ptr(), name.len(), barrier_aware) };
    }
}

pub struct NativeFunctionResolver {
    library_manager: NativeLibraryManager,
}

impl NativeFunctionResolver {
    pub fn new() -> Self {
        let library_manager = NativeLibraryManager::new();
        NativeFunctionResolver { library_manager }
    }

    /// A resolver that answers host-registered natives from the registration
    /// (`DecodedBytecode::host_natives`) before any library, and does not
    /// look on disk for a library the host covers entirely.
    pub fn with_host_natives(self, natives: &HashMap<(String, String), HostNative>) -> Self {
        publish_host_natives(natives);
        self
    }

    pub fn load_library(&mut self, name: &str, path: &Path) -> Result<()> {
        self.library_manager.load_library(name, path)
    }

    /// Discover and load external HDLL libraries referenced by bytecode natives.
    /// Searches for .hdll files in the given directory.
    /// Load the HDLLs a program names, from `search_dir`.
    ///
    /// `target_loads_libraries` says whether the machine this code is being
    /// produced FOR can load one at run time -- which is not the same question
    /// as whether this compiler can. Cross-compiling to a sandbox, the answer
    /// is no: there is no `dlopen` there and no second module to open, so the
    /// libraries found here would be the host's and would never be used. A
    /// missing one is then not an error, and requiring it would refuse to
    /// build a program for the very target where it cannot matter.
    pub fn discover_and_load_libraries(
        &mut self,
        search_dir: &Path,
        natives: &[HLNative],
        target_loads_libraries: bool,
    ) -> Result<()> {
        if !target_loads_libraries {
            // The primitives still resolve -- to the stub that raises when one
            // is actually reached, which is what a program that merely
            // mentions an unavailable library needs.
            let named: HashSet<&str> = natives
                .iter()
                .map(|n| n.lib.strip_prefix('?').unwrap_or(&n.lib))
                .filter(|l| !is_runtime_lib(l))
                .collect();
            // Said once: the decode path and the module builder both ask.
            static SAID: std::sync::Once = std::sync::Once::new();
            let mut first = false;
            SAID.call_once(|| first = true);
            if !named.is_empty() && !quiet() && first {
                let mut names: Vec<&str> = named.into_iter().collect();
                names.sort_unstable();
                eprintln!(
                    "[ash] the target cannot load libraries, so {} is not loaded; \
                     a primitive from it raises when reached",
                    names.join(", ")
                );
            }
            return Ok(());
        }
        if linked::active() {
            // Linked code is not known to carry the write barrier, and a
            // reload can start calling any of it.
            static NOTED: Once = Once::new();
            if linked::any() {
                NOTED.call_once(|| note_native_library("the app's linked libraries", false));
            }
        }
        let mut libs: HashSet<String> = HashSet::new();
        for native in natives {
            let clean = native.lib.strip_prefix('?').unwrap_or(&native.lib);
            if !is_runtime_lib(clean) {
                libs.insert(clean.to_string());
            }
        }

        for lib_name in &libs {
            if NativeLibraryManager::is_loaded(lib_name) {
                // Already loaded process-wide (e.g. by the interpreter's
                // resolver before the tiered JIT pre-warm) — don't re-dlopen
                // or re-log.
                continue;
            }
            if linked::active() || host_covers_library(lib_name, natives) {
                continue;
            }
            let mut candidates = vec![search_dir.join(format!("{}.hdll", lib_name))];
            #[cfg(target_os = "windows")]
            {
                candidates.push(search_dir.join(format!("{}.dll", lib_name)));
                candidates.push(search_dir.join(format!("lib{}.dll", lib_name)));
            }
            #[cfg(any(target_os = "macos", target_os = "ios"))]
            {
                candidates.push(search_dir.join(format!("lib{}.dylib", lib_name)));
                candidates.push(search_dir.join(format!("{}.dylib", lib_name)));
            }
            #[cfg(all(unix, not(any(target_os = "macos", target_os = "ios"))))]
            {
                candidates.push(search_dir.join(format!("lib{}.so", lib_name)));
                candidates.push(search_dir.join(format!("{}.so", lib_name)));
            }
            let mut found = false;
            for candidate in candidates {
                if candidate.exists() {
                    eprintln!("[ash] Loading HDLL: {} from {:?}", lib_name, candidate);
                    self.library_manager.load_library(lib_name, &candidate)?;
                    found = true;
                    break;
                }
            }
            if !found
                && natives.iter().any(|n| {
                    n.lib.strip_prefix('?').unwrap_or(&n.lib) == lib_name
                        && builtin_primitive(lib_name, &n.name).is_some()
                })
            {
                let first = builtin_libraries()
                    .lock()
                    .expect("built-in library set poisoned")
                    .insert(lib_name.clone());
                if first && !quiet() {
                    // A bare `game.hl` has "" for its directory: the cwd.
                    let dir = if search_dir.as_os_str().is_empty() {
                        std::env::current_dir().unwrap_or_default()
                    } else {
                        std::path::absolute(search_dir).unwrap_or_else(|_| search_dir.to_path_buf())
                    };
                    eprintln!(
                        "[ash] no {lib_name}.hdll in {}; using ash's built-in {lib_name}, \
                         and any primitive it lacks raises when reached",
                        dir.display()
                    );
                }
                found = true;
            }
            if !found {
                // Check if library was optional (had ? prefix)
                let is_optional = natives.iter().any(|n| {
                    n.lib.starts_with('?') && {
                        let clean = n.lib.strip_prefix('?').unwrap_or(&n.lib);
                        clean == lib_name
                    }
                });
                if is_optional {
                    eprintln!("[ash] Optional library '{}' not found, skipping", lib_name);
                } else {
                    return Err(anyhow!(
                        "Required library '{}' not found in {:?}",
                        lib_name,
                        search_dir
                    ));
                }
            }
        }

        // Build the canonical process-global symbol table now that every
        // hdll is loaded. Idempotent: the second resolver instance (tiered
        // JIT pre-warm) finds the table already populated.
        let (resolved, missing) = self.build_symbol_table(natives);
        if !missing.is_empty() {
            eprintln!(
                "[ash] symbol table: {} natives resolved, {} missing: {}",
                resolved,
                missing.len(),
                missing.join(", ")
            );
        }

        Ok(())
    }

    /// Look up a symbol in the process-global table without touching dlsym.
    pub fn lookup_symbol(library_name: &str, function_name: &str) -> Option<*mut c_void> {
        symbol_table()
            .lock()
            .expect("symbol table poisoned")
            .get(&symbol_key(library_name, function_name))
            .map(|&addr| addr as *mut c_void)
    }

    /// Snapshot of the whole symbol table as `("lib@symbol", address)` pairs.
    /// Designed for bulk consumption (e.g. a future cranelift `JITBuilder`
    /// registering every known native before codegen); addresses are the
    /// final implementation pointers.
    pub fn symbol_table_entries() -> Vec<(String, usize)> {
        symbol_table()
            .lock()
            .expect("symbol table poisoned")
            .iter()
            .map(|(k, &v)| (k.clone(), v))
            .collect()
    }

    /// Populate the canonical symbol table from the bytecode natives list.
    /// Called once after HDLL loading; idempotent and shared process-wide.
    /// Returns (resolved_count, missing_keys). A miss in a required library
    /// is left out of the table so consumers keep their lazy-resolution
    /// fallback semantics; a miss in an optional (`?`) library is bound to
    /// the not-loaded stub, which raises when called, as HashLink does.
    pub fn build_symbol_table(&self, natives: &[HLNative]) -> (usize, Vec<String>) {
        let mut resolved = 0usize;
        let mut missing = Vec::new();
        for native in natives {
            let name = format!("hlp_{}", native.name);
            let key = symbol_key(&native.lib, &name);
            if symbol_table()
                .lock()
                .expect("symbol table poisoned")
                .contains_key(&key)
            {
                resolved += 1;
                continue;
            }
            match self.resolve_function_exact(&native.lib, &name) {
                Ok(addr) if !addr.is_null() => {
                    symbol_table()
                        .lock()
                        .expect("symbol table poisoned")
                        .insert(key, addr as usize);
                    resolved += 1;
                }
                _ => {
                    if let Some(stub) = optional_stub(&native.lib) {
                        symbol_table()
                            .lock()
                            .expect("symbol table poisoned")
                            .insert(key.clone(), stub as usize);
                        let why = if linked::active() {
                            "not linked"
                        } else {
                            "optional"
                        };
                        missing.push(format!("{key} ({why})"));
                    } else {
                        missing.push(key);
                    }
                }
            }
        }
        (resolved, missing)
    }

    /// Resolve a native symbol: process-global table first, then the slow
    /// dlsym/DEFINE_PRIM path (memoized into the table on success).
    pub fn resolve_function(&self, library_name: &str, function_name: &str) -> Result<*mut c_void> {
        if let Some(addr) = Self::lookup_symbol(library_name, function_name) {
            return Ok(addr);
        }
        let addr = self.resolve_function_uncached(library_name, function_name)?;
        if !addr.is_null() {
            symbol_table()
                .lock()
                .expect("symbol table poisoned")
                .insert(symbol_key(library_name, function_name), addr as usize);
        }
        Ok(addr)
    }

    /// `resolve_function_exact`, except that a primitive missing from an
    /// optional (`?`) library resolves to the not-loaded stub.
    fn resolve_function_uncached(
        &self,
        library_name: &str,
        function_name: &str,
    ) -> Result<*mut c_void> {
        match self.resolve_function_exact(library_name, function_name) {
            Err(err) => optional_stub(library_name).ok_or(err),
            found => found,
        }
    }

    fn resolve_function_exact(
        &self,
        library_name: &str,
        function_name: &str,
    ) -> Result<*mut c_void> {
        let clean_lib = library_name.strip_prefix('?').unwrap_or(library_name);

        if let Some(addr) = host_native_addr(clean_lib, function_name) {
            return Ok(addr as *mut c_void);
        }

        if is_runtime_lib(clean_lib) {
            // ash_std uses direct exports (Rust #[no_mangle]), reached either
            // through the linked-in copy or the dylib — see std_symbol_addr.
            return std_symbol_addr(function_name)
                .map(|a| a as *mut c_void)
                .ok_or_else(|| anyhow!("{} native '{}' not found", clean_lib, function_name));
        }

        if let Some(addr) = linked::primitive(function_name) {
            return Ok(addr);
        }

        let Some(library) = NativeLibraryManager::get_registered(clean_lib) else {
            if let Some(addr) = builtin_primitive(clean_lib, function_name) {
                return Ok(addr as *mut c_void);
            }
            let builtin = builtin_libraries()
                .lock()
                .expect("built-in library set poisoned")
                .contains(clean_lib);
            return Err(if builtin {
                anyhow!(
                    "{clean_lib}@{function_name} needs {clean_lib}.hdll: ash's built-in \
                     {clean_lib} does not have it"
                )
            } else {
                anyhow!("Library '{}' not found", library_name)
            });
        };

        unsafe {
            let symbol: Symbol<*mut c_void> =
                library.get(function_name.as_bytes()).map_err(|cause| {
                    anyhow!(
                        "{clean_lib}@{function_name} is not exported by the loaded \
                         {clean_lib}.hdll.\n\
                         The program was built against a {clean_lib} that has it; use the \
                         {clean_lib}.hdll from that build.\n\
                         Loader said: {cause}"
                    )
                })?;

            // HDLLs use DEFINE_PRIM resolver protocol:
            // hlp_xxx is a resolver: fn(*mut *const c_char) -> *mut c_void
            type ResolverFn = unsafe extern "C" fn(*mut *const std::ffi::c_char) -> *mut c_void;
            let resolver: ResolverFn = std::mem::transmute(*symbol);
            let mut sign: *const std::ffi::c_char = std::ptr::null();
            let actual_fn = resolver(&mut sign);
            Ok(actual_fn)
        }
    }
}

#[cfg(all(test, target_os = "macos"))]
mod tests {
    use super::*;

    #[test]
    fn bare_program_filename_uses_current_directory() {
        assert_eq!(program_directory(Path::new("game.hl")), Path::new("."));
        assert_eq!(
            program_directory(Path::new("games/demo.hl")),
            Path::new("games")
        );
    }
}

#[cfg(test)]
mod hdll_format_tests {
    use super::*;
    use std::io::Write;

    #[test]
    fn packaged_simd_does_not_require_an_external_runtime() {
        assert!(!is_external_hdll(Path::new("simd.hdll")));
        assert!(!is_external_hdll(Path::new("std.hdll")));
        assert!(is_external_hdll(Path::new("sdl.hdll")));
        assert!(!is_external_hdll(Path::new("simd.dll")));
    }

    fn write_temp(name: &str, bytes: &[u8]) -> std::path::PathBuf {
        let p = std::env::temp_dir().join(name);
        let mut f = std::fs::File::create(&p).expect("temp file");
        f.write_all(bytes).expect("write");
        p
    }

    fn macho_arm64() -> Vec<u8> {
        // magic 0xFEEDFACF then cputype CPU_TYPE_ARM64, both little-endian.
        let mut v = 0xFEED_FACFu32.to_le_bytes().to_vec();
        v.extend_from_slice(&0x0100_000Cu32.to_le_bytes());
        v.extend_from_slice(&[0u8; 56]);
        v
    }

    fn elf_x86_64() -> Vec<u8> {
        let mut v = vec![0x7F, b'E', b'L', b'F', 2, 1, 1, 0];
        v.extend_from_slice(&[0u8; 10]);
        v.extend_from_slice(&0x3Eu16.to_le_bytes()); // e_machine at 18
        v.extend_from_slice(&[0u8; 44]);
        v
    }

    fn pe_x86_64() -> Vec<u8> {
        let mut v = vec![0u8; 64];
        v[0] = b'M';
        v[1] = b'Z';
        let off: u32 = 0x30; // e_lfanew, inside the 64 bytes we read
        v[0x3C..0x40].copy_from_slice(&off.to_le_bytes());
        v[0x30..0x34].copy_from_slice(b"PE\0\0");
        v[0x34..0x36].copy_from_slice(&0x8664u16.to_le_bytes());
        v
    }

    #[test]
    fn every_hdll_format_is_named_from_its_magic() {
        let cases: [(&str, Vec<u8>, &str); 3] = [
            ("ash_fmt_macho.hdll", macho_arm64(), "Mach-O 64-bit aarch64"),
            ("ash_fmt_elf.hdll", elf_x86_64(), "ELF x86_64"),
            ("ash_fmt_pe.hdll", pe_x86_64(), "PE x86_64"),
        ];
        for (name, bytes, expect) in cases {
            let p = write_temp(name, &bytes);
            let got = describe_object_file(&p)
                .map(|(_, _, k)| k)
                .unwrap_or_default();
            assert!(
                got.contains(expect),
                "{name}: expected {expect:?}, got {got:?}"
            );
            let _ = std::fs::remove_file(&p);
        }
    }

    #[test]
    fn a_file_that_is_not_a_library_is_not_guessed_at() {
        let p = write_temp("ash_fmt_text.hdll", b"this is not a library at all\n");
        assert!(describe_object_file(&p).is_none());
        let _ = std::fs::remove_file(&p);
    }

    /// The issue a Windows user hit in reverse: an HDLL built for another
    /// platform must fail with a message that names the file's real format and
    /// the running build, not just the loader's complaint.
    #[test]
    fn loading_a_foreign_hdll_explains_the_mismatch() {
        // Pick a format this build definitely cannot load.
        let (name, bytes) = if cfg!(windows) {
            ("ash_foreign_load.hdll", macho_arm64())
        } else {
            ("ash_foreign_load.hdll", pe_x86_64())
        };
        let p = write_temp(name, &bytes);
        let mut resolver = NativeFunctionResolver::new();
        let err = resolver
            .load_library("sdl", &p)
            .expect_err("a foreign-format library must not load");
        let msg = format!("{err:#}");
        let _ = std::fs::remove_file(&p);
        // Shown by `cargo test -- --nocapture`: this is the text a user sees.
        println!("--- HDLL mismatch message ---\n{msg}\n-----------------------------");

        assert!(msg.contains("cannot load HDLL"), "msg: {msg}");
        assert!(msg.contains("sdl"), "msg names the library: {msg}");
        assert!(
            msg.contains(std::env::consts::OS),
            "msg names the running build: {msg}"
        );
        assert!(
            msg.contains("built for the same platform"),
            "msg explains the fix: {msg}"
        );
    }
}
