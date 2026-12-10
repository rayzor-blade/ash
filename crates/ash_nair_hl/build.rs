use std::{env, path::PathBuf};

// The link settings that keep `nair_run` start-up as cheap as the `ash` command's
// (crates/ash_cli/build.rs). They apply to `nair_run` alone: it registers the runner
// of LLVM's deferred constructors, which the other binaries of the crate do not.
fn main() {
    if env::var("CARGO_CFG_TARGET_OS").as_deref() != Ok("linux") {
        return;
    }
    let manifest = PathBuf::from(env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let ash_cli = manifest.join("../ash_cli");
    let arg = |a: String| println!("cargo:rustc-link-arg-bin=nair_run={a}");

    // keep `.text.startup` and friends as their own output sections, so the static
    // constructors of the statically linked LLVM sit together
    arg("-Wl,-z,keep-text-section-prefix".into());

    // LLVM's static constructors leave `.init_array`; `nair_run` runs them the first time
    // an engine needs LLVM (ash_core::llvm_init)
    if env::var_os("CARGO_FEATURE_LLVM").is_some() {
        let script = ash_cli.join("llvm-init.ld");
        println!("cargo:rerun-if-changed={}", script.display());
        arg(format!("-Wl,-T,{}", script.display()));
    }

    // lay out the functions start-up runs in the order they run (lld, which Rust uses on
    // x86_64 Linux); a name this build does not have is skipped
    if env::var("TARGET").as_deref() == Ok("x86_64-unknown-linux-gnu") {
        let order = ash_cli.join("startup-order.txt");
        println!("cargo:rerun-if-changed={}", order.display());
        arg(format!("-Wl,--symbol-ordering-file={}", order.display()));
        arg("-Wl,--no-warn-symbol-ordering".into());
    }

    // pack the relative relocations; needs glibc 2.36 to run, so only when this machine has
    // it and never when cross-compiling
    if env::var("TARGET") == env::var("HOST") && host_glibc_at_least(2, 36) {
        arg("-Wl,-z,pack-relative-relocs".into());
    }
}

/// Whether this machine's glibc is at least `major.minor`, from `getconf GNU_LIBC_VERSION`
/// ("glibc 2.39"). False without glibc.
fn host_glibc_at_least(major: u32, minor: u32) -> bool {
    let Ok(out) = std::process::Command::new("getconf")
        .arg("GNU_LIBC_VERSION")
        .output()
    else {
        return false;
    };
    let text = String::from_utf8_lossy(&out.stdout);
    let Some(version) = text.trim().strip_prefix("glibc ") else {
        return false;
    };
    let mut parts = version.split('.').map(|p| p.parse::<u32>().unwrap_or(0));
    let found = (parts.next().unwrap_or(0), parts.next().unwrap_or(0));
    found >= (major, minor)
}
