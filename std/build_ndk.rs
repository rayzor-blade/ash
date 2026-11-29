// Finding the Android NDK from a build script. Shared by the build scripts of
// ash_std, ash_core and ash_interp, which each include this file as a module.

use std::env;
use std::path::{Path, PathBuf};

/// The NDK, found the way Android's own tools find it: a variable that names
/// it, then the newest one under an SDK the environment names, then under
/// Android Studio's default SDK location.
pub fn find_ndk() -> Option<PathBuf> {
    let vars = ["ANDROID_NDK_HOME", "ANDROID_NDK_ROOT", "NDK_HOME", "ANDROID_HOME", "ANDROID_SDK_ROOT"];
    for var in vars {
        println!("cargo:rerun-if-env-changed={var}");
    }
    let is_ndk = |dir: &Path| dir.join("toolchains/llvm/prebuilt").is_dir();
    let named = vars[..3].iter().filter_map(env::var_os).map(PathBuf::from);
    let home = env::var_os("HOME").or_else(|| env::var_os("USERPROFILE")).map(PathBuf::from);
    let mut sdks: Vec<PathBuf> = vars[3..].iter().filter_map(env::var_os).map(PathBuf::from).collect();
    if let Some(local) = env::var_os("LOCALAPPDATA") {
        sdks.push(PathBuf::from(local).join("Android/Sdk"));
    }
    if let Some(home) = home {
        sdks.push(home.join("Library/Android/sdk"));
        sdks.push(home.join("Android/Sdk"));
    }
    let installed = sdks.into_iter().flat_map(|sdk| {
        // Versions compare by number: 29.0.1 is newer than 4.0.1.
        let mut versions: Vec<(Vec<u64>, PathBuf)> = std::fs::read_dir(sdk.join("ndk"))
            .into_iter()
            .flatten()
            .flatten()
            .map(|e| {
                let key = e
                    .file_name()
                    .to_string_lossy()
                    .split(|c: char| !c.is_ascii_digit())
                    .filter_map(|n| n.parse().ok())
                    .collect();
                (key, e.path())
            })
            .collect();
        versions.sort_by(|a, b| b.0.cmp(&a.0));
        let mut dirs: Vec<PathBuf> = versions.into_iter().map(|(_, p)| p).collect();
        dirs.push(sdk.join("ndk-bundle"));
        dirs
    });
    named.chain(installed).find(|dir| is_ndk(dir))
}

/// The NDK's host toolchain for `target`, with the target as clang names it and
/// the API level (`ASH_ANDROID_API`, 24 when unset).
fn toolchain(target: &str) -> (PathBuf, &'static str, String) {
    println!("cargo:rerun-if-env-changed=ASH_ANDROID_API");
    let ndk = find_ndk().unwrap_or_else(|| {
        panic!(
            "building ash for {target} needs the Android NDK. Install it from Android \
             Studio's SDK Manager (SDK Tools, NDK), or set ANDROID_NDK_HOME to it"
        )
    });
    let root = ndk.join("toolchains/llvm/prebuilt");
    let host = ["darwin-x86_64", "linux-x86_64", "windows-x86_64"]
        .iter()
        .map(|tag| root.join(tag))
        .find(|p| p.is_dir())
        .unwrap_or_else(|| panic!("the NDK at {} has no host toolchain", ndk.display()));
    let api = env::var("ASH_ANDROID_API")
        .ok()
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| "24".into());
    let base = match target.split('-').next().unwrap_or("") {
        "aarch64" => "aarch64-linux-android",
        "x86_64" => "x86_64-linux-android",
        "i686" => "i686-linux-android",
        a if a.starts_with("armv7") || a.starts_with("thumbv7") => "armv7a-linux-androideabi",
        other => panic!("no Android target for the architecture `{other}` in {target}"),
    };
    (host, base, api)
}

/// The clang arguments for reading headers for an Android target: the NDK's
/// sysroot and the API level.
pub fn android_clang_args(target: &str) -> Vec<String> {
    let (host, base, api) = toolchain(target);
    vec![
        format!("--target={base}{api}"),
        format!("--sysroot={}", host.join("sysroot").display()),
    ]
}

/// The NDK's compiler for an Android target and the archiver beside it, which a
/// build script compiles its C files with.
pub fn android_c_tools(target: &str) -> (PathBuf, PathBuf) {
    let (host, base, api) = toolchain(target);
    let (script, program) = if cfg!(windows) { (".cmd", ".exe") } else { ("", "") };
    let bin = host.join("bin");
    (
        bin.join(format!("{base}{api}-clang{script}")),
        bin.join(format!("llvm-ar{program}")),
    )
}
