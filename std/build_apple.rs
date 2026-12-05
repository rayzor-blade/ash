//! The clang arguments for Apple targets, shared by the build scripts that
//! generate bindings for them.

/// The clang arguments for an iOS target: Xcode's SDK for the device or the
/// simulator, whichever the triple is. `-sim` is Rust's name for the arm64
/// simulator, which clang spells `-simulator`; `x86_64-apple-ios` has only
/// ever been a simulator.
pub fn ios_clang_args(target: &str) -> Vec<String> {
    let arch = if target.starts_with("x86_64") { "x86_64" } else { "arm64" };
    let simulator = target.ends_with("-sim") || arch == "x86_64";
    let (sdk, clang) = if simulator {
        ("iphonesimulator", format!("{arch}-apple-ios-simulator"))
    } else {
        ("iphoneos", format!("{arch}-apple-ios"))
    };
    let path = std::process::Command::new("xcrun")
        .args(["--sdk", sdk, "--show-sdk-path"])
        .output()
        .ok()
        .filter(|o| o.status.success())
        .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string())
        .filter(|p| !p.is_empty())
        .unwrap_or_else(|| {
            panic!(
                "building for {target} needs the iOS SDK, and `xcrun --sdk {sdk} \
                 --show-sdk-path` found none. Install Xcode and select it with \
                 `sudo xcode-select -s /Applications/Xcode.app`"
            )
        });
    vec![format!("--target={clang}"), format!("--sysroot={path}")]
}

/// The clang arguments for a macOS target built from a Mac of the other
/// architecture: Xcode's macOS SDK, whichever architecture the triple names.
pub fn macos_clang_args(target: &str) -> Vec<String> {
    let arch = if target.starts_with("x86_64") { "x86_64" } else { "arm64" };
    let path = std::process::Command::new("xcrun")
        .args(["--sdk", "macosx", "--show-sdk-path"])
        .output()
        .ok()
        .filter(|o| o.status.success())
        .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string())
        .filter(|p| !p.is_empty())
        .unwrap_or_else(|| {
            panic!(
                "building for {target} needs the macOS SDK, and `xcrun --sdk macosx \
                 --show-sdk-path` found none. Install Xcode and select it with \
                 `sudo xcode-select -s /Applications/Xcode.app`"
            )
        });
    vec![format!("--target={arch}-apple-darwin"), format!("--sysroot={path}")]
}
