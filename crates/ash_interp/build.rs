#[allow(dead_code)]
#[path = "../../std/build_ndk.rs"]
mod ndk;

fn main() {
    let mut build = cc::Build::new();
    build.file("src/trap_boundary.c").warnings(true);

    // An Android target's compiler is the NDK's, unless one is named for it. A
    // bare `CC` names the host's.
    let target = std::env::var("TARGET").unwrap_or_default();
    let named = [
        format!("CC_{target}"),
        format!("CC_{}", target.replace('-', "_")),
        "TARGET_CC".to_string(),
    ]
    .iter()
    .any(|name| std::env::var_os(name).is_some());
    if target.contains("android") && !named {
        let (compiler, archiver) = ndk::android_c_tools(&target);
        build.compiler(compiler).archiver(archiver);
    }
    build.compile("ash_interp_trap_boundary");

    println!("cargo:rerun-if-changed=src/trap_boundary.c");
}
