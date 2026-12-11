//! `ash run build.hxml`: the Haxe compiler that comes with ash writes the typed program, and
//! nAIR runs it.
//!
//! The compiler is a bundle (`ash-haxe-<target>.tar.gz` on the release): a `haxe` binary, its
//! `std/`, and the `ash_tast` plugin with the macro file that loads it. The plugin is native
//! code loaded into the running compiler, so the binary and the plugin are one pair.

use anyhow::{Context, Result, anyhow, bail};
use ash_nair_hl::run::{Engines, Options};
use sha2::{Digest, Sha256};
use std::path::{Path, PathBuf};
use std::process::Command;

/// What a build file says that this command reads.
#[derive(Debug, PartialEq, Eq)]
pub struct Build {
    /// `Class.method`: where the program starts.
    pub entry: String,
}

/// Reads the main class and the target out of the text of an `.hxml` file.
///
/// Only what the command needs: the rest of the file goes to the compiler as it is.
pub fn read_build(text: &str) -> Result<Build> {
    let mut main = None;
    let mut hashlink = false;
    for line in text.lines() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let mut words = line.split_whitespace();
        let flag = words.next().unwrap_or_default();
        match flag {
            "-main" | "--main" | "-m" => main = words.next().map(str::to_owned),
            "-hl" | "--hl" => hashlink = true,
            "--next" | "--each" => {
                bail!("a build file with {flag} makes several programs; give a file with one")
            }
            _ => {}
        }
    }
    if !hashlink {
        bail!(
            "the build file has no -hl line: nAIR runs the program the HashLink target gets, so add `-hl out.hl`"
        );
    }
    let Some(main) = main else {
        bail!("the build file has no -main line, so there is nowhere to start");
    };
    Ok(Build {
        entry: format!("{main}.main"),
    })
}

/// The release target this binary was built for, as the bundle names it.
pub fn target() -> Result<&'static str> {
    Ok(match (std::env::consts::OS, std::env::consts::ARCH) {
        ("linux", "x86_64") => "linux-x86_64",
        ("linux", "aarch64") => "linux-aarch64",
        ("macos", "aarch64") => "macos-aarch64",
        ("macos", "x86_64") => "macos-x86_64",
        (os, arch) => bail!("there is no Haxe compiler bundle for {os} on {arch}"),
    })
}

/// A compiler bundle on disk.
#[derive(Debug)]
pub struct Compiler {
    home: PathBuf,
}

impl Compiler {
    const FILES: [&'static str; 3] = ["haxe", "std", "ash_tast/hx/AshTastNative.macro.hx"];

    /// The bundle in `home`, if it has everything a build needs.
    pub fn at(home: &Path) -> Result<Compiler> {
        let missing: Vec<_> = Self::FILES
            .iter()
            .filter(|f| !home.join(f).exists())
            .collect();
        if !missing.is_empty() {
            bail!(
                "{} is not a Haxe compiler bundle: missing {}",
                home.display(),
                missing
                    .iter()
                    .map(|f| f.to_string())
                    .collect::<Vec<_>>()
                    .join(", ")
            );
        }
        Ok(Compiler {
            home: home.to_path_buf(),
        })
    }

    /// The compiler to use: `ASH_HAXE_HOME` (a bundle directory), else the cache, else a download.
    pub fn locate() -> Result<Compiler> {
        if let Some(home) = std::env::var_os("ASH_HAXE_HOME") {
            return Compiler::at(Path::new(&home));
        }
        let dir = cache_dir()?;
        if dir.join(".complete").exists() {
            return Compiler::at(&dir);
        }
        eprintln!("[ash] fetching the Haxe compiler into {}", dir.display());
        fetch(&bundle_url()?, &dir).with_context(|| {
            format!(
                "could not fetch the Haxe compiler; unpack ash-haxe-{target}.tar.gz and set \
                 ASH_HAXE_HOME to it, or set ASH_HAXE_URL to where it is",
                target = target().unwrap_or("<target>")
            )
        })?;
        Compiler::at(&dir)
    }

    /// Writes the typed program of the build file `hxml` to `out`.
    pub fn export(&self, hxml: &Path, out: &Path) -> Result<()> {
        let name = hxml
            .file_name()
            .ok_or_else(|| anyhow!("{} is not a file", hxml.display()))?;
        // paths in the file are relative to the directory it sits in, as when `haxe` runs there
        let dir = match hxml.parent() {
            Some(d) if !d.as_os_str().is_empty() => d,
            _ => Path::new("."),
        };
        let status = Command::new(self.home.join("haxe"))
            .current_dir(dir)
            .env("HAXE_STD_PATH", self.home.join("std"))
            .arg(name)
            .arg("-cp")
            .arg(self.home.join("ash_tast/hx"))
            // the typer drops `@:ash.*` metadata on expressions unless this is set
            .args(["-D", "retain-untyped-meta"])
            .arg("--macro")
            .arg(format!("AshTastNative.exportFinal(\"{}\")", out.display()))
            .arg("--no-output")
            .status()
            .with_context(|| format!("could not run {}", self.home.join("haxe").display()))?;
        if !status.success() {
            bail!("the Haxe compiler failed: {status}");
        }
        Ok(())
    }
}

/// `<user cache>/ash/haxe/<ash version>/<target>`: bundles are tied to the ash that reads what
/// their plugin writes.
fn cache_dir() -> Result<PathBuf> {
    let base = ash_core::air_disk_cache::user_cache_dir()
        .ok_or_else(|| anyhow!("there is no cache directory; set ASH_HAXE_HOME"))?;
    Ok(base
        .join("ash/haxe")
        .join(env!("ASH_BUILD_VERSION"))
        .join(target()?))
}

/// The release a bundle is on: the tag of a versioned ash, or the rolling `nightly` release for
/// a nightly build, which rebuilds the bundles with the binaries.
fn release_tag(version: &str) -> String {
    if version.starts_with("nightly") {
        "nightly".to_owned()
    } else {
        format!("v{version}")
    }
}

fn bundle_url() -> Result<String> {
    if let Ok(url) = std::env::var("ASH_HAXE_URL") {
        return Ok(url);
    }
    Ok(format!(
        "https://github.com/rayzor-blade/ash/releases/download/{}/ash-haxe-{}.tar.gz",
        release_tag(env!("ASH_BUILD_VERSION")),
        target()?
    ))
}

/// The digest a `.sha256` file names: its first word, which `sha256sum` and `shasum -a 256` write
/// before the file name.
fn expected_digest(text: &str) -> Result<String> {
    let word = text.split_whitespace().next().unwrap_or_default();
    if word.len() != 64 || !word.bytes().all(|b| b.is_ascii_hexdigit()) {
        bail!("the checksum file does not start with a SHA-256 digest");
    }
    Ok(word.to_ascii_lowercase())
}

fn digest_of(file: &Path) -> Result<String> {
    let mut hasher = Sha256::new();
    let mut f = std::fs::File::open(file)?;
    std::io::copy(&mut f, &mut hasher)?;
    Ok(hasher
        .finalize()
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect())
}

/// Downloads the bundle at `url`, checks it against `<url>.sha256`, and unpacks it into `dir`.
fn fetch(url: &str, dir: &Path) -> Result<()> {
    let parent = dir.parent().ok_or_else(|| anyhow!("no parent directory"))?;
    std::fs::create_dir_all(parent)?;
    // unpacked beside the final place and renamed, so a stop halfway leaves no half bundle
    let staging = parent.join(format!(".fetch-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&staging);
    std::fs::create_dir_all(&staging)?;
    let result = (|| {
        let archive = staging.join("bundle.tar.gz");
        let sum = staging.join("bundle.sha256");
        curl(url, &archive)?;
        curl(&format!("{url}.sha256"), &sum)?;
        let want = expected_digest(&std::fs::read_to_string(&sum)?)?;
        let got = digest_of(&archive)?;
        if got != want {
            bail!("the download does not match its checksum: expected {want}, got {got}");
        }
        let unpacked = staging.join("bundle");
        std::fs::create_dir_all(&unpacked)?;
        let status = Command::new("tar")
            .arg("-xzf")
            .arg(&archive)
            .arg("-C")
            .arg(&unpacked)
            .status()
            .context("could not run tar")?;
        if !status.success() {
            bail!("tar failed: {status}");
        }
        Compiler::at(&unpacked)?;
        std::fs::write(unpacked.join(".complete"), b"")?;
        let _ = std::fs::remove_dir_all(dir);
        std::fs::rename(&unpacked, dir)?;
        Ok(())
    })();
    let _ = std::fs::remove_dir_all(&staging);
    result
}

fn curl(url: &str, out: &Path) -> Result<()> {
    let status = Command::new("curl")
        .args([
            "--fail",
            "--silent",
            "--show-error",
            "--location",
            "--output",
        ])
        .arg(out)
        .arg(url)
        .status()
        .context("could not run curl")?;
    if !status.success() {
        bail!("curl could not get {url}: {status}");
    }
    Ok(())
}

/// The typed program of `hxml`, as the compiler writes it. The file it goes through is private to
/// this process and gone when this returns: nothing outside the command sees it.
fn compile(compiler: &Compiler, hxml: &Path) -> Result<Vec<u8>> {
    let dir = std::env::temp_dir().join(format!("ash-hx-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir)?;
    let out = dir.join("program");
    let bytes = compiler.export(hxml, &out).and_then(|()| {
        std::fs::read(&out).map_err(|_| anyhow!("the Haxe compiler produced no program"))
    });
    let _ = std::fs::remove_dir_all(&dir);
    bytes
}

/// How a run starts, from the command line.
pub struct Run {
    pub engines: Engines,
    pub tree_fusion: bool,
    pub tree_fusion_log: bool,
}

/// Compiles the build file with the Haxe compiler and runs the program on nAIR.
pub fn run(hxml: &Path, program_args: &[String], how: Run) -> Result<()> {
    let text = std::fs::read_to_string(hxml)
        .with_context(|| format!("could not read {}", hxml.display()))?;
    let build = read_build(&text)?;
    let compiler = Compiler::locate()?;
    let bytes = compile(&compiler, hxml)?;
    let program =
        ash_nair_hl::run::compile_with(&bytes, &build.entry, true).map_err(|e| anyhow!("{e}"))?;
    drop(bytes);
    crate::hand_program_its_argv(hxml, program_args)?;
    let beside = match hxml.parent() {
        Some(d) if !d.as_os_str().is_empty() => d.to_path_buf(),
        _ => PathBuf::from("."),
    };
    let options = Options {
        tree_fusion: how.tree_fusion,
        tree_fusion_log: how.tree_fusion_log,
        ..Options::new(how.engines)
    };
    ash_nair_hl::run::run_with(program, &beside, options)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_build_file_names_where_the_program_starts() {
        let text = "# a comment\n-cp src\n-main app.Main\n-hl bin/out.hl\n-D foo=1\n";
        assert_eq!(read_build(text).unwrap().entry, "app.Main.main");
    }

    #[test]
    fn the_long_and_short_spellings_are_read() {
        assert_eq!(
            read_build("--main Game\n--hl out.hl").unwrap().entry,
            "Game.main"
        );
        assert_eq!(
            read_build("-m Game\n-hl out.hl").unwrap().entry,
            "Game.main"
        );
    }

    #[test]
    fn a_build_without_the_hashlink_target_is_refused() {
        let e = read_build("-main Main\n-js out.js")
            .unwrap_err()
            .to_string();
        assert!(e.contains("-hl"), "{e}");
    }

    #[test]
    fn a_build_without_a_main_class_is_refused() {
        let e = read_build("-hl out.hl\n-cp src").unwrap_err().to_string();
        assert!(e.contains("-main"), "{e}");
    }

    #[test]
    fn a_build_that_makes_several_programs_is_refused() {
        let e = read_build("-main A\n-hl a.hl\n--next\n-main B\n-hl b.hl")
            .unwrap_err()
            .to_string();
        assert!(e.contains("--next"), "{e}");
    }

    #[test]
    fn a_directory_missing_files_is_not_a_bundle() {
        let dir = std::env::temp_dir().join(format!("ash-hx-test-{}", std::process::id()));
        std::fs::create_dir_all(dir.join("std")).unwrap();
        let e = Compiler::at(&dir).unwrap_err().to_string();
        assert!(e.contains("haxe"), "{e}");
        assert!(e.contains("AshTastNative.macro.hx"), "{e}");
        assert!(!e.contains("std,"), "{e}");
        std::fs::create_dir_all(dir.join("ash_tast/hx")).unwrap();
        std::fs::write(dir.join("ash_tast/hx/AshTastNative.macro.hx"), "").unwrap();
        std::fs::write(dir.join("haxe"), "").unwrap();
        assert!(Compiler::at(&dir).is_ok());
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn a_nightly_build_reads_the_rolling_release() {
        assert_eq!(release_tag("0.1.28"), "v0.1.28");
        assert_eq!(release_tag("nightly-20261211-abc1234"), "nightly");
    }

    #[test]
    fn a_checksum_file_gives_its_first_word() {
        let digest = "0123456789abcdef".repeat(4);
        let text = format!("{digest}  ash-haxe-linux-x86_64.tar.gz\n");
        assert_eq!(expected_digest(&text).unwrap(), digest);
        assert!(expected_digest("not a digest\n").is_err());
        assert!(expected_digest("").is_err());
    }

    #[test]
    fn the_digest_of_a_file_is_sha256() {
        let file = std::env::temp_dir().join(format!("ash-hx-digest-{}", std::process::id()));
        std::fs::write(&file, b"abc").unwrap();
        assert_eq!(
            digest_of(&file).unwrap(),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
        std::fs::remove_file(&file).unwrap();
    }
}
