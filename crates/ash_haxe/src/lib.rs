//! The Haxe compiler that comes with ash: `ash run build.hxml` and the tests that need a typed
//! program both compile with it.
//!
//! The compiler is a bundle (`ash-haxe-<target>.tar.gz` on the release): a `haxe` binary and its
//! `std/`. The binary has the `ash_tast` exporter linked in, behind the `--ash-tast` flag, so the
//! bundle and the ash that reads what the exporter writes go together.

use anyhow::{Context, Result, anyhow, bail};
use sha2::{Digest, Sha256};
use std::path::{Path, PathBuf};
use std::process::Command;

/// The release target this binary was built for, as the bundle names it.
pub fn target() -> Result<&'static str> {
    Ok(match (std::env::consts::OS, std::env::consts::ARCH) {
        ("linux", "x86_64") => "linux-x86_64",
        ("linux", "aarch64") => "linux-aarch64",
        ("macos", "aarch64") => "macos-aarch64",
        (os, arch) => bail!("there is no Haxe compiler bundle for {os} on {arch}"),
    })
}

/// How much the compiler's major collector may let garbage grow before it works (OCaml's
/// `space_overhead`, in percent).
const GC_SETTINGS: &str = "o=400";

/// A compiler bundle on disk.
#[derive(Debug)]
pub struct Compiler {
    home: PathBuf,
}

impl Compiler {
    const FILES: [&'static str; 2] = ["haxe", "std"];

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

    /// The bundle `ASH_HAXE_HOME` names; `None` when the variable is not set.
    pub fn from_env() -> Result<Option<Compiler>> {
        std::env::var_os("ASH_HAXE_HOME")
            .map(|home| Compiler::at(Path::new(&home)))
            .transpose()
    }

    /// The compiler to use: `ASH_HAXE_HOME` (a bundle directory), else the cache under
    /// `cache_base`, else a download for ash `version`.
    pub fn locate(version: &str, cache_base: Option<&Path>) -> Result<Compiler> {
        if let Some(compiler) = Compiler::from_env()? {
            return Ok(compiler);
        }
        let dir = cache_dir(version, cache_base)?;
        if dir.join(".complete").exists() {
            return Compiler::at(&dir);
        }
        eprintln!("[ash] fetching the Haxe compiler into {}", dir.display());
        fetch(&bundle_url(version)?, &dir).with_context(|| {
            format!(
                "could not fetch the Haxe compiler; unpack ash-haxe-{target}.tar.gz and set \
                 ASH_HAXE_HOME to it, or set ASH_HAXE_URL to where it is",
                target = target().unwrap_or("<target>")
            )
        })?;
        Compiler::at(&dir)
    }

    /// The compiler, ready to take arguments, with the standard library of the bundle.
    ///
    /// A run is short and allocates a lot, so the compiler's major collector is told to do less
    /// work. An `OCAMLRUNPARAM` in the environment of the caller wins.
    pub fn command(&self) -> Command {
        let mut command = Command::new(self.home.join("haxe"));
        command.env("HAXE_STD_PATH", self.home.join("std"));
        if std::env::var_os("OCAMLRUNPARAM").is_none() {
            command.env("OCAMLRUNPARAM", GC_SETTINGS);
        }
        command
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
        let status = self
            .command()
            .current_dir(dir)
            .arg(name)
            .arg("--ash-tast")
            .arg(out)
            .status()
            .with_context(|| format!("could not run {}", self.home.join("haxe").display()))?;
        if !status.success() {
            if !self.has_export_flag() {
                bail!(
                    "the Haxe compiler in {} has no --ash-tast flag: it is a bundle from an older \
                     ash, and this ash needs its own (unset ASH_HAXE_HOME to fetch it)",
                    self.home.display()
                );
            }
            bail!("the Haxe compiler failed: {status}");
        }
        Ok(())
    }

    /// Whether the compiler lists `--ash-tast`, which a bundle from before the exporter was
    /// linked into the compiler lacks. Asked only when a build fails.
    fn has_export_flag(&self) -> bool {
        self.command()
            .arg("--help")
            .output()
            .map(|o| {
                let text = [o.stdout, o.stderr].concat();
                String::from_utf8_lossy(&text).contains("--ash-tast")
            })
            .unwrap_or(false)
    }
}

/// `<cache>/ash/haxe/<ash version>/<target>`: bundles are tied to the ash that reads what their
/// exporter writes.
fn cache_dir(version: &str, base: Option<&Path>) -> Result<PathBuf> {
    let base = base.ok_or_else(|| anyhow!("there is no cache directory; set ASH_HAXE_HOME"))?;
    Ok(base.join("ash/haxe").join(version).join(target()?))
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

fn bundle_url(version: &str) -> Result<String> {
    if let Ok(url) = std::env::var("ASH_HAXE_URL") {
        return Ok(url);
    }
    Ok(format!(
        "https://github.com/rayzor-blade/ash/releases/download/{}/ash-haxe-{}.tar.gz",
        release_tag(version),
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_directory_missing_files_is_not_a_bundle() {
        let dir = std::env::temp_dir().join(format!("ash-hx-test-{}", std::process::id()));
        std::fs::create_dir_all(dir.join("std")).unwrap();
        let e = Compiler::at(&dir).unwrap_err().to_string();
        assert!(e.contains("haxe"), "{e}");
        assert!(!e.contains("std,"), "{e}");
        std::fs::write(dir.join("haxe"), "").unwrap();
        assert!(Compiler::at(&dir).is_ok());
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// A bundle whose `haxe` is the shell script `body`.
    #[cfg(unix)]
    fn fake_bundle(name: &str, body: &str) -> PathBuf {
        use std::os::unix::fs::PermissionsExt;
        let dir = std::env::temp_dir().join(format!("ash-hx-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(dir.join("std")).unwrap();
        let haxe = dir.join("haxe");
        std::fs::write(&haxe, format!("#!/bin/sh\n{body}\n")).unwrap();
        std::fs::set_permissions(&haxe, std::fs::Permissions::from_mode(0o755)).unwrap();
        dir
    }

    #[cfg(unix)]
    #[test]
    fn a_build_runs_the_compiler_with_the_export_flag() {
        let dir = fake_bundle("flag", "echo \"$@\" > \"$0.args\"");
        let hxml = dir.join("build.hxml");
        std::fs::write(&hxml, "-main Main\n-hl out.hl\n").unwrap();
        Compiler::at(&dir)
            .unwrap()
            .export(&hxml, &dir.join("program"))
            .unwrap();
        let args = std::fs::read_to_string(dir.join("haxe.args")).unwrap();
        assert_eq!(
            args.trim(),
            format!("build.hxml --ash-tast {}", dir.join("program").display())
        );
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_bundle_without_the_flag_says_it_is_from_an_older_ash() {
        let dir = fake_bundle("old", "echo \"unknown option\" >&2; exit 1");
        let hxml = dir.join("build.hxml");
        std::fs::write(&hxml, "").unwrap();
        let e = Compiler::at(&dir)
            .unwrap()
            .export(&hxml, &dir.join("program"))
            .unwrap_err()
            .to_string();
        assert!(e.contains("no --ash-tast flag"), "{e}");
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_compiler_with_the_flag_that_fails_reports_the_failure() {
        let dir = fake_bundle(
            "fails",
            "case \"$1\" in --help) echo '  --ash-tast <file>';; *) exit 1;; esac",
        );
        let hxml = dir.join("build.hxml");
        std::fs::write(&hxml, "").unwrap();
        let e = Compiler::at(&dir)
            .unwrap()
            .export(&hxml, &dir.join("program"))
            .unwrap_err()
            .to_string();
        assert!(e.contains("the Haxe compiler failed"), "{e}");
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn the_compiler_runs_with_a_lighter_major_collector() {
        if std::env::var_os("OCAMLRUNPARAM").is_some() {
            return; // the caller's setting wins
        }
        let compiler = Compiler {
            home: PathBuf::from("/nowhere"),
        };
        let command = compiler.command();
        let value = command
            .get_envs()
            .find(|(k, _)| *k == "OCAMLRUNPARAM")
            .and_then(|(_, v)| v);
        assert_eq!(value, Some(std::ffi::OsStr::new(GC_SETTINGS)));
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
