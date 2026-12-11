//! `ash run build.hxml`: the Haxe compiler that comes with ash (the `ash_haxe` crate) writes the
//! typed program, and nAIR runs it.

use anyhow::{Context, Result, anyhow, bail};
use ash_haxe::Compiler;
use ash_nair_hl::run::{Engines, Options};
use std::path::{Path, PathBuf};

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
    // The phases `ASH_PROFILE=phases` reports: what the command spends before the program runs.
    let compiler = {
        let _p = ash_core::profile::scope("haxe locate");
        Compiler::locate(
            env!("ASH_BUILD_VERSION"),
            ash_core::air_disk_cache::user_cache_dir().as_deref(),
        )?
    };
    let bytes = {
        let _p = ash_core::profile::scope("haxe compile");
        compile(&compiler, hxml)?
    };
    let program = {
        let _p = ash_core::profile::scope("nair lower");
        ash_nair_hl::run::compile_with(&bytes, &build.entry, true).map_err(|e| anyhow!("{e}"))?
    };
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
}
